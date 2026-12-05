-- Pricklypear migration 055: one-tree Phase 3 cutover — tree is truth,
-- relational tables are inert compatibility projections (additive-only;
-- never DROP scaffolding tables).
--
-- Spec: borge/one-tree.borg#one-tree/migration-plan
--
-- Phase 0 (addressing), Phase 1 (009 shadow mirror), Phase 2 (read views
-- unconditional in store_common/crud), and Phase 2b (013 user-scoping + RLS)
-- already shipped. The remaining Phase 3 gap was function_defs.package
-- provenance living only on the scaffolding table and promote/merge writing
-- function_defs/view_bindings directly.
--
-- This additive-only migration:
--   1. Mirrors `package` in tree_mirror_function_defs() and tree_from_nodes()
--      (preserving every other branch of 054_type_schema_vers.sql).
--   2. Projects `COALESCE(n.payload->>'package', fd.package) AS package` in
--      tree_function_defs so tree_nodes.payload is authoritative for package
--      provenance without breaking pre-055 rows.
--   3. Backfills existing function_defs.package into tree_nodes.payload
--      (guarded on schema_migrations version 55).
--   4. Exposes tree_migration_status() summarizing Phase 0..3 completion and
--      projection parity from tree_verify().

CREATE OR REPLACE FUNCTION tree_mirror_function_defs() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE p ltree; body jsonb; h text; env jsonb;
BEGIN
  PERFORM set_config('pp.tree_mirror','1', true);  -- guard: our tree write must not bounce back
  IF (TG_OP = 'DELETE') THEN
    DELETE FROM tree_nodes
     WHERE path = ('b.' || tree_uuid_label(OLD.branch_id) || '.fn.'
                   || tree_enc_label(OLD.name))::ltree;
    RETURN OLD;
  END IF;
  p := ('b.' || tree_uuid_label(NEW.branch_id) || '.fn.'
        || tree_enc_label(NEW.name))::ltree;
  body := NEW.body;  -- canonical fn body IS the AST jsonb
  h := encode(digest(body::text, 'sha256'), 'hex');
  env := jsonb_build_object(
    'v', 1, 'kind', 'fn', 'path', p::text, 'type', 'fn',
    'body', body, 'author', NEW.author, 'doc', NEW.doc, 'hash', h,
    'package', NEW.package);
  INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at)
  VALUES (p, 'fn', NULL, env, h, NEW.author, now())
  ON CONFLICT (path) DO UPDATE
    SET payload = CASE
          WHEN NEW.package IS NOT NULL THEN EXCLUDED.payload
          WHEN tree_nodes.payload ? 'package'
            THEN jsonb_set(EXCLUDED.payload, '{package}', tree_nodes.payload->'package')
          ELSE EXCLUDED.payload
        END,
        hash = EXCLUDED.hash,
        author = EXCLUDED.author, updated_at = now();
  RETURN NEW;
END $$;

CREATE OR REPLACE FUNCTION tree_from_nodes() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE bid uuid; lbl text; docv text; pkgv text; did uuid; mig boolean; svers integer;
BEGIN
  IF tree_in_mirror() THEN
    IF TG_OP = 'DELETE' THEN RETURN OLD; ELSE RETURN NEW; END IF;
  END IF;
  -- Skip data.l.* nodes entirely: they are lens-only copies with no
  -- scaffolding-table counterpart. Mirroring them would corrupt live rows.
  IF (TG_OP = 'DELETE' AND OLD.path <@ 'data.l'::ltree)
     OR (TG_OP <> 'DELETE' AND NEW.path <@ 'data.l'::ltree) THEN
    IF TG_OP = 'DELETE' THEN RETURN OLD; ELSE RETURN NEW; END IF;
  END IF;
  IF (TG_OP = 'DELETE') THEN
    bid := tree_path_branch(OLD.path);
    IF OLD.kind = 'fn' THEN
      lbl := (string_to_array(OLD.path::text,'.'))[4];
      DELETE FROM function_defs WHERE branch_id=bid AND name=tree_dec_label(lbl);
    ELSIF OLD.kind = 'type' THEN
      lbl := (string_to_array(OLD.path::text,'.'))[4];
      DELETE FROM type_defs WHERE branch_id=bid AND name=tree_dec_label(lbl);
    ELSIF OLD.kind = 'route' THEN
      DELETE FROM view_bindings WHERE branch_id=bid AND route=OLD.payload->'body'->>'route';
    ELSIF OLD.kind = 'datum' THEN
      did := tree_datum_id(OLD.path);
      IF did IS NOT NULL THEN
        DELETE FROM data_rows WHERE id = did;
      END IF;
    END IF;
    RETURN OLD;
  END IF;
  docv := NEW.payload->>'doc';
  pkgv := NEW.payload->>'package';
  IF NEW.kind = 'fn' THEN
    bid := tree_path_branch(NEW.path);
    lbl := (string_to_array(NEW.path::text,'.'))[4];
    INSERT INTO function_defs (branch_id,name,body,author,doc,package)
    VALUES (bid, tree_dec_label(lbl), NEW.payload->'body',
            NEW.payload->>'author', docv, pkgv)
    ON CONFLICT (branch_id,name) DO UPDATE
      SET body=EXCLUDED.body, author=EXCLUDED.author, doc=EXCLUDED.doc,
          package=COALESCE(EXCLUDED.package, function_defs.package),
          updated_at=now();
  ELSIF NEW.kind = 'type' THEN
    bid := tree_path_branch(NEW.path);
    lbl := (string_to_array(NEW.path::text,'.'))[4];
    mig := COALESCE((NEW.payload->>'migrated')::boolean,
                    bid = '00000000-0000-0000-0000-000000000001'::uuid);
    svers := COALESCE((NEW.payload->>'schema_vers')::integer, 1);
    INSERT INTO type_defs (branch_id,name,fields,migrated,schema_vers,author)
    VALUES (bid, tree_dec_label(lbl), NEW.payload->'body', mig, svers,
            NEW.payload->>'author')
    ON CONFLICT (branch_id,name) DO UPDATE
      SET fields=EXCLUDED.fields,
          migrated=COALESCE((NEW.payload->>'migrated')::boolean, type_defs.migrated),
          schema_vers=COALESCE((NEW.payload->>'schema_vers')::integer, type_defs.schema_vers),
          author=EXCLUDED.author, updated_at=now();
  ELSIF NEW.kind = 'route' THEN
    bid := tree_path_branch(NEW.path);
    INSERT INTO view_bindings (branch_id,route,handler,visibility)
    VALUES (bid, NEW.payload->'body'->>'route', NEW.payload->'body'->>'handler',
            COALESCE(NEW.payload->'body'->>'visibility','private'))
    ON CONFLICT (branch_id,route) DO UPDATE
      SET handler=EXCLUDED.handler, visibility=EXCLUDED.visibility;
  ELSIF NEW.kind = 'datum' THEN
    did := tree_datum_id(NEW.path);
    IF did IS NOT NULL THEN
      INSERT INTO data_rows (id,type_name,fields,author,acted_by)
      VALUES (did, NEW.type_name, NEW.payload->'body', NEW.payload->>'author',
              NEW.payload->>'acted_by')
      ON CONFLICT (id) DO UPDATE
        SET fields=EXCLUDED.fields, author=EXCLUDED.author,
            type_name=EXCLUDED.type_name, updated_at=now(),
            acted_by = COALESCE(EXCLUDED.acted_by, data_rows.acted_by);
    END IF;
  END IF;
  RETURN NEW;
END
$$;

CREATE OR REPLACE VIEW tree_function_defs AS
SELECT tree_path_branch(n.path) AS branch_id,
       n.def_name AS name,
       n.payload->'body' AS body,
       n.payload->>'author' AS author,
       n.payload->>'doc' AS doc,
       COALESCE(n.payload->>'package', fd.package) AS package,
       n.created_at, n.updated_at
FROM tree_nodes n
LEFT JOIN function_defs fd
  ON fd.branch_id = tree_path_branch(n.path)
 AND fd.name = n.def_name
WHERE n.kind = 'fn';

-- Backfill function_defs.package into tree_nodes.payload so tree_nodes carries
-- package provenance directly (guarded on schema_migrations version 55).
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 55) THEN
    PERFORM set_config('pp.tree_mirror', '1', true);
    UPDATE tree_nodes n
       SET payload = jsonb_set(n.payload, '{package}', to_jsonb(fd.package))
      FROM function_defs fd
     WHERE n.kind = 'fn'
       AND fd.package IS NOT NULL
       AND tree_path_branch(n.path) = fd.branch_id
       AND n.def_name = fd.name
       AND (n.payload->>'package' IS DISTINCT FROM fd.package);
  END IF;
END $$;

-- Phase 0..3 status summary function over tree_verify().
CREATE OR REPLACE FUNCTION tree_migration_status()
RETURNS TABLE(phase text, status text, detail text)
LANGUAGE sql STABLE AS $$
  SELECT 'phase-0-addressing'::text, 'implemented'::text, 'path grammar + envelope + hash domain'::text
  UNION ALL
  SELECT 'phase-1-shadow', 'implemented', '009 deferred mirror triggers active'
  UNION ALL
  SELECT 'phase-2-read-flip', 'implemented', 'tree_* views unconditional (PP_TREE_* retired)'
  UNION ALL
  SELECT 'phase-2b-user-scoping', 'implemented', '013 data.u/data.shared + RLS floor active'
  UNION ALL
  SELECT 'phase-3-tree-truth',
         CASE WHEN COALESCE((SELECT bool_and(in_sync) FROM tree_verify()), true)
              THEN 'implemented' ELSE 'drifted' END,
         'tree_nodes write-truth; scaffolding tables inert compat projections (additive-only)'
$$;

INSERT INTO schema_migrations (version, description)
SELECT 55, 'one-tree Phase 3 truth: package provenance in tree_nodes.payload, tree_from_nodes mirror, tree_migration_status()'
WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 55);
