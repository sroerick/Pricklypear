-- Pricklypear migration 054: type_defs schema_vers + migrated projection
-- and open broadcast space for user-plan.
--
-- Specs:
--   - borge/migrations.borg#migrations/branching-interaction
--   - borge/multi-user.borg#multi-user/user-plan
--
-- type_defs has carried `migrated boolean NOT NULL DEFAULT false` and
-- `schema_vers integer NOT NULL DEFAULT 1` since 001_branches.sql, but the
-- one-tree mirrors and tree_type_defs read view did not project them.
-- This additive-only migration:
--   1. Mirrors `migrated` and `schema_vers` in tree_mirror_type_defs() and
--      tree_from_nodes() (preserving every other branch of 039_acted_by.sql).
--   2. Appends `migrated` and `schema_vers` to tree_type_defs via CREATE OR
--      REPLACE VIEW (preserving existing column order in place).
--   3. Marks pre-existing system/main type_defs rows as migrated = true.
--   4. Idempotently seeds the open `user-plans` data space and admits
--      `user-plan` so fresh DBs work even when non-admin users write first.

CREATE OR REPLACE FUNCTION tree_mirror_type_defs() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE p ltree; body jsonb; h text; env jsonb;
BEGIN
  PERFORM set_config('pp.tree_mirror','1', true);  -- guard: our tree write must not bounce back
  IF (TG_OP = 'DELETE') THEN
    DELETE FROM tree_nodes
     WHERE path = ('b.' || tree_uuid_label(OLD.branch_id) || '.type.'
                   || tree_enc_label(OLD.name))::ltree;
    RETURN OLD;
  END IF;
  p := ('b.' || tree_uuid_label(NEW.branch_id) || '.type.'
        || tree_enc_label(NEW.name))::ltree;
  body := NEW.fields;  -- canonical type body IS the fields jsonb array
  h := encode(digest(body::text, 'sha256'), 'hex');
  env := jsonb_build_object(
    'v', 1, 'kind', 'type', 'path', p::text, 'type', NEW.name,
    'body', body, 'author', NEW.author, 'doc', NULL, 'hash', h,
    'migrated', NEW.migrated, 'schema_vers', NEW.schema_vers);
  INSERT INTO tree_nodes (path, kind, type_name, payload, hash, author, updated_at)
  VALUES (p, 'type', NEW.name, env, h, NEW.author, now())
  ON CONFLICT (path) DO UPDATE
    SET payload = EXCLUDED.payload, hash = EXCLUDED.hash,
        author = EXCLUDED.author, updated_at = now();
  RETURN NEW;
END $$;

CREATE OR REPLACE FUNCTION tree_from_nodes() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE bid uuid; lbl text; docv text; did uuid; mig boolean; svers integer;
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
  IF NEW.kind = 'fn' THEN
    bid := tree_path_branch(NEW.path);
    lbl := (string_to_array(NEW.path::text,'.'))[4];
    INSERT INTO function_defs (branch_id,name,body,author,doc)
    VALUES (bid, tree_dec_label(lbl), NEW.payload->'body',
            NEW.payload->>'author', docv)
    ON CONFLICT (branch_id,name) DO UPDATE
      SET body=EXCLUDED.body, author=EXCLUDED.author, doc=EXCLUDED.doc,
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

CREATE OR REPLACE VIEW tree_type_defs AS
SELECT tree_path_branch(n.path) AS branch_id,
       n.def_name AS name,
       n.payload->'body' AS fields,
       n.payload->>'author' AS author,
       n.created_at, n.updated_at,
       COALESCE((n.payload->>'migrated')::boolean, td.migrated, false) AS migrated,
       COALESCE((n.payload->>'schema_vers')::integer, td.schema_vers, 1) AS schema_vers
FROM tree_nodes n
LEFT JOIN type_defs td
  ON td.branch_id = tree_path_branch(n.path)
 AND td.name = n.def_name
WHERE n.kind = 'type';

-- Existing system/main declarations are already live on main; mark migrated=true
-- (guarded on schema_migrations version 54 so re-runs are no-ops).
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 54) THEN
    UPDATE type_defs
       SET migrated = true
     WHERE branch_id = '00000000-0000-0000-0000-000000000001'::uuid
       AND NOT migrated;
  END IF;
END $$;

-- Seed the open `user-plans` broadcast space and admit `user-plan`
-- idempotently so non-admin first writers never stall waiting for admin
-- admission (borge/multi-user.borg#multi-user/user-plan).
INSERT INTO data_spaces (name, owner, open)
VALUES ('user-plans', 'system', true)
ON CONFLICT (name) DO UPDATE SET open = true;

INSERT INTO data_space_types (type_name, space, admitted_by)
VALUES ('user-plan', 'user-plans', 'system')
ON CONFLICT (type_name) DO NOTHING;

INSERT INTO schema_migrations (version, description)
SELECT 54, 'type_defs schema_vers/migrated projection and user-plans open space seed'
WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 54);
