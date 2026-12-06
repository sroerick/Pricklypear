-- 055_data_public_types.sql — row-type public visibility (card 806d582c,
-- borge/row-type-public-visibility.borg): a declared, admin-written
-- declaration table extends tree_is_seed_type instead of an ever-longer
-- literal array (the drift path 016 and i-seed-list-3copies-2026-08-12
-- exist to close).
--
-- ADDITIVE BY CONSTRUCTION: an EMPTY data_public_types table reproduces
-- today's behavior exactly — tree_seed_types() stays the built-in corpus
-- list (the five types that must exist on a fresh DB with no admin
-- action), and the predicate below is a pure OR on top of it. The 016
-- single-source property survives: visible_sql (crud.ml), the RLS
-- policies, pp_node_visible (049), and the tree_data_rows view keep
-- calling the SAME function, so the DB floor and the OCaml mirror cannot
-- diverge by construction.
--
-- WRITES go only through the admin-gated declare-public-type /
-- undeclare-public-type prims (prims_data.ml, gated the same way
-- data_spaces admission is gated: kernel admin per space_admit's
-- admission-authority rule). No other surface touches the table.
--
-- Idempotent; strictly additive.

CREATE TABLE IF NOT EXISTS data_public_types (
  type_name   text PRIMARY KEY CHECK (btrim(type_name) <> ''),
  declared_by text,
  created_at  timestamptz NOT NULL DEFAULT now()
);

-- ONE predicate, still (spec decision 2): built-ins OR declared-public.
CREATE OR REPLACE FUNCTION tree_is_seed_type(t text) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT t = ANY(tree_seed_types())
      OR EXISTS (SELECT 1 FROM data_public_types
                 WHERE type_name = tree_is_seed_type.t)
$$;

COMMENT ON FUNCTION tree_is_seed_type(text) IS
  'Anonymous read floor for data rows: built-in seed corpus types (tree_seed_types, migration 016) OR types declared public by an admin in data_public_types (migration 055). An empty table reproduces the pre-055 behavior exactly.';

-- tree_datum_path: declared-public types join the seed branch of the
-- routing function (spec decision 5) so their rows land under
-- data.shared.<type>.<id> — the read floor's data.shared disjunct and the
-- type predicate agree. Lookup order is unchanged: seed/declared -> lens
-- -> space -> user. 034's DROP-guard idiom: CREATE OR REPLACE with a
-- changed body keeps the same 5-arg signature, so no overload risk.
CREATE OR REPLACE FUNCTION tree_datum_path(type_name text, id uuid, author text,
                                            lens_name text,
                                            space_name text DEFAULT '')
RETURNS ltree
LANGUAGE plpgsql STABLE AS $$
DECLARE
  a text;
  sp text;
BEGIN
  IF tree_is_seed_type(type_name) THEN
    RETURN ('data.shared.' || tree_enc_label(type_name) || '.' ||
            tree_uuid_label(id))::ltree;
  END IF;
  a := COALESCE(NULLIF(author, ''), 'unknown');
  IF lens_name IS NOT NULL AND lens_name <> '' THEN
    RETURN ('data.l.' || tree_enc_label(lens_name) || '.' ||
            tree_enc_label(a) || '.' ||
            tree_enc_label(type_name) || '.' ||
            tree_uuid_label(id))::ltree;
  END IF;
  IF space_name IS NOT NULL AND space_name <> '' THEN
    RETURN ('data.s.' || tree_enc_label(space_name) || '.' ||
            tree_enc_label(type_name) || '.' ||
            tree_uuid_label(id))::ltree;
  END IF;
  SELECT t.space INTO sp FROM data_space_types t
   WHERE t.type_name = tree_datum_path.type_name;
  IF sp IS NOT NULL THEN
    RETURN ('data.s.' || tree_enc_label(sp) || '.' ||
            tree_enc_label(type_name) || '.' ||
            tree_uuid_label(id))::ltree;
  END IF;
  RETURN ('data.u.' || tree_enc_label(a) || '.' ||
          tree_enc_label(type_name) || '.' ||
          tree_uuid_label(id))::ltree;
END $$;

-- Mirror 051_data_grants.sql: grant SELECT on data_public_types and EXECUTE
-- on tree_is_seed_type(text) to pp_rls_definer and pp_rls_probe when present
-- so SECURITY DEFINER wrappers and RLS equivalence probes can evaluate the
-- extended anonymous read floor without permission denied.
DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'pp_rls_definer') THEN
    GRANT SELECT ON data_public_types TO pp_rls_definer;
    GRANT EXECUTE ON FUNCTION tree_is_seed_type(text) TO pp_rls_definer;
  END IF;
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'pp_rls_probe') THEN
    GRANT SELECT ON data_public_types TO pp_rls_probe;
    GRANT EXECUTE ON FUNCTION tree_is_seed_type(text) TO pp_rls_probe;
  END IF;
END $$;

INSERT INTO schema_migrations (version, description)
SELECT 55, 'row-type public visibility: data_public_types declaration table, tree_is_seed_type extends to declared-public types, tree_datum_path routes them to data.shared (card 806d582c)'
WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 55);
