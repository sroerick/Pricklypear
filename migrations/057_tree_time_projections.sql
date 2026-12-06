-- Pricklypear migration 057: tree-time Phase 2 projections — head-predicate
-- datum projection view (tree_data_rows_v) over tree_versions.
--
-- Spec: borge/tree-time.borg#tree-time/projections (Phase 2 read switch).
--
-- Mirrors the exact column list and visibility rules of tree_data_rows
-- (migration 051_data_grants.sql):
--   - DISTINCT ON (v.path) ... ORDER BY v.path, v.gen DESC selects the head
--     version row per datum path in one index pass.
--   - Filters tombstones (_tombstone = 'true') and null bodies AFTER picking
--     the head version so deleted paths do not resurrect prior versions.
--   - Excludes data.l.* lens copies (not live rows).
--   - Enforces the exact pp.user confinement + data.u + data.shared +
--     tree_path_in_member_space + tree_user_is_admin + tree_path_granted
--     predicates.
--
-- Strictly additive and idempotent; tree_data_rows remains intact so
-- PP_TREE_TIME_PROJECTIONS defaults to OFF with zero regression.

CREATE INDEX IF NOT EXISTS tree_versions_datum_head_idx
  ON tree_versions (path, gen DESC)
  WHERE kind = 'datum';

CREATE OR REPLACE VIEW tree_data_rows_v AS
SELECT tree_datum_id(h.path) AS id,
       h.type_name,
       h.body->'body' AS fields,
       h.body->>'author' AS author,
       h.created_at AS created_at,
       h.created_at AS updated_at,
       h.path
FROM (
  SELECT DISTINCT ON (v.path)
         v.path,
         v.type_name,
         v.body,
         v.created_at
  FROM tree_versions v
  WHERE v.kind = 'datum'
    AND NOT (v.path <@ 'data.l'::ltree)
  ORDER BY v.path, v.gen DESC
) h
WHERE COALESCE(h.body->>'_tombstone', '') <> 'true'
  AND h.body->'body' IS NOT NULL
  AND h.body->'body' <> 'null'::jsonb
  AND (
    COALESCE(current_setting('pp.user', true), '') = ''
    OR h.path <@ ('data.u.' || tree_enc_label(current_setting('pp.user', true)))::ltree
    OR h.path <@ 'data.shared'::ltree
    OR tree_path_in_member_space(h.path, current_setting('pp.user', true))
    OR tree_user_is_admin(current_setting('pp.user', true))
    OR tree_path_granted(h.path, current_setting('pp.user', true))
  );

DO $$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'pp_rls_definer') THEN
    GRANT SELECT ON tree_versions, tree_data_rows_v TO pp_rls_definer;
  END IF;
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'pp_rls_probe') THEN
    GRANT SELECT ON tree_versions, tree_data_rows_v TO pp_rls_probe;
  END IF;
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'pricklypear_image') THEN
    GRANT SELECT ON tree_versions, tree_data_rows_v TO pricklypear_image;
  END IF;
END $$;

INSERT INTO schema_migrations (version, description)
SELECT 57, 'tree-time Phase 2 projections: tree_data_rows_v head-predicate view over tree_versions'
WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 57);
