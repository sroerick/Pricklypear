-- 053_bible_verse_fts_gin.sql — GIN full-text search index for bible-verse rows
-- (borge/dabar.borg#dabar/search-fts).
--
-- Backs (find-text-fts 'bible-verse "text" query [limit]) over the
-- tree_data_rows datum view (where fields = payload->'body' on tree_nodes,
-- kind = 'datum') and the mirrored data_rows scaffolding table.
-- Additive and idempotent.

CREATE INDEX IF NOT EXISTS tree_nodes_bible_verse_text_fts_gin
  ON tree_nodes
  USING gin (to_tsvector('english', COALESCE((payload->'body')->>'text', '')))
  WHERE kind = 'datum' AND type_name = 'bible-verse';

CREATE INDEX IF NOT EXISTS data_rows_bible_verse_text_fts_gin
  ON data_rows
  USING gin (to_tsvector('english', COALESCE(fields->>'text', '')))
  WHERE type_name = 'bible-verse';

INSERT INTO schema_migrations (version, description)
SELECT 53, 'bible-verse full-text search GIN index on tree_nodes and data_rows (dabar/search-fts)'
WHERE NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = 53);
