-- Schema for optional data/raw_pages.sqlite (raw HTML/JSON responses from FFM)
PRAGMA user_version = 1;

CREATE TABLE IF NOT EXISTS raw_pages (
  id_partido  INTEGER NOT NULL,
  kind        TEXT NOT NULL CHECK (kind IN ('najava', 'izvestaj', 'delegiranje')),
  fetched_at  TEXT NOT NULL,
  http_status INTEGER,
  sha256      TEXT NOT NULL,
  body_zlib   BLOB NOT NULL,
  PRIMARY KEY (id_partido, kind, fetched_at)
) WITHOUT ROWID;
