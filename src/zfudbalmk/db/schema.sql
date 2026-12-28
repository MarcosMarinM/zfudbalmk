-- Schema for data/zfudbalmk.sqlite (raw FFM match cache + scraper tracking)
PRAGMA foreign_keys = ON;
PRAGMA user_version = 1;

CREATE TABLE IF NOT EXISTS meta (
  key   TEXT PRIMARY KEY,
  value TEXT NOT NULL
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS scrape_runs (
  run_id           INTEGER PRIMARY KEY,
  started_at       TEXT NOT NULL,
  finished_at      TEXT,
  trigger          TEXT,
  git_sha          TEXT,
  max_minutes      REAL,
  ids_considered   INTEGER NOT NULL DEFAULT 0,
  http_requests    INTEGER NOT NULL DEFAULT 0,
  matches_changed  INTEGER NOT NULL DEFAULT 0,
  stopped_by_limit INTEGER NOT NULL DEFAULT 0 CHECK (stopped_by_limit IN (0, 1)),
  error            TEXT
);

CREATE TABLE IF NOT EXISTS matches (
  id_partido            INTEGER PRIMARY KEY,
  cache_ord             INTEGER NOT NULL,
  record_shape          TEXT NOT NULL CHECK (record_shape IN ('standard', 'withdrawn')),
  pi_ncols              INTEGER NOT NULL CHECK (pi_ncols IN (23, 24, 25)),
  competicion_nombre    TEXT,
  competicion_temporada TEXT,
  jornada               TEXT,
  fecha                 TEXT,
  hora                  TEXT,
  local                 TEXT,
  visitante             TEXT,
  goles_local           INTEGER,
  goles_visitante       INTEGER,
  penales_local         INTEGER,
  penales_visitante     INTEGER,
  es_resultado_oficial  INTEGER CHECK (es_resultado_oficial IN (0, 1)),
  es_cancelado          INTEGER CHECK (es_cancelado IN (0, 1)),
  es_programado         INTEGER CHECK (es_programado IN (0, 1)),
  estadio_pi            TEXT,
  estadio               TEXT,
  entrenador_local      TEXT,
  entrenador_visitante  TEXT,
  delegation_state      TEXT NOT NULL CHECK (delegation_state IN ('null', 'empty', 'rows')),
  shape_flags           TEXT NOT NULL DEFAULT '{}',
  schedule_signature    TEXT,
  payload_hash          TEXT NOT NULL,
  first_seen_run        INTEGER REFERENCES scrape_runs(run_id),
  last_changed_run      INTEGER REFERENCES scrape_runs(run_id),
  updated_at            TEXT NOT NULL
);

CREATE INDEX IF NOT EXISTS ix_matches_cache_ord ON matches(cache_ord);
CREATE INDEX IF NOT EXISTS ix_matches_comp ON matches(competicion_nombre, competicion_temporada, jornada);

CREATE TABLE IF NOT EXISTS match_referees (
  id_partido INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  layer      TEXT NOT NULL CHECK (layer IN ('pi', 'top')),
  field      TEXT NOT NULL CHECK (field IN (
    'arbitro_principal_nombre',
    'arbitro_asist_1_nombre',
    'arbitro_asist_2_nombre',
    'arbitro_asist_4_nombre',
    'delegado_nombre',
    'kontrolor',
    'var_1_nombre',
    'var_2_nombre',
    'var_3_nombre'
  )),
  value      TEXT,
  PRIMARY KEY (id_partido, layer, field)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS match_lineups (
  id_partido   INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  side         TEXT NOT NULL CHECK (side IN ('L', 'V')),
  ord          INTEGER NOT NULL,
  dorsal       INTEGER,
  nombre       TEXT,
  nombre_latin TEXT,
  es_portera   INTEGER CHECK (es_portera IN (0, 1)),
  es_capitana  INTEGER CHECK (es_capitana IN (0, 1)),
  tipo         TEXT CHECK (tipo IN ('Titular', 'Suplente')),
  PRIMARY KEY (id_partido, side, ord)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS match_goals (
  id_partido        INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  ord               INTEGER NOT NULL,
  jugadora          TEXT,
  equipo_jugadora   TEXT,
  equipo_acreditado TEXT,
  minuto            INTEGER,
  minuto_raw        TEXT,
  dorsal            INTEGER,
  tipo              TEXT CHECK (tipo IN ('Normal', 'Autogol')),
  evento_raw        TEXT,
  PRIMARY KEY (id_partido, ord)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS match_cards (
  id_partido INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  ord        INTEGER NOT NULL,
  jugadora   TEXT,
  equipo     TEXT,
  dorsal     INTEGER,
  minuto     INTEGER,
  minuto_raw TEXT,
  tipo       TEXT CHECK (tipo IN ('Amarilla', 'Roja')),
  motivo     TEXT,
  PRIMARY KEY (id_partido, ord)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS match_substitutions (
  id_partido INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  side       TEXT NOT NULL CHECK (side IN ('L', 'V')),
  ord        INTEGER NOT NULL,
  minuto     INTEGER,
  texto      TEXT NOT NULL,
  PRIMARY KEY (id_partido, side, ord)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS match_delegation (
  id_partido INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  ord        INTEGER NOT NULL,
  rol        TEXT NOT NULL,
  nombre     TEXT,
  PRIMARY KEY (id_partido, ord)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS match_staff (
  id_partido INTEGER NOT NULL REFERENCES matches(id_partido) ON DELETE CASCADE,
  side       TEXT NOT NULL CHECK (side IN ('L', 'V')),
  ord        INTEGER NOT NULL,
  rol        TEXT,
  nombre     TEXT,
  PRIMARY KEY (id_partido, side, ord)
) WITHOUT ROWID;

CREATE TABLE IF NOT EXISTS tracking (
  id_partido            INTEGER PRIMARY KEY,
  track_ord             INTEGER NOT NULL,
  estado                TEXT NOT NULL CHECK (estado IN ('Unscheduled', 'Scheduled', 'Live_Post', 'Archived')),
  fecha_partido         TEXT,
  ultima_consulta       TEXT,
  intentos_izvestaj     INTEGER NOT NULL DEFAULT 0,
  tiene_datos_completos INTEGER NOT NULL DEFAULT 0 CHECK (tiene_datos_completos IN (0, 1)),
  competicion_nombre    TEXT,
  competicion_temporada TEXT,
  fecha_str             TEXT,
  hora_str              TEXT,
  estadio               TEXT,
  jornada               TEXT
);

CREATE INDEX IF NOT EXISTS ix_tracking_ord ON tracking(track_ord);
CREATE INDEX IF NOT EXISTS ix_tracking_estado ON tracking(estado);
CREATE INDEX IF NOT EXISTS ix_tracking_jornada
  ON tracking(lower(competicion_nombre), lower(competicion_temporada), lower(jornada));

CREATE TABLE IF NOT EXISTS match_change_log (
  id          INTEGER PRIMARY KEY,
  id_partido  INTEGER NOT NULL,
  run_id      INTEGER NOT NULL REFERENCES scrape_runs(run_id),
  kind        TEXT NOT NULL CHECK (kind IN (
    'created', 'schedule_changed', 'result_published', 'payload_changed', 'state_changed'
  )),
  field       TEXT,
  old_value   TEXT,
  new_value   TEXT,
  at          TEXT NOT NULL
);

CREATE INDEX IF NOT EXISTS ix_change_log_match ON match_change_log(id_partido, at);
