-- Field crew scheduler: SQLite schema (local development and demo).
-- Keep table and column names identical to schema_sqlserver.sql.
CREATE TABLE IF NOT EXISTS offices (
  office_id   TEXT PRIMARY KEY,
  office_name TEXT NOT NULL,
  city        TEXT,
  region      TEXT,
  lat         REAL NOT NULL,
  lon         REAL NOT NULL,
  source      TEXT
);
CREATE TABLE IF NOT EXISTS sites (
  site_id        TEXT PRIMARY KEY,
  site_name      TEXT NOT NULL,
  waterbody_type TEXT NOT NULL,
  county         TEXT,
  lat            REAL NOT NULL,
  lon            REAL NOT NULL,
  active         INTEGER NOT NULL DEFAULT 1
);
CREATE TABLE IF NOT EXISTS drive_times (
  office_id TEXT NOT NULL,
  site_id   TEXT NOT NULL,
  miles     REAL NOT NULL,
  minutes   REAL NOT NULL,
  method    TEXT NOT NULL,
  PRIMARY KEY (office_id, site_id)
);
CREATE TABLE IF NOT EXISTS users (
  user_id      TEXT PRIMARY KEY,
  display_name TEXT NOT NULL,
  email        TEXT,
  office_id    TEXT,
  role         TEXT NOT NULL DEFAULT 'member',
  active       INTEGER NOT NULL DEFAULT 1
);
CREATE TABLE IF NOT EXISTS skills (
  skill_id   TEXT PRIMARY KEY,
  skill_name TEXT NOT NULL
);
CREATE TABLE IF NOT EXISTS user_skills (
  user_id  TEXT NOT NULL,
  skill_id TEXT NOT NULL,
  PRIMARY KEY (user_id, skill_id)
);
CREATE TABLE IF NOT EXISTS trips (
  trip_id        TEXT PRIMARY KEY,
  site_id        TEXT NOT NULL,
  trip_date      TEXT NOT NULL,
  end_date       TEXT NOT NULL,
  start_time     TEXT,
  survey_type    TEXT NOT NULL,
  helpers_needed INTEGER NOT NULL,
  notes          TEXT,
  requester_id   TEXT NOT NULL,
  status         TEXT NOT NULL DEFAULT 'open',
  kind           TEXT NOT NULL DEFAULT 'request',
  invite_mode    TEXT NOT NULL DEFAULT 'none',
  invite_require_skills INTEGER NOT NULL DEFAULT 0,
  created_at     TEXT NOT NULL
);
-- Skills asked for, per helper slot (slot_no runs 1..helpers_needed).
-- A slot with no rows here is open to anyone.
CREATE TABLE IF NOT EXISTS trip_slot_skills (
  trip_id  TEXT NOT NULL,
  slot_no  INTEGER NOT NULL,
  skill_id TEXT NOT NULL,
  PRIMARY KEY (trip_id, slot_no, skill_id)
);
CREATE TABLE IF NOT EXISTS signups (
  signup_id  TEXT PRIMARY KEY,
  trip_id    TEXT NOT NULL,
  user_id    TEXT NOT NULL,
  slot_no    INTEGER NOT NULL,
  status     TEXT NOT NULL DEFAULT 'confirmed',
  created_at TEXT NOT NULL,
  UNIQUE (trip_id, user_id),
  UNIQUE (trip_id, slot_no)
);
CREATE TABLE IF NOT EXISTS availability (
  avail_id   TEXT PRIMARY KEY,
  user_id    TEXT NOT NULL,
  start_date TEXT NOT NULL,
  end_date   TEXT NOT NULL,
  reason     TEXT
);
CREATE TABLE IF NOT EXISTS notifications (
  notif_id     TEXT PRIMARY KEY,
  recipient_id TEXT NOT NULL,
  kind         TEXT NOT NULL,
  subject      TEXT NOT NULL,
  body_html    TEXT NOT NULL,
  trip_id      TEXT,
  created_at   TEXT NOT NULL,
  sent_at      TEXT
);
CREATE TABLE IF NOT EXISTS audit_log (
  log_id     TEXT PRIMARY KEY,
  user_id    TEXT,
  action     TEXT NOT NULL,
  detail     TEXT,
  created_at TEXT NOT NULL
);
