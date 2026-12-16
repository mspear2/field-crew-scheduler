-- Field crew scheduler: Microsoft SQL Server schema.
-- Run once in SSMS against the target database, or let the app run it on first start.
-- Generated from schema_sqlite.sql; keep the two files in step.
IF OBJECT_ID('offices', 'U') IS NULL
CREATE TABLE offices (
  office_id   VARCHAR(64) PRIMARY KEY,
  office_name NVARCHAR(255) NOT NULL,
  city        NVARCHAR(255),
  region      NVARCHAR(255),
  lat         FLOAT NOT NULL,
  lon         FLOAT NOT NULL,
  source      NVARCHAR(255)
);
IF OBJECT_ID('sites', 'U') IS NULL
CREATE TABLE sites (
  site_id        VARCHAR(64) PRIMARY KEY,
  site_name      NVARCHAR(255) NOT NULL,
  waterbody_type NVARCHAR(255) NOT NULL,
  county         NVARCHAR(255),
  lat            FLOAT NOT NULL,
  lon            FLOAT NOT NULL,
  active         INT NOT NULL DEFAULT 1
);
IF OBJECT_ID('drive_times', 'U') IS NULL
CREATE TABLE drive_times (
  office_id VARCHAR(64) NOT NULL,
  site_id   VARCHAR(64) NOT NULL,
  miles     FLOAT NOT NULL,
  minutes   FLOAT NOT NULL,
  method    NVARCHAR(255) NOT NULL,
  PRIMARY KEY (office_id, site_id)
);
IF OBJECT_ID('users', 'U') IS NULL
CREATE TABLE users (
  user_id      VARCHAR(64) PRIMARY KEY,
  display_name NVARCHAR(255) NOT NULL,
  email        NVARCHAR(255),
  office_id    VARCHAR(64),
  role         NVARCHAR(255) NOT NULL DEFAULT 'member',
  active       INT NOT NULL DEFAULT 1
);
IF OBJECT_ID('skills', 'U') IS NULL
CREATE TABLE skills (
  skill_id   VARCHAR(64) PRIMARY KEY,
  skill_name NVARCHAR(255) NOT NULL
);
IF OBJECT_ID('user_skills', 'U') IS NULL
CREATE TABLE user_skills (
  user_id  VARCHAR(64) NOT NULL,
  skill_id VARCHAR(64) NOT NULL,
  PRIMARY KEY (user_id, skill_id)
);
IF OBJECT_ID('trips', 'U') IS NULL
CREATE TABLE trips (
  trip_id        VARCHAR(64) PRIMARY KEY,
  site_id        VARCHAR(64) NOT NULL,
  trip_date      DATE NOT NULL,
  end_date       DATE NOT NULL,
  start_time     NVARCHAR(255),
  survey_type    NVARCHAR(255) NOT NULL,
  helpers_needed INT NOT NULL,
  notes          NVARCHAR(MAX),
  requester_id   VARCHAR(64) NOT NULL,
  status         NVARCHAR(255) NOT NULL DEFAULT 'open',
  kind           NVARCHAR(255) NOT NULL DEFAULT 'request',
  invite_mode    NVARCHAR(255) NOT NULL DEFAULT 'none',
  invite_require_skills INT NOT NULL DEFAULT 0,
  created_at     VARCHAR(19) NOT NULL
);
IF OBJECT_ID('trip_slot_skills', 'U') IS NULL
CREATE TABLE trip_slot_skills (
  trip_id  VARCHAR(64) NOT NULL,
  slot_no  INT NOT NULL,
  skill_id VARCHAR(64) NOT NULL,
  PRIMARY KEY (trip_id, slot_no, skill_id)
);
IF OBJECT_ID('signups', 'U') IS NULL
CREATE TABLE signups (
  signup_id  VARCHAR(64) PRIMARY KEY,
  trip_id    VARCHAR(64) NOT NULL,
  user_id    VARCHAR(64) NOT NULL,
  slot_no    INT NOT NULL,
  status     NVARCHAR(255) NOT NULL DEFAULT 'confirmed',
  created_at VARCHAR(19) NOT NULL,
  UNIQUE (trip_id, user_id),
  UNIQUE (trip_id, slot_no)
);
IF OBJECT_ID('availability', 'U') IS NULL
CREATE TABLE availability (
  avail_id   VARCHAR(64) PRIMARY KEY,
  user_id    VARCHAR(64) NOT NULL,
  start_date DATE NOT NULL,
  end_date   DATE NOT NULL,
  reason     NVARCHAR(255)
);
IF OBJECT_ID('notifications', 'U') IS NULL
CREATE TABLE notifications (
  notif_id     VARCHAR(64) PRIMARY KEY,
  recipient_id VARCHAR(64) NOT NULL,
  kind         NVARCHAR(255) NOT NULL,
  subject      NVARCHAR(255) NOT NULL,
  body_html    NVARCHAR(MAX) NOT NULL,
  trip_id      VARCHAR(64),
  created_at   VARCHAR(19) NOT NULL,
  sent_at      VARCHAR(19)
);
IF OBJECT_ID('audit_log', 'U') IS NULL
CREATE TABLE audit_log (
  log_id     VARCHAR(64) PRIMARY KEY,
  user_id    VARCHAR(64),
  action     NVARCHAR(255) NOT NULL,
  detail     NVARCHAR(MAX),
  created_at VARCHAR(19) NOT NULL
);
