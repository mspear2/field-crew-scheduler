# Storage layer -----------------------------------------------------------
# Everything that touches the database lives here. The app talks to the
# database through DBI, so the backend is chosen with environment variables:
#
#   SCHED_DB_BACKEND = "sqlite" (default, local demo) or "sqlserver"
#
# SQLite:      SCHED_DB_PATH   (default "data/scheduler.sqlite")
# SQL Server:  SCHED_DB_SERVER, SCHED_DB_NAME, and either
#              SCHED_DB_UID + SCHED_DB_PWD, or neither for a trusted connection.
#              SCHED_DB_DRIVER (default "ODBC Driver 18 for SQL Server")
#
# All SQL below sticks to syntax both backends accept (no LIMIT, no string
# concatenation, "?" placeholders only).

app_root <- function() getOption("sched.root", ".")

db_backend <- function() tolower(Sys.getenv("SCHED_DB_BACKEND", "sqlite"))

db_connect <- function() {
  if (db_backend() == "sqlserver") {
    if (!requireNamespace("odbc", quietly = TRUE)) {
      stop("The 'odbc' package is needed for SQL Server. install.packages('odbc')")
    }
    args <- list(
      drv = odbc::odbc(),
      Driver = Sys.getenv("SCHED_DB_DRIVER", "ODBC Driver 18 for SQL Server"),
      Server = Sys.getenv("SCHED_DB_SERVER"),
      Database = Sys.getenv("SCHED_DB_NAME"),
      TrustServerCertificate = Sys.getenv("SCHED_DB_TRUST_CERT", "yes")
    )
    if (nzchar(Sys.getenv("SCHED_DB_UID"))) {
      args$UID <- Sys.getenv("SCHED_DB_UID")
      args$PWD <- Sys.getenv("SCHED_DB_PWD")
    } else {
      args$Trusted_Connection <- "yes"
    }
    do.call(pool::dbPool, args)
  } else {
    path <- Sys.getenv("SCHED_DB_PATH", file.path(app_root(), "data", "scheduler.sqlite"))
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    pool::dbPool(RSQLite::SQLite(), dbname = path)
  }
}

# Create tables if missing; load simulated data if the database is empty.
db_init <- function(pool, seed = TRUE) {
  file <- if (db_backend() == "sqlserver") "schema_sqlserver.sql" else "schema_sqlite.sql"
  # A demo SQLite file made by an earlier version of the app is rebuilt from
  # scratch. (A SQL Server database is never dropped; migrate it by hand.)
  if (db_backend() != "sqlserver" && DBI::dbExistsTable(pool, "signups") &&
      DBI::dbExistsTable(pool, "trips") &&
      !("slot_no" %in% DBI::dbListFields(pool, "signups") &&
          "kind" %in% DBI::dbListFields(pool, "trips"))) {
    message("Demo database is from an older version; rebuilding it.")
    for (t in DBI::dbListTables(pool)) DBI::dbExecute(pool, paste("DROP TABLE", t))
  }
  sql <- readLines(file.path(app_root(), "db", file), warn = FALSE)
  sql <- paste(sql[!grepl("^\\s*--", sql)], collapse = "\n")
  for (stmt in strsplit(sql, ";", fixed = TRUE)[[1]]) {
    if (nzchar(trimws(stmt))) DBI::dbExecute(pool, stmt)
  }
  n <- DBI::dbGetQuery(pool, "SELECT COUNT(*) AS n FROM users")$n
  if (seed && n == 0 && Sys.getenv("SCHED_SEED_DEMO", "true") == "true") {
    seed_demo(pool)
  }
  invisible(pool)
}

# The server may run in UTC (Posit Connect usually does). "Today" and all
# timestamps use the crews' own time zone so a Sunday-evening digest does not
# think it is already Monday. Override with SCHED_TZ.
sched_tz <- function() Sys.getenv("SCHED_TZ", "America/Chicago")
today_local <- function() as.Date(format(Sys.time(), "%Y-%m-%d", tz = sched_tz()))
now_ts <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = sched_tz())

# Turn whatever is in a number box into a whole number between lo and hi.
# An empty or non-numeric box gives `default`.
clean_int <- function(x, lo, hi, default = lo) {
  x <- suppressWarnings(as.integer(x))
  if (length(x) != 1 || is.na(x)) return(default)
  min(hi, max(lo, x))
}

new_id <- function(prefix) {
  paste0(prefix, "-", paste(sample(c(0:9, letters[1:6]), 10, replace = TRUE), collapse = ""))
}

as_date <- function(x) as.Date(as.character(x))

# Read every table into a named list of data frames. The data are small
# (hundreds of rows), so the app reads the lot and does its logic in R.
db_read <- function(pool) {
  tbl <- function(name) DBI::dbGetQuery(pool, paste("SELECT * FROM", name))
  d <- list(
    offices = tbl("offices"), sites = tbl("sites"), drive_times = tbl("drive_times"),
    users = tbl("users"), skills = tbl("skills"), user_skills = tbl("user_skills"),
    trips = tbl("trips"), trip_slot_skills = tbl("trip_slot_skills"), signups = tbl("signups"),
    availability = tbl("availability"), notifications = tbl("notifications")
  )
  d$trips$trip_date <- as_date(d$trips$trip_date)
  d$trips$end_date <- as_date(d$trips$end_date)
  d$availability$start_date <- as_date(d$availability$start_date)
  d$availability$end_date <- as_date(d$availability$end_date)
  d
}

db_log <- function(conn, user_id, action, detail = NA) {
  DBI::dbExecute(conn,
    "INSERT INTO audit_log (log_id, user_id, action, detail, created_at) VALUES (?, ?, ?, ?, ?)",
    params = list(new_id("L"), user_id, action, detail, now_ts()))
}

# Trips ---------------------------------------------------------------------

# `slot_skills` is a list with one character vector of skill ids per helper
# slot (empty vector = anyone will do). `invite_mode` records who was emailed
# when the request was posted: "closest", "all" or "none".
create_trip <- function(pool, site_id, trip_date, end_date, start_time, survey_type,
                        helpers_needed, notes, requester_id, slot_skills = list(),
                        invite_mode = "none", invite_require_skills = FALSE) {
  trip_id <- new_id("T")
  pool::poolWithTransaction(pool, function(conn) {
    DBI::dbExecute(conn,
      "INSERT INTO trips (trip_id, site_id, trip_date, end_date, start_time, survey_type,
         helpers_needed, notes, requester_id, status, invite_mode, invite_require_skills,
         created_at)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, 'open', ?, ?, ?)",
      params = list(trip_id, site_id, as.character(trip_date), as.character(end_date),
                    start_time, survey_type, as.integer(helpers_needed),
                    if (is.null(notes) || !nzchar(notes)) NA else notes, requester_id,
                    invite_mode, as.integer(isTRUE(invite_require_skills)), now_ts()))
    for (slot in seq_len(min(length(slot_skills), helpers_needed))) {
      for (s in unique(slot_skills[[slot]])) {
        DBI::dbExecute(conn,
          "INSERT INTO trip_slot_skills (trip_id, slot_no, skill_id) VALUES (?, ?, ?)",
          params = list(trip_id, slot, s))
      }
    }
    db_log(conn, requester_id, "create_trip", trip_id)
  })
  trip_id
}

# A calendar event: a trip that is not a request for help. The creator leads
# it, and `crew_ids` (possibly none) are put straight onto the crew, so it is
# full from the start and nobody is invited.
create_event <- function(pool, site_id, trip_date, end_date, start_time, survey_type, notes,
                         requester_id, crew_ids = character()) {
  trip_id <- new_id("T")
  pool::poolWithTransaction(pool, function(conn) {
    DBI::dbExecute(conn,
      "INSERT INTO trips (trip_id, site_id, trip_date, end_date, start_time, survey_type,
         helpers_needed, notes, requester_id, status, kind, invite_mode, invite_require_skills,
         created_at)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, 'filled', 'event', 'none', 0, ?)",
      params = list(trip_id, site_id, as.character(trip_date), as.character(end_date),
                    start_time, survey_type, length(crew_ids),
                    if (is.null(notes) || !nzchar(notes)) NA else notes, requester_id, now_ts()))
    for (i in seq_along(crew_ids)) {
      DBI::dbExecute(conn,
        "INSERT INTO signups (signup_id, trip_id, user_id, slot_no, status, created_at)
         VALUES (?, ?, ?, ?, 'confirmed', ?)",
        params = list(new_id("G"), trip_id, crew_ids[i], i, now_ts()))
    }
    db_log(conn, requester_id, "create_event", trip_id)
  })
  trip_id
}

cancel_trip <- function(pool, trip_id, user_id) {
  pool::poolWithTransaction(pool, function(conn) {
    DBI::dbExecute(conn, "UPDATE trips SET status = 'cancelled' WHERE trip_id = ?",
                   params = list(trip_id))
    db_log(conn, user_id, "cancel_trip", trip_id)
  })
}

# Sign a user up. Sign-ups are confirmed automatically, first come first
# served. `slot_order` lists the open helper slots to try, best fit first.
# Each INSERT only succeeds while the trip is open and that slot is empty, so
# two people clicking at once cannot take the same slot.
# Returns list(result, slot_no): result is "ok", "filled" (this sign-up took
# the last slot) or "full".
signup_trip <- function(pool, trip_id, user_id, slot_order) {
  pool::poolWithTransaction(pool, function(conn) {
    got <- NA_integer_
    for (slot in slot_order) {
      n <- DBI::dbExecute(conn,
        "INSERT INTO signups (signup_id, trip_id, user_id, slot_no, status, created_at)
         SELECT ?, ?, ?, ?, 'confirmed', ?
         WHERE NOT EXISTS (SELECT 1 FROM signups WHERE trip_id = ? AND slot_no = ?)
           AND EXISTS (SELECT 1 FROM trips WHERE trip_id = ? AND status = 'open'
                         AND helpers_needed >= ?)",
        params = list(new_id("G"), trip_id, user_id, as.integer(slot), now_ts(),
                      trip_id, as.integer(slot), trip_id, as.integer(slot)))
      if (n > 0) {
        got <- as.integer(slot)
        break
      }
    }
    if (is.na(got)) return(list(result = "full", slot_no = NA_integer_))
    db_log(conn, user_id, "signup", paste(trip_id, "slot", got))
    left <- DBI::dbGetQuery(conn,
      "SELECT t.helpers_needed - (SELECT COUNT(*) FROM signups s
                                   WHERE s.trip_id = t.trip_id AND s.status = 'confirmed') AS n_left
       FROM trips t WHERE t.trip_id = ?", params = list(trip_id))$n_left
    if (left <= 0) {
      DBI::dbExecute(conn, "UPDATE trips SET status = 'filled' WHERE trip_id = ?",
                     params = list(trip_id))
      return(list(result = "filled", slot_no = got))
    }
    list(result = "ok", slot_no = got)
  })
}

# Withdraw a sign-up. Returns TRUE if this reopened a filled trip.
withdraw_trip <- function(pool, trip_id, user_id) {
  pool::poolWithTransaction(pool, function(conn) {
    DBI::dbExecute(conn, "DELETE FROM signups WHERE trip_id = ? AND user_id = ?",
                   params = list(trip_id, user_id))
    reopened <- DBI::dbExecute(conn,
      "UPDATE trips SET status = 'open' WHERE trip_id = ? AND status = 'filled'",
      params = list(trip_id))
    db_log(conn, user_id, "withdraw", trip_id)
    reopened > 0
  })
}

# Availability --------------------------------------------------------------

add_unavailable <- function(pool, user_id, start_date, end_date, reason) {
  DBI::dbExecute(pool,
    "INSERT INTO availability (avail_id, user_id, start_date, end_date, reason) VALUES (?, ?, ?, ?, ?)",
    params = list(new_id("A"), user_id, as.character(start_date), as.character(end_date),
                  if (!nzchar(reason)) NA else reason))
}

delete_unavailable <- function(pool, avail_id, user_id) {
  DBI::dbExecute(pool, "DELETE FROM availability WHERE avail_id = ? AND user_id = ?",
                 params = list(avail_id, user_id))
}

# People and sites ----------------------------------------------------------

save_user <- function(pool, user_id, display_name, email, office_id, role = NULL,
                      skill_ids = NULL, active = NULL) {
  pool::poolWithTransaction(pool, function(conn) {
    exists <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM users WHERE user_id = ?",
                              params = list(user_id))$n > 0
    if (exists) {
      DBI::dbExecute(conn,
        "UPDATE users SET display_name = ?, email = ?, office_id = ? WHERE user_id = ?",
        params = list(display_name, email, office_id, user_id))
      if (!is.null(role)) {
        DBI::dbExecute(conn, "UPDATE users SET role = ? WHERE user_id = ?",
                       params = list(role, user_id))
      }
      if (!is.null(active)) {
        DBI::dbExecute(conn, "UPDATE users SET active = ? WHERE user_id = ?",
                       params = list(as.integer(isTRUE(active)), user_id))
      }
    } else {
      DBI::dbExecute(conn,
        "INSERT INTO users (user_id, display_name, email, office_id, role, active)
         VALUES (?, ?, ?, ?, ?, 1)",
        params = list(user_id, display_name, email, office_id,
                      if (is.null(role)) "member" else role))
    }
    if (!is.null(skill_ids)) {
      DBI::dbExecute(conn, "DELETE FROM user_skills WHERE user_id = ?", params = list(user_id))
      for (s in skill_ids) {
        DBI::dbExecute(conn, "INSERT INTO user_skills (user_id, skill_id) VALUES (?, ?)",
                       params = list(user_id, s))
      }
    }
  })
}

# Add a survey site and fill in estimated drive times from every office.
add_site <- function(pool, site_name, waterbody_type, county, lat, lon, offices) {
  site_id <- new_id("S")
  dt <- estimate_drive(haversine_miles(offices$lat, offices$lon, lat, lon))
  pool::poolWithTransaction(pool, function(conn) {
    DBI::dbExecute(conn,
      "INSERT INTO sites (site_id, site_name, waterbody_type, county, lat, lon, active)
       VALUES (?, ?, ?, ?, ?, ?, 1)",
      params = list(site_id, site_name, waterbody_type, county, lat, lon))
    DBI::dbWriteTable(conn, "drive_times", append = TRUE,
      data.frame(office_id = offices$office_id, site_id = site_id, miles = dt$miles,
                 minutes = dt$minutes, method = "estimated"))
  })
  site_id
}
