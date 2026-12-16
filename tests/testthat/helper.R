options(sched.root = normalizePath(file.path("..", "..")))
for (f in list.files(file.path(getOption("sched.root"), "R"), pattern = "[.]R$", full.names = TRUE)) {
  if (!grepl("mod_", f)) source(f)
}

# A fresh seeded SQLite database for each test that asks for one.
fresh_db <- function(today = as.Date("2026-06-01")) {
  Sys.setenv(SCHED_DB_BACKEND = "sqlite", SCHED_DB_PATH = tempfile(fileext = ".sqlite"),
             SCHED_SEED_DEMO = "false")
  pool <- db_connect()
  db_init(pool)
  seed_demo(pool, today)
  pool
}
