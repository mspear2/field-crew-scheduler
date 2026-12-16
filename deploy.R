# Deploy the Field Crew Scheduler to Posit Connect.
#
# Two pieces of content are published, sharing the code in R/:
#   1. the Shiny app          (app.R)
#   2. the weekly digest      (digest.qmd)
#
# One-time setup on this computer, before the first run:
#   install.packages("rsconnect")
#   rsconnect::addServer("https://your-connect-server/", name = "connect")
#   rsconnect::connectUser(server = "connect")      # opens a browser to sign in
#
# Then, from the project root (open field-crew-scheduler.Rproj):
#   source("deploy.R")
#
# NOTE: this script has been checked for syntax and its file lists, but it has
# not been run against a Connect server. Expect to adjust a detail on first use.

# ---- Settings ---------------------------------------------------------------

what     <- c("app", "digest")   # deploy both, or just "app" or "digest"
dry_run  <- FALSE                # TRUE lists what would be sent and stops
run_tests <- TRUE                # run the test suite first and stop if it fails

server   <- NULL                 # e.g. "connect"; NULL uses your only registered server
account  <- NULL                 # your Connect username; NULL uses your only account

app_name    <- "field-crew-scheduler"
app_title   <- "Field Crew Scheduler"
digest_name  <- "field-crew-digest"
digest_title <- "Field Crew Weekly Digest"

# ---- Checks -----------------------------------------------------------------

stopifnot("Run this from the project root (the folder holding app.R)." =
            file.exists("app.R") && file.exists("digest.qmd") && dir.exists("R"))
what <- match.arg(what, c("app", "digest"), several.ok = TRUE)

# Files both pieces need.
shared <- c(
  list.files("R", pattern = "[.]R$", full.names = TRUE),
  "db/schema_sqlite.sql", "db/schema_sqlserver.sql",
  "data-raw/offices.csv", "data-raw/sites.csv"
)
app_files <- c("app.R", "www/styles.css", shared)
# The digest does not need the screen code.
digest_files <- c("digest.qmd", shared[!grepl("R/(mod_|ui_helpers)", shared)])

missing <- setdiff(c(app_files, digest_files), list.files(recursive = TRUE))
if (length(missing)) stop("Missing files: ", paste(missing, collapse = ", "))

# Things that must never be published.
never <- c("data/scheduler.sqlite", ".Renviron")
stopifnot(!any(never %in% c(app_files, digest_files)))

for (f in grep("[.]R$", c(app_files, digest_files), value = TRUE)) {
  tryCatch(parse(f), error = function(e) stop("Syntax error in ", f, ": ", conditionMessage(e)))
}

if (dry_run) {
  if ("app" %in% what) cat("App (", app_name, "):\n  ", paste(app_files, collapse = "\n  "), "\n\n", sep = "")
  if ("digest" %in% what) cat("Digest (", digest_name, "):\n  ", paste(digest_files, collapse = "\n  "), "\n\n", sep = "")
  cat("Dry run only. Nothing was deployed.\n")
} else {

  if (run_tests) {
    message("Running tests...")
    # The tests point the app at throwaway databases; put the settings back after.
    vars <- c("SCHED_DB_BACKEND", "SCHED_DB_PATH", "SCHED_SEED_DEMO")
    before <- Sys.getenv(vars, unset = NA)
    res <- as.data.frame(testthat::test_dir("tests/testthat", reporter = "summary",
                                            stop_on_failure = FALSE))
    for (v in vars) if (is.na(before[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(before[v]))
    if (sum(res$failed) > 0 || any(res$error)) stop("Tests failed. Nothing was deployed.")
  }

  if (!requireNamespace("rsconnect", quietly = TRUE)) stop("install.packages('rsconnect') first.")
  if (nrow(rsconnect::accounts()) == 0) {
    stop("No Connect account registered. See the one-time setup at the top of this file.")
  }

  # ---- 1. The Shiny app -----------------------------------------------------
  if ("app" %in% what) {
    message("Deploying the app...")
    rsconnect::deployApp(
      appDir = ".", appFiles = app_files, appPrimaryDoc = "app.R",
      appName = app_name, appTitle = app_title,
      server = server, account = account,
      forceUpdate = TRUE, launch.browser = FALSE)
  }

  # ---- 2. The weekly digest -------------------------------------------------
  # Needs Quarto 1.4 or later on this computer and on the Connect server.
  if ("digest" %in% what) {
    message("Deploying the digest...")
    rsconnect::deployApp(
      appDir = ".", appFiles = digest_files, appPrimaryDoc = "digest.qmd",
      appName = digest_name, appTitle = digest_title,
      server = server, account = account,
      forceUpdate = TRUE, launch.browser = FALSE)
  }

  # ---- What is left to do by hand in Connect --------------------------------
  cat("
Deployed. Still to do in Connect (first deployment only):

On BOTH the app and the digest, open the Vars panel and set:
  SCHED_DB_BACKEND = sqlserver
  SCHED_DB_SERVER, SCHED_DB_NAME            (and SCHED_DB_UID, SCHED_DB_PWD unless trusted)
  SCHED_SEED_DEMO  = false                  (or the real database is filled with demo data)
  SCHED_APP_URL    = the app's address      (used for the link in emails)
  SCHED_SMTP_HOST, SCHED_SMTP_PORT, SCHED_SMTP_USER, SCHED_SMTP_PASSWORD, SCHED_SMTP_FROM
  SCHED_TZ         = America/Chicago        (already the default)

On the app:
  Access    -> limit to the crew members or their group
  Vars      -> SCHED_ADMIN_USERS = comma-separated Connect usernames of admins

On the digest:
  Schedule  -> weekly, Sunday evening; tick 'send email after update'; choose recipients

Passwords are deliberately not sent by this script. Enter them in the Vars panel.
")
}
