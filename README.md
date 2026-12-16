# Field Crew Scheduler

A Shiny app for IDNR field crews to ask for help on survey trips and sign up
for each other's trips. It ranks people by how close their home office is to
the survey site, whether they are free, and whether they have the skills asked
for. A scheduled Quarto digest emails the trips that are still short-handed.

This is a prototype running on simulated data. The waterbodies are real
Illinois rivers, streams and lakes; the people and trips are invented.

## Run it locally

Open `field-crew-scheduler.Rproj` in RStudio so the working directory is this
folder (the app finds its files by relative path), then:

```r
install.packages(c("shiny", "bslib", "bsicons", "leaflet", "reactable", "DBI", "RSQLite",
                   "pool", "maps", "htmltools", "blastula", "testthat"))
shiny::runApp()
```

The first run creates `data/scheduler.sqlite` and fills it with demo data dated
around today. Delete that file to start over. A demo file left by an older
version of the app is rebuilt automatically. Locally there is no login, so the
app runs in demo mode with a "Viewing as" switcher in the top bar. Pick
Avery Ashgrove to see the Admin tab.

Render the digest with `quarto render digest.qmd` (Quarto 1.4 or later). The
email Connect would send is previewed in `email-preview/index.html`.

Run the tests with `testthat::test_dir("tests/testthat")`.

## What is in here

| File | What it does |
|---|---|
| `app.R` | Starts the app, works out who is signed in, wires the screens together |
| `R/db.R` | All database reads and writes (DBI; SQLite or SQL Server) |
| `R/matching.R` | Distance, availability and the match score. Plain R, no Shiny |
| `R/actions.R` | The rules behind each button: sign up, withdraw, post, cancel |
| `R/notify.R` | Email text, the outbox, SMTP sending |
| `R/seed.R` | Simulated demo data |
| `R/mod_*.R` | One file per screen (Shiny modules) |
| `digest.qmd` | Scheduled digest; `format: email` so Connect sends it |
| `db/schema_*.sql` | Table definitions for SQLite and SQL Server |
| `data-raw/` | Office and site lists, and the drive-time routing script |
| `deploy.R` | Deploys the app and the digest to Connect |

## How it works

- **Drive time** comes from the `drive_times` table: one row per office and
  site. The demo fills it with an estimate (straight-line miles x 1.3, at
  50 mph, plus 5 minutes). `data-raw/compute_drive_times.R` replaces the
  estimates with routed times from OSRM; it has not been run yet.
- **Helper slots**: a request for 3 helpers has slots 1 to 3, and each slot
  can list its own skills (blank = anyone). When someone signs up they are
  placed in the open slot their skills fit best; among equal fits, the slot
  asking for more, so "anyone" slots stay free for people who fit nothing else.
- **Free or busy**: a person is busy on a day they marked unavailable, are
  signed up for another trip, or are leading a trip.
- **Days marked "cannot help" are hard blocks.** Nobody can sign up, post,
  add an event, or be put on a crew over them, and there is no override. They
  also cannot be laid over a trip the person is already on; withdraw first.
- **Double booking between trips is allowed, with two confirmations**, both when signing up
  and when posting a request. A busy person sees a
  red "Not free" button. Clicking it shows what they are already booked on;
  if they continue, a second box shows their whole schedule for those days and
  asks again. Double-booked days are red on the calendar, the team grid and
  trip lists, and each one is written to `audit_log`.
- **Match score** (0 to 100): 60% closeness (falls to zero at a 3-hour drive),
  40% share of the skills they have for the open slot they fit best. Busy
  people score 0. The weights are in `match_score()` in `R/matching.R`.
- **Emails when a request is posted**: the requester chooses the 5 closest
  people who are free (optionally only those with every skill wanted from at
  least one helper; a helper with no skills listed accepts anyone, so then
  everyone passes), all members, or nobody. The choice is stored on the trip
  (`invite_mode`, `invite_require_skills`).
- **Calendar events**: from My schedule, "Add event" puts a trip you lead on
  the calendar without posting a request, either on your own or with a crew
  you name. Named crew are placed on the trip directly and emailed the details
  with the drive time from their own home office. Events are rows in `trips`
  with `kind = 'event'`. If a named crew member withdraws, that place opens up
  on the trip board like any other request.
- **Sign-ups are automatic**, first come first served. When the last slot is
  taken the requester gets an email. If a helper withdraws from a full trip it
  reopens and the requester is told.
- **The weekly digest** lists open requests first, then all planned activity.
  For each open request it suggests two groups (`suggest_helpers()`):
  *best matches* are free and have every skill for at least one open slot,
  nearest first; *close by, missing a skill* are free people within a
  90-minute drive who lack something, with the missing skill named.

## Moving to Posit Connect and SQL Server

Set these in the content's **Vars** panel on Connect (for both the app and the
digest). Nothing is read from `.Renviron` by this code.

| Variable | Purpose |
|---|---|
| `SCHED_DB_BACKEND` | `sqlserver` (default is `sqlite`) |
| `SCHED_DB_SERVER`, `SCHED_DB_NAME` | SQL Server host and database |
| `SCHED_DB_UID`, `SCHED_DB_PWD` | SQL login. Leave both unset for a trusted connection |
| `SCHED_DB_DRIVER` | ODBC driver name, default `ODBC Driver 18 for SQL Server` |
| `SCHED_SEED_DEMO` | `false` to start with empty tables instead of demo data |
| `SCHED_DEMO_MODE` | `true` keeps the "Viewing as" switcher on Connect; `false` or unset uses the Connect login |
| `SCHED_ADMIN_USERS` | Comma-separated Connect usernames who are always admins |
| `SCHED_TZ` | Time zone used for "today" and timestamps, default `America/Chicago`. Connect servers usually run in UTC |
| `SCHED_APP_URL` | The app's URL, used for the link in emails |
| `SCHED_SMTP_HOST`, `SCHED_SMTP_PORT`, `SCHED_SMTP_USER`, `SCHED_SMTP_PASSWORD`, `SCHED_SMTP_FROM` | Mail server for "request filled" and invitation emails |
| `SCHED_PERSONAL_DIGEST` | `true` to also send each person their own "trips near you" email |

Steps:

1. Create an empty SQL Server database and run `db/schema_sqlserver.sql` in
   SSMS (the app will also create missing tables itself on start).
2. Install the `odbc` package and confirm the Connect server has the Microsoft
   ODBC driver.
3. Run `source("deploy.R")`, then set the variables above on both pieces of
   content.
4. On the digest, open **Schedule**, set it to weekly on Sunday evening (for
   example 6:00 pm), tick "send email after update" and choose the recipients.
   The schedule lives in Connect, not in the code.

**The SQL Server path has not been tested.** The code was written to be
portable (parameterised queries, no SQLite-only syntax) and tested end to end
on SQLite only. Expect to fix a detail or two on the first connection.

**SQLite on Connect is for a quick look only.** The file lives inside the
deployed bundle, so it resets on every deploy, and the app and the digest each
get their own copy.

### Signing in

On Connect the app reads the username from `session$user`. The first time
someone opens the app it asks for their name, email, home office and skills,
then creates their row in `users`. Set the content's access to "specific users
or groups" so only crew members can reach it.

### Email: what works without IT, and what needs them

- **The digest** uses Connect's own mail. Connect can only send it to people
  with accounts on that Connect server, chosen in the schedule settings. It is
  one email, the same for everyone.
- **"Your request is filled", invitations, cancellations and personal digests**
  go to one specific person, which Connect's report email cannot do. Those are
  sent by SMTP through the `blastula` package, so they need a mail relay and
  credentials from IT. Until those are set, the emails wait in the outbox
  (Admin tab) and nothing is lost.

## Safeguards

- Every button's action is checked on the server (who may cancel, who is an
  admin, whether dates and numbers make sense), not only in the browser.
- An unexpected error in an action shows a message and leaves the session
  running; the detail goes to the R log.
- Cancelling a trip asks for confirmation, since helpers are emailed.
- Screens redraw only when the data changes. The app re-reads the database
  after each change and once a minute to pick up changes made elsewhere.

## Known gaps

- Office list: the Springfield, regional, Charleston, Savanna and Victoria
  offices come from IDNR web pages. The rest (`source = placeholder` in
  `data-raw/offices.csv`) are IDNR hatcheries and state sites standing in for
  real district offices. Replace the file with the real list.
- Site coordinates in `data-raw/sites.csv` are approximate.
- Changes made by other R processes on Connect show up within a minute, not
  instantly.
- An admin edits members who already exist. New members are created when they
  first open the app on Connect.
- No Teams notifications yet; the outbox table is the place to add them.
