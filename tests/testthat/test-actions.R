today <- as.Date("2026-06-01")

test_that("signing up fills a trip, emails the requester, and stops at capacity", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  ts <- trip_summary(d, today)
  t <- ts[ts$status == "open" & ts$trip_date > today, ][1, ]
  cand <- rank_candidates(d, t$site_id, t$trip_date, t$end_date, exclude_users = t$requester_id)
  free <- cand$user_id[cand$available]
  before <- nrow(d$notifications)

  for (u in free[seq_len(t$needs)]) expect_true(do_signup(pool, db_read(pool), u, t$trip_id)$ok)
  d2 <- db_read(pool)
  expect_equal(d2$trips$status[d2$trips$trip_id == t$trip_id], "filled")
  slots <- slot_table(d2)
  expect_false(anyNA(slots$user_id[slots$trip_id == t$trip_id]))
  new <- d2$notifications[d2$notifications$trip_id %in% t$trip_id & d2$notifications$kind == "filled", ]
  expect_equal(nrow(d2$notifications), before + 1)
  expect_equal(new$recipient_id, t$requester_id)
  expect_match(new$subject, "Crew filled")

  # One more person is turned away.
  expect_false(do_signup(pool, d2, free[t$needs + 1], t$trip_id)$ok)
  expect_equal(signup_trip(pool, t$trip_id, free[t$needs + 1], seq_len(t$helpers_needed))$result,
               "full")

  # Withdrawing reopens the trip and tells the requester.
  do_withdraw(pool, d2, free[1], t$trip_id)
  d3 <- db_read(pool)
  expect_equal(d3$trips$status[d3$trips$trip_id == t$trip_id], "open")
  expect_true("reopened" %in% d3$notifications$kind)
})

test_that("helpers land in the slot that fits their skills", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  lead <- d$users$user_id[5]
  day <- today + 70
  expect_true(do_post(pool, d, lead, d$sites$site_id[1], day, 1, "07:30", "Fyke netting", 3, "",
                      list("K01", character(), "K06"), "none", today = today)$ok)
  d2 <- db_read(pool)
  trip <- d2$trips$trip_id[d2$trips$requester_id == lead & d2$trips$trip_date == day]
  expect_equal(d2$trips$invite_mode[d2$trips$trip_id == trip], "none")
  expect_equal(sum(d2$notifications$kind == "invite"), 0)
  has <- split(d2$user_skills$skill_id, d2$user_skills$user_id)
  free <- setdiff(d2$users$user_id, c(lead, busy_table(d2)$user_id[busy_table(d2)$start <= day &
                                                                      busy_table(d2)$end >= day]))
  mussel <- free[vapply(free, function(u) "K06" %in% has[[u]] && !"K01" %in% has[[u]], logical(1))][1]
  neither <- free[vapply(free, function(u) !any(c("K01", "K06") %in% has[[u]]), logical(1))][1]
  skip_if(is.na(mussel) || is.na(neither))
  do_signup(pool, db_read(pool), mussel, trip)
  do_signup(pool, db_read(pool), neither, trip)
  slots <- slot_table(db_read(pool))
  slots <- slots[slots$trip_id == trip, ]
  expect_equal(slots$user_id[slots$slot_no == 3], mussel)   # the Mussel ID slot
  expect_equal(slots$user_id[slots$slot_no == 2], neither)  # the "any skills" slot
  expect_true(is.na(slots$user_id[slots$slot_no == 1]))
})

test_that("days marked unavailable are hard blocks", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  ts <- trip_summary(d, today)
  t <- ts[ts$status == "open" & ts$trip_date > today, ][1, ]
  cand <- rank_candidates(d, t$site_id, t$trip_date, t$end_date, exclude_users = t$requester_id)
  free <- cand$user_id[cand$available]
  u <- free[1]
  expect_true(do_unavailable(pool, d, u, t$trip_date, t$trip_date, "Leave")$ok)
  d2 <- db_read(pool)
  mine <- rank_trips_for_user(d2, u, today)
  expect_true(mine$blocked[mine$trip_id == t$trip_id])
  # Cannot sign up, even with the double-booking override.
  expect_false(do_signup(pool, d2, u, t$trip_id)$ok)
  res <- do_signup(pool, d2, u, t$trip_id, allow_conflict = TRUE)
  expect_false(res$ok)
  expect_match(res$msg, "Leave")
  # Cannot post a request or add an event, with or without the override.
  site <- d$sites$site_id[1]
  res <- do_post(pool, d2, u, site, t$trip_date, 1, "07:00", "Creel survey", 1, "", list(), "none",
                 allow_conflict = TRUE, today = today)
  expect_false(res$ok)
  expect_null(res$conflict)
  expect_false(do_event(pool, d2, u, site, t$trip_date, 1, "07:00", "Creel survey", "",
                        allow_conflict = TRUE, today = today)$ok)
  # Nobody else can put them on a crew.
  res <- do_event(pool, d2, free[2], site, t$trip_date, 1, "07:00", "Creel survey", "", u,
                  today = today)
  expect_false(res$ok)
  expect_match(res$msg, "is unavailable then \\(Leave\\)")
  expect_equal(nrow(db_read(pool)$trips), nrow(d$trips))
  # And a block cannot be laid over a trip someone is already on.
  expect_true(do_signup(pool, d2, free[3], t$trip_id)$ok)
  res <- do_unavailable(pool, db_read(pool), free[3], t$trip_date, t$trip_date, "Training")
  expect_false(res$ok)
  expect_match(res$msg, "Withdraw")
  # Removing the block frees the person again.
  x <- db_read(pool)
  delete_unavailable(pool, x$availability$avail_id[x$availability$user_id == u &
                                                      x$availability$start_date == t$trip_date], u)
  expect_true(do_signup(pool, db_read(pool), u, t$trip_id)$ok ||
                trip_summary(db_read(pool), today)$needs[ts$trip_id == t$trip_id] == 0)
})

test_that("double booking over another trip is refused unless explicitly allowed", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  site <- d$sites$site_id[1]
  day <- today + 90
  leads <- d$users$user_id[c(5, 6)]
  for (l in leads) {
    expect_true(do_post(pool, db_read(pool), l, site, day, 1, "07:00", "Creel survey", 2, "",
                        list(), "none", today = today)$ok)
  }
  d2 <- db_read(pool)
  trips <- d2$trips$trip_id[d2$trips$trip_date == day & d2$trips$requester_id %in% leads]
  # The lead cannot join their own trip.
  expect_false(do_signup(pool, d2, leads[1], trips[1])$ok)
  u <- d$users$user_id[9]
  expect_true(do_signup(pool, d2, u, trips[1])$ok)
  d3 <- db_read(pool)
  res <- do_signup(pool, d3, u, trips[2])
  expect_false(res$ok)
  expect_match(res$msg, "not free")
  mine <- rank_trips_for_user(d3, u, today)
  expect_false(mine$blocked[mine$trip_id == trips[2]])
  clash <- conflicts_for(d3, u, day, day)
  expect_equal(nrow(clash), 1)
  expect_match(clash$what, "Helping on trip")
  res <- do_signup(pool, d3, u, trips[2], allow_conflict = TRUE)
  expect_true(res$ok)
  expect_match(res$msg, "double booked")
  d4 <- db_read(pool)
  expect_equal(nrow(conflicts_for(d4, u, day, day)), 2)
  # A lead posting over a trip they already lead: refused by default, flagged
  # as a conflict, and allowed once confirmed.
  res <- do_post(pool, d4, leads[1], site, day, 1, "07:00", "Creel survey", 2, "", list(), "none",
                 today = today)
  expect_false(res$ok)
  expect_true(res$conflict)
  res <- do_post(pool, d4, leads[1], site, day, 1, "07:00", "Creel survey", 2, "", list(), "none",
                 allow_conflict = TRUE, today = today)
  expect_true(res$ok)
  expect_match(res$msg, "double booked")
  log <- DBI::dbGetQuery(pool, "SELECT action FROM audit_log")$action
  expect_equal(sum(log == "double_booking"), 2)
})

test_that("posting emails the people the request says to email", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  lead <- d$users$user_id[5]
  site <- d$sites$site_id[1]
  invites <- function(day) {
    x <- db_read(pool)
    id <- x$trips$trip_id[x$trips$requester_id == lead & x$trips$trip_date == day]
    x$notifications$recipient_id[x$notifications$kind == "invite" & x$notifications$trip_id %in% id]
  }
  slots <- list(c("K01", "K02"), "K06")

  # Five closest free people, skills ignored.
  do_post(pool, d, lead, site, today + 60, 1, "07:30", "Fyke netting", 2, "", slots, "closest",
          today = today)
  a <- invites(today + 60)
  cand <- rank_candidates(d, site, today + 60, today + 60, slots, exclude_users = lead)
  cand <- cand[cand$available, ]
  expect_setequal(a, cand$user_id[order(cand$minutes)][1:5])

  # Five closest free people who fully fit a slot.
  do_post(pool, db_read(pool), lead, site, today + 61, 1, "07:30", "Fyke netting", 2, "", slots,
          "closest", require_skills = TRUE, today = today)
  b <- invites(today + 61)
  d2 <- db_read(pool)
  has <- split(d2$user_skills$skill_id, d2$user_skills$user_id)
  expect_lte(length(b), 5)
  expect_true(all(vapply(b, function(u) all(c("K01", "K02") %in% has[[u]]) || "K06" %in% has[[u]],
                         logical(1))))

  # A helper with no skills listed accepts anyone, so the filter passes everyone
  # and the result is simply the five closest free people.
  do_post(pool, db_read(pool), lead, site, today + 63, 1, "07:30", "Fyke netting", 2, "",
          list("K06", character()), "closest", require_skills = TRUE, today = today)
  x <- db_read(pool)
  cand <- rank_candidates(x, site, today + 63, today + 63, list(), exclude_users = lead,
                          exclude_trip = x$trips$trip_id[x$trips$trip_date == today + 63 &
                                                           x$trips$requester_id == lead])
  cand <- cand[cand$available, ]
  expect_setequal(invites(today + 63), cand$user_id[order(cand$minutes)][1:5])

  # Everyone except the requester and inactive members.
  save_user(pool, d$users$user_id[9], "Gone Away", "x@example.org", d$users$office_id[9],
            active = FALSE)
  do_post(pool, db_read(pool), lead, site, today + 62, 1, "07:30", "Fyke netting", 1, "", list(),
          "all", today = today)
  e <- invites(today + 62)
  expect_setequal(e, setdiff(d$users$user_id, c(lead, d$users$user_id[9])))
  x <- db_read(pool)
  expect_match(x$notifications$body_html[x$notifications$kind == "invite"][1], "Helper 1")

  # Cancelling tells the helpers and frees their calendars.
  id <- x$trips$trip_id[x$trips$requester_id == lead & x$trips$trip_date == today + 60]
  expect_true(do_signup(pool, x, a[1], id)$ok)
  expect_false(do_cancel(pool, db_read(pool), a[1], id)$ok)
  expect_true(do_cancel(pool, db_read(pool), lead, id)$ok)
  y <- db_read(pool)
  expect_equal(y$notifications$recipient_id[y$notifications$kind == "cancelled"], a[1])
  expect_false(any(busy_table(y)$trip_id %in% id))
})

test_that("events go on the calendar without a request, and assigned crew are emailed", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  lead <- d$users$user_id[5]
  site <- d$sites$site_id[1]
  n_notes <- nrow(d$notifications)

  # Lead-only: on the calendar, nothing open, nobody emailed.
  res <- do_event(pool, d, lead, site, today + 80, 1, "07:30", "Creel survey", "", today = today)
  expect_true(res$ok)
  d2 <- db_read(pool)
  solo <- d2$trips[d2$trips$requester_id == lead & d2$trips$trip_date == today + 80, ]
  expect_equal(solo$kind, "event")
  expect_equal(solo$helpers_needed, 0)
  expect_equal(solo$status, "filled")
  expect_equal(nrow(d2$notifications), n_notes)
  expect_true(any(busy_table(d2)$trip_id %in% solo$trip_id))
  expect_equal(trip_summary(d2, today)$needs[d2$trips$trip_id == solo$trip_id], 0)

  # With a pre-arranged crew: each is on the trip and gets the details and
  # the drive time from their own office.
  crew <- d$users$user_id[c(8, 12)]
  # crew[2] is already helping on another trip that day.
  do_post(pool, db_read(pool), d$users$user_id[20], site, today + 81, 1, "07:00", "Creel survey",
          1, "", list(), "none", today = today)
  x <- db_read(pool)
  other <- x$trips$trip_id[x$trips$requester_id == d$users$user_id[20] & x$trips$trip_date == today + 81]
  expect_true(do_signup(pool, x, crew[2], other)$ok)
  res <- do_event(pool, db_read(pool), lead, site, today + 81, 2, "06:30", "Fyke netting",
                  "Bring waders", crew, today = today)
  expect_true(res$ok)
  expect_match(res$msg, "2 crew members emailed")
  expect_match(res$msg, "1 of them is now double booked")
  d3 <- db_read(pool)
  ev <- d3$trips[d3$trips$requester_id == lead & d3$trips$trip_date == today + 81, ]
  expect_equal(ev$helpers_needed, 2)
  expect_setequal(d3$signups$user_id[d3$signups$trip_id == ev$trip_id], crew)
  mail <- d3$notifications[d3$notifications$kind == "assigned", ]
  expect_setequal(mail$recipient_id, crew)
  m1 <- mail$body_html[mail$recipient_id == crew[1]]
  u1 <- d$users[d$users$user_id == crew[1], ]
  dt <- d$drive_times[d$drive_times$office_id == u1$office_id & d$drive_times$site_id == site, ]
  expect_match(m1, "assigned you as a crew member")
  expect_match(m1, fmt_drive(dt$minutes), fixed = TRUE)
  expect_match(m1, d$offices$office_name[d$offices$office_id == u1$office_id], fixed = TRUE)
  expect_match(m1, "Bring waders")
  expect_false(grepl("double books you", m1))
  expect_match(mail$body_html[mail$recipient_id == crew[2]], "double books you")

  # The creator's own clash needs confirming, as elsewhere.
  res <- do_event(pool, d3, lead, site, today + 81, 1, "07:30", "Creel survey", "", today = today)
  expect_true(res$conflict)
  expect_true(do_event(pool, d3, lead, site, today + 81, 1, "07:30", "Creel survey", "",
                       allow_conflict = TRUE, today = today)$ok)

  # A crew member who withdraws reopens that place and the lead is told.
  do_withdraw(pool, db_read(pool), crew[1], ev$trip_id)
  d4 <- db_read(pool)
  expect_equal(d4$trips$status[d4$trips$trip_id == ev$trip_id], "open")
  expect_true("reopened" %in% d4$notifications$kind)
})

test_that("admins can change every part of a member record", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  u <- d$users$user_id[4]
  save_user(pool, u, "New Name", "new@example.org", d$offices$office_id[7], role = "admin",
            active = FALSE, skill_ids = c("K03", "K08"))
  x <- db_read(pool)
  row <- x$users[x$users$user_id == u, ]
  expect_equal(row$display_name, "New Name")
  expect_equal(row$email, "new@example.org")
  expect_equal(row$office_id, d$offices$office_id[7])
  expect_equal(row$role, "admin")
  expect_equal(row$active, 0)
  expect_setequal(x$user_skills$skill_id[x$user_skills$user_id == u], c("K03", "K08"))
})

test_that("new sites get drive times from every office", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  id <- add_site(pool, "Test Creek", "Stream", "Sangamon", 39.8, -89.6, d$offices)
  expect_equal(sum(db_read(pool)$drive_times$site_id == id), nrow(d$offices))
})

test_that("an old demo database is rebuilt with the new tables", {
  path <- tempfile(fileext = ".sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "CREATE TABLE signups (signup_id TEXT, trip_id TEXT, user_id TEXT)")
  DBI::dbExecute(con, "CREATE TABLE users (user_id TEXT)")
  DBI::dbExecute(con, "CREATE TABLE trips (trip_id TEXT)")
  DBI::dbDisconnect(con)
  Sys.setenv(SCHED_DB_PATH = path, SCHED_SEED_DEMO = "false")
  pool <- db_connect()
  on.exit(pool::poolClose(pool))
  expect_message(db_init(pool), "rebuilding")
  expect_true("slot_no" %in% DBI::dbListFields(pool, "signups"))
  expect_true(DBI::dbExistsTable(pool, "trip_slot_skills"))
})

test_that("bad form input is refused with a message instead of an error", {
  pool <- fresh_db(today)
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  u <- d$users$user_id[5]
  site <- d$sites$site_id[1]
  post <- function(...) do_post(pool, d, u, ..., today = today)
  expect_match(post(site, today + 95, NA, "07:00", "Creel survey", 2, "")$msg, "how many days")
  expect_match(post(site, today + 95, "", "07:00", "Creel survey", 2, "")$msg, "how many days")
  expect_match(post(site, today + 95, 1, "07:00", "Creel survey", NA, "")$msg, "1 to 8 helpers")
  expect_match(post("", today + 95, 1, "07:00", "Creel survey", 2, "")$msg, "survey site")
  expect_match(post("not-a-site", today + 95, 1, "07:00", "Creel survey", 2, "")$msg, "survey site")
  expect_match(post(site, today - 1, 1, "07:00", "Creel survey", 2, "")$msg, "today onward")
  expect_match(post(site, as.Date(NA), 1, "07:00", "Creel survey", 2, "")$msg, "today onward")
  expect_match(do_event(pool, d, u, site, today + 95, NULL, "07:00", "Creel survey", "",
                        today = today)$msg, "how many days")
  expect_equal(nrow(db_read(pool)$trips), nrow(d$trips))
  # Out-of-range numbers are pulled back into range rather than refused.
  expect_true(post(site, today + 95, 40, "07:00", "Creel survey", 12, "", list(), "none")$ok)
  x <- db_read(pool)
  new <- x$trips[x$trips$requester_id == u & x$trips$trip_date == today + 95, ]
  expect_equal(new$helpers_needed, 8)
  expect_equal(as.integer(new$end_date - new$trip_date), 13)
  # Withdrawing from a trip you are not on, or cancelling twice, is refused.
  expect_false(do_withdraw(pool, x, d$users$user_id[9], new$trip_id)$ok)
  expect_true(do_cancel(pool, x, u, new$trip_id)$ok)
  expect_false(do_cancel(pool, db_read(pool), u, new$trip_id)$ok)
  expect_equal(clean_int("abc", 1, 5, NA), NA)
  expect_equal(clean_int(3.9, 1, 5), 3)
})
