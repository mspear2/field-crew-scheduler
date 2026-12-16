test_that("distance and drive estimates are sensible", {
  # Springfield to Chicago is about 175 straight-line miles.
  expect_equal(haversine_miles(39.80, -89.65, 41.88, -87.63), 178, tolerance = 0.05)
  est <- estimate_drive(100)
  expect_equal(est$miles, 130)
  expect_equal(est$minutes, 161)
  expect_equal(fmt_drive(c(45, 125)), c("45 min", "2 h 05 min"))
})

test_that("match score rewards closeness and skills, and zeroes busy people", {
  expect_equal(match_score(0, 1, TRUE), 100)
  expect_equal(match_score(180, 1, TRUE), 40)
  expect_equal(match_score(90, 0.5, TRUE), 50)
  expect_equal(match_score(10, 1, FALSE), 0)
  expect_gt(match_score(30, 1, TRUE), match_score(60, 1, TRUE))
})

test_that("date overlap handles touching and separate ranges", {
  d <- as.Date("2026-06-10")
  expect_true(date_overlap(d, d + 2, d + 2, d + 4))
  expect_false(date_overlap(d, d + 1, d + 2, d + 3))
})

test_that("slot fit picks the best slot and prefers the more demanding of equal fits", {
  slots <- list(`1` = c("A", "B"), `2` = character(), `3` = "C")
  f <- slot_fit(slots, c("A", "B"))
  expect_equal(f$frac, 1)
  expect_equal(f$slot, 1)                 # fits 1 and 2 fully; 1 asks for more
  expect_equal(f$order, c(1, 2, 3))
  g <- slot_fit(slots, "C")
  expect_equal(g$slot, 3)
  h <- slot_fit(list(`2` = c("A", "B"), `4` = c("C", "D", "E")), "A")
  expect_equal(h$slot, 2)
  expect_equal(h$frac, 0.5)
  expect_equal(h$missing, "B")
  expect_equal(slot_fit(list(), "A")$frac, 1)
})

test_that("candidates are ranked free-first and busy people are explained", {
  pool <- fresh_db()
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  ts <- trip_summary(d, as.Date("2026-06-01"))
  t <- ts[ts$n_confirmed > 0 & ts$trip_date > as.Date("2026-06-01"), ][1, ]
  cand <- rank_candidates(d, t$site_id, t$trip_date, t$end_date)
  on_trip <- c(t$requester_id, d$signups$user_id[d$signups$trip_id == t$trip_id])
  expect_true(all(!cand$available[cand$user_id %in% on_trip]))
  expect_true(all(grepl("trip", cand$conflict[cand$user_id %in% on_trip])))
  expect_false(is.unsorted(!cand$available))
  expect_false(is.unsorted(rev(cand$score[cand$available])))
  again <- rank_candidates(d, t$site_id, t$trip_date, t$end_date, exclude_trip = t$trip_id)
  expect_gt(sum(again$available), sum(cand$available))
})

test_that("seeded data has no double bookings and consistent slots", {
  pool <- fresh_db()
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  b <- busy_table(d)
  for (u in unique(b$user_id)) {
    x <- b[b$user_id == u, ]
    x <- x[order(x$start), ]
    if (nrow(x) > 1) expect_true(all(x$start[-1] > x$end[-nrow(x)]), info = u)
  }
  slots <- slot_table(d)
  expect_equal(nrow(slots), sum(d$trips$helpers_needed))
  expect_equal(sum(!is.na(slots$user_id)), nrow(d$signups))
  expect_true(all(d$trip_slot_skills$slot_no <=
                    d$trips$helpers_needed[match(d$trip_slot_skills$trip_id, d$trips$trip_id)]))
})

test_that("digest suggestions split full-skill matches from close people missing a skill", {
  pool <- fresh_db()
  on.exit(pool::poolClose(pool))
  d <- db_read(pool)
  ts <- trip_summary(d, as.Date("2026-06-01"))
  ts <- ts[ts$status == "open", ]
  for (i in seq_len(nrow(ts))) {
    s <- suggest_helpers(d, ts[i, ])
    expect_true(all(s$best$skill_frac == 1))
    expect_true(all(s$close$skill_frac < 1 & s$close$minutes <= 90))
    expect_true(all(nzchar(s$close$skills_missing)))
    expect_false(is.unsorted(s$best$minutes))
    expect_false(is.unsorted(s$close$minutes))
    expect_length(intersect(s$best$user_id, s$close$user_id), 0)
    expect_false(ts$requester_id[i] %in% c(s$best$user_id, s$close$user_id))
  }
})
