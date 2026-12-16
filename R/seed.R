# Simulated data ------------------------------------------------------------
# Loads a believable demo: real Illinois waterbodies and IDNR office towns,
# fictional people, and trips dated around today so the demo never goes stale.
# Runs only when the database is empty. Set SCHED_SEED_DEMO=false to skip.

survey_types <- c("Boat electrofishing", "Fyke netting", "Gill netting",
                  "Stream basin survey", "Creel survey", "Water quality", "Mussel survey",
                  "Aquatic vegetation survey")

seed_demo <- function(pool, today = today_local()) {
  old_seed <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()) else NULL
  on.exit(if (is.null(old_seed)) rm(".Random.seed", envir = globalenv())
          else assign(".Random.seed", old_seed, envir = globalenv()))
  set.seed(1867)

  offices <- utils::read.csv(file.path(app_root(), "data-raw", "offices.csv"))
  sites <- utils::read.csv(file.path(app_root(), "data-raw", "sites.csv"))
  sites$active <- 1L

  # Drive times: every office to every site, estimated from straight-line distance.
  grid <- expand.grid(o = seq_len(nrow(offices)), s = seq_len(nrow(sites)))
  est <- estimate_drive(haversine_miles(offices$lat[grid$o], offices$lon[grid$o],
                                        sites$lat[grid$s], sites$lon[grid$s]))
  drive_times <- data.frame(office_id = offices$office_id[grid$o], site_id = sites$site_id[grid$s],
                            miles = est$miles, minutes = est$minutes, method = "estimated")

  skills <- data.frame(
    skill_id = sprintf("K%02d", 1:9),
    skill_name = c("Boat operator", "Electrofishing certified", "Trailer towing",
                   "Advanced fish ID", "Net setting and pulling", "Mussel ID",
                   "Water quality sonde", "First aid / CPR", "Backpack electrofisher"))

  first <- c("Avery", "Jordan", "Casey", "Riley", "Morgan", "Taylor", "Quinn", "Reese", "Dakota",
             "Skyler", "Rowan", "Emerson", "Hayden", "Parker", "Sawyer", "Finley", "Harper",
             "Kendall", "Logan", "Marlow", "Blake", "Devon", "Ellis", "Frankie", "Greer", "Jules",
             "Kit", "Lane", "Micah", "Noel", "Oakley", "Perry")
  last <- c("Ashgrove", "Birchfield", "Coldwater", "Driftwood", "Elmsworth", "Foxglove",
            "Greenbriar", "Hollowell", "Ironwood", "Juniper", "Kettlebrook", "Larkspur",
            "Marshfield", "Nettleton", "Oxbow", "Pikeford", "Quillback", "Reedmoor", "Sandbar",
            "Thistlewood", "Underhill", "Vandermeer", "Whitlock", "Yarrow", "Alderbank",
            "Bluegill", "Cattail", "Dunlin", "Eddystone", "Fernhollow", "Gravelbar", "Heronwood")
  n <- length(first)
  users <- data.frame(
    user_id = tolower(paste0(substr(first, 1, 1), last)),
    display_name = paste(first, last),
    office_id = c(offices$office_id, sample(offices$office_id, n - nrow(offices), replace = TRUE)),
    role = c("admin", rep("member", n - 1)), active = 1L)
  users$email <- paste0(users$user_id, "@example.org")
  users <- users[, c("user_id", "display_name", "email", "office_id", "role", "active")]

  user_skills <- do.call(rbind, lapply(users$user_id, function(id) {
    data.frame(user_id = id, skill_id = sample(skills$skill_id, sample(2:6, 1)))
  }))

  # Days people have blocked out.
  reasons <- c("Annual leave", "Training", "Hatchery duty", "Regional meeting", "Boat in the shop")
  availability <- do.call(rbind, lapply(sample(users$user_id, 18), function(id) {
    start <- today + sample(0:30, 1)
    data.frame(avail_id = new_id("A"), user_id = id, start_date = start,
               end_date = start + sample(0:4, 1), reason = sample(reasons, 1))
  }))

  # Trips. Each lead surveys sites near their own office.
  by_type <- list(
    River = c("Boat electrofishing", "Fyke netting", "Gill netting", "Mussel survey", "Water quality"),
    Stream = c("Stream basin survey", "Mussel survey", "Water quality"),
    Lake = c("Boat electrofishing", "Fyke netting", "Gill netting", "Creel survey",
             "Aquatic vegetation survey"))
  skills_for <- list(
    "Boat electrofishing" = c("K01", "K02", "K04"), "Fyke netting" = c("K01", "K05"),
    "Gill netting" = c("K01", "K05", "K04"), "Stream basin survey" = c("K09", "K04"),
    "Creel survey" = character(), "Water quality" = "K07", "Mussel survey" = "K06",
    "Aquatic vegetation survey" = "K01")
  note_bank <- c("Meet at the boat ramp. Bring waders and rain gear.",
                 "Long day, pack a lunch. Two boats if we get enough hands.",
                 "Wadeable reach, hip boots are fine.",
                 "Night sampling, we launch at dusk.",
                 "Need one person comfortable backing a trailer.", NA, NA)

  n_trips <- 46
  leads <- sample(users$user_id, 14)
  trips <- data.frame()
  slot_skills <- data.frame()
  signups <- data.frame()
  busy <- data.frame(user_id = availability$user_id, start = availability$start_date,
                     end = availability$end_date)
  is_free <- function(ids, s, e) {
    !vapply(ids, function(id) any(busy$user_id == id & date_overlap(busy$start, busy$end, s, e)),
            logical(1))
  }
  for (k in seq_len(n_trips)) {
    lead <- sample(leads, 1)
    start <- today + sample(-5:38, 1)
    wd <- as.integer(format(start, "%u"))
    if (wd > 5) start <- start + (8 - wd)
    end <- start + sample(c(0, 0, 0, 0, 1, 2), 1)
    if (!is_free(lead, start, end)) next
    near <- drive_times[drive_times$office_id == users$office_id[users$user_id == lead], ]
    site <- sample(near$site_id[order(near$minutes)][1:10], 1)
    type <- sample(by_type[[sites$waterbody_type[sites$site_id == site]]], 1)
    id <- new_id("T")
    need <- sample(1:4, 1, prob = c(.25, .4, .25, .1))
    req <- skills_for[[type]]
    if (length(req) > 1) req <- req[seq_len(sample(1:length(req), 1))]
    busy <- rbind(busy, data.frame(user_id = lead, start = start, end = end))

    # Fill some trips fully, some partly, some not at all, from nearby free people.
    target <- if (start < today) need else sample(c(0, need %/% 2, need), 1, prob = c(.35, .35, .3))
    cand <- users[users$user_id != lead, ]
    cand$minutes <- drive_times$minutes[match(paste(cand$office_id, site),
                                              paste(drive_times$office_id, drive_times$site_id))]
    cand <- cand[is_free(cand$user_id, start, end), ]
    cand <- cand[order(cand$minutes + stats::runif(nrow(cand), 0, 60)), ]
    helpers <- utils::head(cand$user_id, target)
    if (length(helpers)) {
      busy <- rbind(busy, data.frame(user_id = helpers, start = start, end = end))
      signups <- rbind(signups, data.frame(
        signup_id = vapply(helpers, function(h) new_id("G"), character(1)), trip_id = id,
        user_id = helpers, slot_no = seq_along(helpers), status = "confirmed",
        created_at = format(Sys.time() - sample(3600:400000, length(helpers)),
                            "%Y-%m-%d %H:%M:%S")))
    }
    trips <- rbind(trips, data.frame(
      trip_id = id, site_id = site, trip_date = start, end_date = end,
      start_time = sample(c("06:30", "07:00", "07:30", "08:00", "09:00", "18:30"), 1,
                          prob = c(.1, .3, .25, .2, .1, .05)),
      survey_type = type, helpers_needed = need, notes = sample(note_bank, 1),
      requester_id = lead,
      status = if (length(helpers) == need) "filled" else "open",
      kind = "request", invite_mode = "closest", invite_require_skills = 0L,
      created_at = format(Sys.time() - sample(86400:900000, 1), "%Y-%m-%d %H:%M:%S")))
    # Helper 1 needs the full skill set; later helpers need some, one, or none of it.
    for (slot in seq_len(need)) {
      sk <- if (slot == 1) req else switch(sample(3, 1), req, utils::head(req, 1), character())
      if (length(sk)) {
        slot_skills <- rbind(slot_skills, data.frame(trip_id = id, slot_no = slot, skill_id = sk))
      }
    }
  }
  rownames(signups) <- NULL

  chr <- function(df, cols) { df[cols] <- lapply(df[cols], as.character); df }
  w <- function(name, df) DBI::dbWriteTable(pool, name, df, append = TRUE)
  w("offices", offices); w("sites", sites); w("drive_times", drive_times)
  w("skills", skills); w("users", users); w("user_skills", user_skills)
  w("availability", chr(availability, c("start_date", "end_date")))
  w("trips", chr(trips, c("trip_date", "end_date")))
  w("trip_slot_skills", slot_skills); w("signups", signups)

  # A few "your request is filled" emails so the outbox is not empty.
  d <- db_read(pool)
  ts <- trip_summary(d, today)
  filled <- utils::head(ts[ts$status == "filled" & ts$trip_date >= today, ], 3)
  for (i in seq_len(nrow(filled))) {
    queue_notification(pool, filled$requester_id[i], "filled", email_filled(filled[i, ]),
                       filled$trip_id[i])
  }
  invisible(TRUE)
}
