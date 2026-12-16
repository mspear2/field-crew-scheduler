# Matching logic ------------------------------------------------------------
# Plain R functions with no Shiny in them, so they can be tested and reused
# by the digest. `d` is the list of data frames returned by db_read().

haversine_miles <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 +
    cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  3958.8 * 2 * asin(pmin(1, sqrt(a)))
}

# Stand-in for real routing: road miles are about 1.3 x straight-line miles
# on the Illinois grid, driven at about 50 mph, plus 5 minutes to get rolling.
# data-raw/compute_drive_times.R replaces these with routed values.
estimate_drive <- function(straight_miles) {
  miles <- straight_miles * 1.3
  data.frame(miles = round(miles, 1), minutes = round(miles / 50 * 60 + 5))
}

fmt_drive <- function(minutes) {
  ifelse(is.na(minutes), "",
    ifelse(minutes < 60, paste0(round(minutes), " min"),
      paste0(minutes %/% 60, " h ", sprintf("%02d", round(minutes %% 60)), " min")))
}

fmt_day <- function(x) paste(format(x, "%a %b"), as.integer(format(x, "%d")))

fmt_span <- function(start, end) {
  ifelse(start == end, fmt_day(start), paste(fmt_day(start), "to", fmt_day(end)))
}

date_overlap <- function(s1, e1, s2, e2) s1 <= e2 & s2 <= e1

# Everything that makes a person busy: days they marked unavailable, trips
# they signed up for, and trips they are leading.
busy_table <- function(d) {
  live <- d$trips[d$trips$status != "cancelled", ]
  helping <- merge(d$signups[d$signups$status == "confirmed", c("trip_id", "user_id")],
                   live[, c("trip_id", "trip_date", "end_date", "site_id")], by = "trip_id")
  site_name <- d$sites$site_name[match(c(helping$site_id, live$site_id), d$sites$site_id)]
  rbind(
    data.frame(user_id = d$availability$user_id, start = d$availability$start_date,
               end = d$availability$end_date, trip_id = rep(NA_character_, nrow(d$availability)),
               kind = rep("unavailable", nrow(d$availability)),
               label = ifelse(is.na(d$availability$reason), "Unavailable",
                              d$availability$reason)),
    data.frame(user_id = helping$user_id, start = helping$trip_date, end = helping$end_date,
               trip_id = helping$trip_id, kind = rep("helping", nrow(helping)),
               label = site_name[seq_len(nrow(helping))]),
    data.frame(user_id = live$requester_id, start = live$trip_date, end = live$end_date,
               trip_id = live$trip_id, kind = rep("leading", nrow(live)),
               label = site_name[nrow(helping) + seq_len(nrow(live))])
  )
}

# For each user, the reason they are busy between start and end (NA = free).
conflict_reason <- function(busy, user_ids, start, end, exclude_trip = NULL) {
  hit <- busy[date_overlap(busy$start, busy$end, start, end), ]
  if (!is.null(exclude_trip)) hit <- hit[is.na(hit$trip_id) | hit$trip_id != exclude_trip, ]
  reason <- ifelse(hit$kind == "unavailable", hit$label,
                   paste(ifelse(hit$kind == "leading", "Leading trip:", "On trip:"), hit$label))
  unname(as.character(reason)[match(user_ids, hit$user_id)])
}

# Days a person marked as "cannot help" are hard blocks: nothing can be booked
# over them, by the person or by anyone else. Returns the reason for each user
# who has such a block between `start` and `end` (NA if none).
unavailable_reason <- function(d, user_ids, start, end) {
  a <- d$availability
  a <- a[date_overlap(a$start_date, a$end_date, start, end), ]
  reason <- ifelse(is.na(a$reason), "Unavailable", a$reason)
  unname(as.character(reason)[match(user_ids, a$user_id)])
}

# Everything one person already has on between `start` and `end`, one row per
# item, with the start time for trips. Used to warn before a double booking.
conflicts_for <- function(d, user_id, start, end, exclude_trip = NULL) {
  b <- busy_table(d)
  b <- b[b$user_id == user_id & date_overlap(b$start, b$end, start, end), ]
  if (!is.null(exclude_trip)) b <- b[is.na(b$trip_id) | b$trip_id != exclude_trip, ]
  b$start_time <- d$trips$start_time[match(b$trip_id, d$trips$trip_id)]
  b$what <- ifelse(b$kind == "unavailable", paste("Marked unavailable:", b$label),
                   paste(ifelse(b$kind == "leading", "Leading trip:", "Helping on trip:"), b$label))
  b[order(b$start), ]
}

# 0 to 100. Proximity counts 60%, skills 40%; a busy person scores 0.
# Proximity falls linearly from 1 at the doorstep to 0 at a 3-hour drive.
match_score <- function(minutes, skill_frac, available) {
  proximity <- pmax(0, 1 - minutes / 180)
  ifelse(available, round(100 * (0.6 * proximity + 0.4 * skill_frac)), 0)
}

# Helper slots ----------------------------------------------------------------
# A trip asking for 3 helpers has slots 1, 2 and 3. Each slot can ask for its
# own skills, and each is either open or filled by one person.

# One row per helper slot of every trip.
slot_table <- function(d) {
  t <- d$trips
  s <- data.frame(trip_id = rep(t$trip_id, t$helpers_needed),
                  slot_no = sequence(t$helpers_needed))
  key <- paste(s$trip_id, s$slot_no)
  by_slot <- split(d$trip_slot_skills$skill_id,
                   paste(d$trip_slot_skills$trip_id, d$trip_slot_skills$slot_no))
  s$skill_ids <- lapply(key, function(k) if (is.null(by_slot[[k]])) character() else by_slot[[k]])
  s$skills <- vapply(s$skill_ids, function(x) {
    if (length(x)) paste(d$skills$skill_name[match(x, d$skills$skill_id)], collapse = ", ")
    else "Any skills"
  }, character(1))
  conf <- d$signups[d$signups$status == "confirmed", ]
  s$user_id <- conf$user_id[match(key, paste(conf$trip_id, conf$slot_no))]
  s$filled_by <- d$users$display_name[match(s$user_id, d$users$user_id)]
  s
}

# The open slots of one trip as a list of skill-id vectors, named by slot number.
open_slots <- function(slots, trip_id) {
  x <- slots[slots$trip_id == trip_id & is.na(slots$user_id), ]
  stats::setNames(x$skill_ids, x$slot_no)
}

# How well one person's skills fit a set of slots: their best slot, the share
# of that slot's skills they have, what they lack for it, and every slot in
# order of fit. With no slots given, anyone fits.
slot_fit <- function(slots, have) {
  if (!length(slots)) {
    return(list(frac = 1, slot = NA_integer_, missing = character(), order = integer()))
  }
  nos <- if (is.null(names(slots))) seq_along(slots) else as.integer(names(slots))
  frac <- vapply(slots, function(s) if (length(s)) mean(s %in% have) else 1, numeric(1))
  # Best fit first; among equal fits, the slot asking for more skills, so that
  # "any skills" slots are left for people who fit nothing else.
  ord <- order(-frac, -lengths(slots))
  i <- ord[1]
  list(frac = frac[[i]], slot = nos[i], missing = setdiff(slots[[i]], have), order = nos[ord])
}

# Who could help on a trip at `site_id` from `start` to `end`? `slots` is a
# list of skill-id vectors, one per helper slot still to fill.
rank_candidates <- function(d, site_id, start, end, slots = list(),
                            exclude_users = character(), exclude_trip = NULL) {
  u <- d$users[d$users$active == 1 & !d$users$user_id %in% exclude_users, ]
  dt <- d$drive_times[d$drive_times$site_id == site_id, ]
  i <- match(u$office_id, dt$office_id)
  u$miles <- dt$miles[i]
  u$minutes <- dt$minutes[i]
  u$office_name <- d$offices$office_name[match(u$office_id, d$offices$office_id)]
  has <- split(d$user_skills$skill_id, d$user_skills$user_id)
  fits <- lapply(u$user_id, function(id) slot_fit(slots, has[[id]]))
  u$skill_frac <- vapply(fits, function(f) f$frac, numeric(1))
  u$best_slot <- vapply(fits, function(f) f$slot, integer(1))
  u$skills_missing <- vapply(fits, function(f) {
    paste(d$skills$skill_name[match(f$missing, d$skills$skill_id)], collapse = ", ")
  }, character(1))
  u$conflict <- conflict_reason(busy_table(d), u$user_id, start, end, exclude_trip)
  u$available <- is.na(u$conflict)
  u$score <- match_score(u$minutes, u$skill_frac, u$available)
  u[order(-u$available, -u$score, u$minutes), ]
}

# Who gets an email when a request is posted.
#   mode "closest": the `n` nearest people who are free; with require_skills,
#                   only those who have every skill for at least one slot. A
#                   slot with no skills listed accepts anyone, so if the
#                   request has one, everybody passes this test.
#   mode "all":     every active member except the requester
#   mode "none":    nobody
invite_recipients <- function(d, site_id, start, end, slots, requester_id,
                              mode = "closest", require_skills = FALSE, n = 5,
                              exclude_trip = NULL) {
  cand <- rank_candidates(d, site_id, start, end, slots, exclude_users = requester_id,
                          exclude_trip = exclude_trip)
  if (mode == "all") return(cand)
  if (mode != "closest") return(cand[0, ])
  cand <- cand[cand$available, ]
  if (require_skills) cand <- cand[cand$skill_frac == 1, ]
  utils::head(cand[order(cand$minutes), ], n)
}

# One row per trip with everything the screens need.
trip_summary <- function(d, today = today_local()) {
  t <- d$trips
  s <- d$sites[match(t$site_id, d$sites$site_id), ]
  t$site_name <- s$site_name
  t$waterbody_type <- s$waterbody_type
  t$county <- s$county
  t$lat <- s$lat
  t$lon <- s$lon
  t$requester <- d$users$display_name[match(t$requester_id, d$users$user_id)]
  conf <- d$signups[d$signups$status == "confirmed", ]
  t$n_confirmed <- as.integer(table(factor(conf$trip_id, levels = t$trip_id)))
  t$needs <- pmax(0, t$helpers_needed - t$n_confirmed)
  t$days_out <- as.integer(t$trip_date - today)
  names_by_trip <- split(d$users$display_name[match(conf$user_id, d$users$user_id)], conf$trip_id)
  t$roster <- vapply(t$trip_id, function(id) paste(names_by_trip[[id]], collapse = ", "),
                     character(1))
  # Open slots in words, e.g. "Helper 2: Boat operator; Helper 3: Any skills".
  slots <- slot_table(d)
  open <- slots[is.na(slots$user_id), ]
  open_by_trip <- split(sprintf("Helper %d: %s", open$slot_no, open$skills), open$trip_id)
  t$open_slots <- vapply(t$trip_id, function(id) paste(open_by_trip[[id]], collapse = "; "),
                         character(1))
  t$urgency <- ifelse(t$status == "cancelled", "cancelled",
    ifelse(t$needs == 0, "filled",
      ifelse(t$days_out <= 3, "urgent", ifelse(t$days_out <= 10, "soon", "open"))))
  t
}

# Upcoming trips from one person's point of view: drive time from their home
# office, whether they are free, and how well their skills fit an open slot.
rank_trips_for_user <- function(d, user_id, today = today_local()) {
  t <- trip_summary(d, today)
  t <- t[t$status %in% c("open", "filled") & t$end_date >= today, ]
  me <- d$users[d$users$user_id == user_id, ]
  dt <- d$drive_times[d$drive_times$office_id == me$office_id, ]
  i <- match(t$site_id, dt$site_id)
  t$miles <- dt$miles[i]
  t$minutes <- dt$minutes[i]
  mine <- d$user_skills$skill_id[d$user_skills$user_id == user_id]
  slots <- slot_table(d)
  fits <- lapply(t$trip_id, function(id) slot_fit(open_slots(slots, id), mine))
  t$skill_frac <- vapply(fits, function(f) f$frac, numeric(1))
  t$best_slot <- vapply(fits, function(f) f$slot, integer(1))
  busy <- busy_table(d)
  busy <- busy[busy$user_id == user_id, ]
  t$my_role <- ifelse(t$requester_id == user_id, "leading",
    ifelse(t$trip_id %in% d$signups$trip_id[d$signups$user_id == user_id &
                                              d$signups$status == "confirmed"],
           "helping", "none"))
  t$conflict <- vapply(seq_len(nrow(t)), function(k) {
    conflict_reason(busy, user_id, t$trip_date[k], t$end_date[k], exclude_trip = t$trip_id[k])
  }, character(1))
  t$available <- is.na(t$conflict)
  # Blocked = the clash is a day marked unavailable, which cannot be overridden.
  t$blocked <- vapply(seq_len(nrow(t)), function(k) {
    !is.na(unavailable_reason(d, user_id, t$trip_date[k], t$end_date[k]))
  }, logical(1))
  t$score <- match_score(t$minutes, t$skill_frac, t$available)
  t[order(-(t$needs > 0), -t$score, t$trip_date), ]
}

# Two short lists of free people for one trip (`t` is a row of trip_summary()):
#   best   has every skill asked for by at least one open slot, nearest first
#   close  within `close_minutes` but missing a skill for every open slot,
#          nearest first. Worth a look when the skill list is flexible or
#          people's skill records are out of date.
suggest_helpers <- function(d, t, n = 3, close_minutes = 90) {
  on_crew <- d$signups$user_id[d$signups$trip_id == t$trip_id & d$signups$status == "confirmed"]
  cand <- rank_candidates(d, t$site_id, t$trip_date, t$end_date,
                          open_slots(slot_table(d), t$trip_id),
                          exclude_users = c(t$requester_id, on_crew))
  cand <- cand[cand$available, ]
  cand <- cand[order(cand$minutes), ]
  full <- cand$skill_frac == 1
  list(best = utils::head(cand[full, ], n),
       close = utils::head(cand[!full & cand$minutes <= close_minutes, ], n))
}
