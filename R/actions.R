# Actions -------------------------------------------------------------------
# What happens when someone clicks a button: check the rules, write to the
# database, queue any emails. Each returns list(ok = TRUE/FALSE, msg = "...").

trip_row <- function(pool, trip_id) {
  t <- trip_summary(db_read(pool))
  t[t$trip_id == trip_id, ]
}

deliver <- function(pool) try(send_pending(pool), silent = TRUE)

# Refusal for a day the person marked as "cannot help". No override exists.
blocked_msg <- function(reason) {
  list(ok = FALSE, msg = paste0(
    "You marked those days as unavailable (", reason,
    "). Remove that block on My schedule first if you can go after all."))
}

# Signing up over something already on the calendar is refused unless
# `allow_conflict` is TRUE. The app only passes TRUE after the person has
# confirmed twice (see the trip board).
do_signup <- function(pool, d, user_id, trip_id, allow_conflict = FALSE) {
  t <- trip_summary(d)
  t <- t[t$trip_id == trip_id, ]
  if (nrow(t) != 1) return(list(ok = FALSE, msg = "That trip no longer exists."))
  if (t$requester_id == user_id) return(list(ok = FALSE, msg = "You are leading this trip."))
  block <- unavailable_reason(d, user_id, t$trip_date, t$end_date)
  if (!is.na(block)) return(blocked_msg(block))
  busy <- busy_table(d)
  clash <- conflict_reason(busy[busy$user_id == user_id, ], user_id, t$trip_date, t$end_date)
  if (!is.na(clash) && !allow_conflict) {
    return(list(ok = FALSE, msg = paste0("You are not free then (", clash, ").")))
  }
  if (!is.na(clash)) db_log(pool, user_id, "double_booking", paste(trip_id, "over", clash))
  # Take the open slot whose skills this person fits best.
  slots <- slot_table(d)
  mine <- d$user_skills$skill_id[d$user_skills$user_id == user_id]
  fit <- slot_fit(open_slots(slots, trip_id), mine)
  res <- signup_trip(pool, trip_id, user_id, fit$order)
  if (res$result == "full") return(list(ok = FALSE, msg = "That trip just filled. Thanks anyway."))
  if (res$result == "filled") {
    # Last slot taken: email the person who asked for help.
    queue_notification(pool, t$requester_id, "filled", email_filled(trip_row(pool, trip_id)),
                       trip_id)
    deliver(pool)
  }
  slot <- slots[slots$trip_id == trip_id & slots$slot_no == res$slot_no, ]
  list(ok = TRUE, msg = sprintf("You are on the crew for %s, %s, as helper %d (%s).%s", t$site_name,
                                fmt_day(t$trip_date), res$slot_no, slot$skills,
                                if (!is.na(clash)) " You are now double booked." else ""))
}

do_withdraw <- function(pool, d, user_id, trip_id) {
  if (!any(d$signups$trip_id == trip_id & d$signups$user_id == user_id)) {
    return(list(ok = FALSE, msg = "You are not on that trip."))
  }
  reopened <- withdraw_trip(pool, trip_id, user_id)
  if (reopened) {
    t <- trip_row(pool, trip_id)
    who <- d$users$display_name[d$users$user_id == user_id]
    queue_notification(pool, t$requester_id, "reopened", email_reopened(t, who), trip_id)
    deliver(pool)
  }
  list(ok = TRUE, msg = "You have been taken off that trip.")
}

do_cancel <- function(pool, d, user_id, trip_id) {
  t <- trip_summary(d)
  t <- t[t$trip_id == trip_id, ]
  if (nrow(t) != 1 || t$requester_id != user_id) {
    return(list(ok = FALSE, msg = "Only the person who posted a request can cancel it."))
  }
  if (t$status == "cancelled") return(list(ok = FALSE, msg = "That trip is already cancelled."))
  cancel_trip(pool, trip_id, user_id)
  helpers <- d$signups$user_id[d$signups$trip_id == trip_id & d$signups$status == "confirmed"]
  for (h in helpers) queue_notification(pool, h, "cancelled", email_cancelled(t), trip_id)
  deliver(pool)
  list(ok = TRUE, msg = sprintf("Cancelled. %d helper%s will be told.", length(helpers),
                                if (length(helpers) == 1) "" else "s"))
}

# Post a request and email whoever the request says to email.
# `slot_skills`: list of skill-id vectors, one per helper.
# `invite_mode`: "closest" (5 nearest free people; with require_skills, only
# those who fully fit a slot), "all" (every active member) or "none".
# Posting over something already on the requester's calendar is refused (with
# conflict = TRUE in the result) unless `allow_conflict` is TRUE; the app only
# passes TRUE after two confirmations.
do_post <- function(pool, d, user_id, site_id, start, n_days, start_time, survey_type,
                    helpers_needed, notes, slot_skills = list(), invite_mode = "closest",
                    require_skills = FALSE, allow_conflict = FALSE, today = today_local()) {
  if (length(site_id) != 1 || !site_id %in% d$sites$site_id[d$sites$active == 1]) {
    return(list(ok = FALSE, msg = "Choose a survey site."))
  }
  if (length(start) != 1 || is.na(start) || start < today) {
    return(list(ok = FALSE, msg = "Choose a date from today onward."))
  }
  n_days <- clean_int(n_days, 1, 14, NA)
  if (is.na(n_days)) return(list(ok = FALSE, msg = "Enter how many days the trip lasts (1 to 14)."))
  helpers_needed <- clean_int(helpers_needed, 1, 8, NA)
  if (is.na(helpers_needed)) return(list(ok = FALSE, msg = "Ask for 1 to 8 helpers."))
  end <- start + n_days - 1
  block <- unavailable_reason(d, user_id, start, end)
  if (!is.na(block)) return(blocked_msg(block))
  busy <- busy_table(d)
  clash <- conflict_reason(busy[busy$user_id == user_id, ], user_id, start, end)
  if (!is.na(clash) && !allow_conflict) {
    return(list(ok = FALSE, conflict = TRUE,
                msg = paste0("You are already booked then (", clash, ").")))
  }
  slot_skills <- lapply(seq_len(helpers_needed), function(i) {
    if (i <= length(slot_skills) && !is.null(slot_skills[[i]])) slot_skills[[i]] else character()
  })
  trip_id <- create_trip(pool, site_id, start, end, start_time, survey_type, helpers_needed,
                         notes, user_id, slot_skills, invite_mode, require_skills)
  d2 <- db_read(pool)
  t <- trip_summary(d2)
  t <- t[t$trip_id == trip_id, ]
  to <- invite_recipients(d2, site_id, start, end, open_slots(slot_table(d2), trip_id), user_id,
                          invite_mode, require_skills, exclude_trip = trip_id)
  for (i in seq_len(nrow(to))) {
    queue_notification(pool, to$user_id[i], "invite",
                       email_invite(t, to$minutes[i], personal = invite_mode == "closest"), trip_id)
  }
  if (nrow(to)) deliver(pool)
  if (!is.na(clash)) db_log(pool, user_id, "double_booking", paste(trip_id, "over", clash))
  list(ok = TRUE, msg = paste0("Request posted. ", if (nrow(to) == 0) "Nobody was emailed."
                               else sprintf("%d %s emailed.", nrow(to),
                                            if (nrow(to) == 1) "person" else "people"),
                               if (!is.na(clash)) " You are now double booked." else ""))
}

# Add an event to the creator's calendar without asking for help: a trip they
# lead alone, or with a crew they have already arranged (`crew_ids`). Crew
# members are placed on the trip directly and each gets an email with the
# details and the drive time from their own home office.
do_event <- function(pool, d, user_id, site_id, start, n_days, start_time, survey_type, notes,
                     crew_ids = character(), allow_conflict = FALSE, today = today_local()) {
  if (length(site_id) != 1 || !site_id %in% d$sites$site_id[d$sites$active == 1]) {
    return(list(ok = FALSE, msg = "Choose a survey site."))
  }
  if (length(start) != 1 || is.na(start) || start < today) {
    return(list(ok = FALSE, msg = "Choose a date from today onward."))
  }
  n_days <- clean_int(n_days, 1, 14, NA)
  if (is.na(n_days)) return(list(ok = FALSE, msg = "Enter how many days the trip lasts (1 to 14)."))
  crew_ids <- setdiff(unique(crew_ids), user_id)
  if (!all(crew_ids %in% d$users$user_id[d$users$active == 1])) {
    return(list(ok = FALSE, msg = "One of the crew members is not an active member."))
  }
  end <- start + n_days - 1
  block <- unavailable_reason(d, user_id, start, end)
  if (!is.na(block)) return(blocked_msg(block))
  crew_block <- unavailable_reason(d, crew_ids, start, end)
  if (any(!is.na(crew_block))) {
    who <- d$users$display_name[match(crew_ids[!is.na(crew_block)], d$users$user_id)]
    return(list(ok = FALSE, msg = paste0(
      "Not added. ", paste(sprintf("%s is unavailable then (%s)", who,
                                   crew_block[!is.na(crew_block)]), collapse = "; "),
      ". Take them off the crew or pick other dates.")))
  }
  busy <- busy_table(d)
  clash <- conflict_reason(busy[busy$user_id == user_id, ], user_id, start, end)
  if (!is.na(clash) && !allow_conflict) {
    return(list(ok = FALSE, conflict = TRUE,
                msg = paste0("You are already booked then (", clash, ").")))
  }
  # What each crew member already had on, before this event is added.
  crew_clash <- conflict_reason(busy, crew_ids, start, end)
  trip_id <- create_event(pool, site_id, start, end, start_time, survey_type, notes, user_id,
                          crew_ids)
  if (!is.na(clash)) db_log(pool, user_id, "double_booking", paste(trip_id, "over", clash))
  t <- trip_row(pool, trip_id)
  for (i in seq_along(crew_ids)) {
    u <- d$users[d$users$user_id == crew_ids[i], ]
    dt <- d$drive_times[d$drive_times$office_id == u$office_id & d$drive_times$site_id == site_id, ]
    office <- d$offices$office_name[d$offices$office_id == u$office_id]
    queue_notification(pool, u$user_id, "assigned",
                       email_assigned(t, dt$minutes, dt$miles, office, crew_clash[i]), trip_id)
    if (!is.na(crew_clash[i])) {
      db_log(pool, user_id, "double_booking",
             paste(trip_id, "assigned", u$user_id, "over", crew_clash[i]))
    }
  }
  if (length(crew_ids)) deliver(pool)
  n_busy <- sum(!is.na(crew_clash))
  list(ok = TRUE, msg = paste0(
    "Event added to your calendar.",
    if (length(crew_ids)) sprintf(" %d crew member%s emailed.", length(crew_ids),
                                  if (length(crew_ids) == 1) "" else "s") else "",
    if (n_busy) sprintf(" %d of them %s now double booked.", n_busy,
                        if (n_busy == 1) "is" else "are") else "",
    if (!is.na(clash)) " You are now double booked." else ""))
}

# Mark days as "cannot help". Because these are hard blocks, they cannot be
# laid over trips the person is already leading or helping on.
do_unavailable <- function(pool, d, user_id, start, end, reason) {
  if (end < start) return(list(ok = FALSE, msg = "The end date is before the start date."))
  booked <- conflicts_for(d, user_id, start, end)
  booked <- booked[booked$kind != "unavailable", ]
  if (nrow(booked)) {
    return(list(ok = FALSE, msg = paste0(
      "You are booked in that window (", paste(unique(booked$what), collapse = "; "),
      "). Withdraw from or cancel those first, then mark the days unavailable.")))
  }
  add_unavailable(pool, user_id, start, end, reason)
  list(ok = TRUE, msg = "Marked unavailable. Nothing can be booked over those days.")
}
