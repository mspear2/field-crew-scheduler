# Notifications -------------------------------------------------------------
# Emails are written to the `notifications` table first (an outbox), then
# delivered. That way nothing is lost if mail is down, the Admin tab can show
# exactly what was sent, and the scheduled digest can sweep up anything the
# app could not send at the time.
#
# Delivery uses SMTP through blastula when these are set (otherwise emails
# simply wait in the outbox):
#   SCHED_SMTP_HOST, SCHED_SMTP_PORT (default 587), SCHED_SMTP_USER,
#   SCHED_SMTP_PASSWORD, SCHED_SMTP_FROM
#   SCHED_APP_URL  link back to the app, used in every email

app_url <- function() Sys.getenv("SCHED_APP_URL", "")

smtp_configured <- function() {
  all(nzchar(Sys.getenv(c("SCHED_SMTP_HOST", "SCHED_SMTP_USER", "SCHED_SMTP_PASSWORD",
                          "SCHED_SMTP_FROM"))))
}

email_shell <- function(heading, body_html) {
  link <- if (nzchar(app_url())) {
    sprintf('<p style="margin:18px 0 0"><a href="%s" style="color:#1f5f5b">Open the crew scheduler</a></p>',
            app_url())
  } else ""
  sprintf(paste0(
    '<div style="font-family:Segoe UI,Arial,sans-serif;font-size:15px;color:#1d2b2a;max-width:560px">',
    '<div style="border-left:4px solid #1f5f5b;padding:2px 0 2px 12px;margin-bottom:14px">',
    '<div style="font-size:12px;letter-spacing:.06em;text-transform:uppercase;color:#5c6f6d">Field crew scheduler</div>',
    '<div style="font-size:19px;font-weight:600">%s</div></div>%s%s</div>'),
    heading, body_html, link)
}

trip_line <- function(t) {
  sprintf("<strong>%s</strong><br>%s, starting %s<br>%s", htmltools::htmlEscape(t$site_name),
          fmt_span(t$trip_date, t$end_date), t$start_time, htmltools::htmlEscape(t$survey_type))
}

# `t` is one row of trip_summary().
email_filled <- function(t) {
  list(
    subject = sprintf("Crew filled: %s, %s", t$site_name, fmt_day(t$trip_date)),
    body_html = email_shell("Your request is filled", sprintf(
      "<p>%s</p><p>%s Your crew: <strong>%s</strong>.</p>", trip_line(t),
      if (t$helpers_needed == 1) "The one helper slot is taken."
      else sprintf("All %d helper slots are taken.", t$helpers_needed),
      htmltools::htmlEscape(t$roster)))
  )
}

email_reopened <- function(t, who) {
  list(
    subject = sprintf("Slot reopened: %s, %s", t$site_name, fmt_day(t$trip_date)),
    body_html = email_shell("A helper withdrew", sprintf(
      "<p>%s</p><p>%s withdrew, so the request is open again with %d slot%s to fill.</p>",
      trip_line(t), htmltools::htmlEscape(who), t$needs, if (t$needs == 1) "" else "s"))
  )
}

email_cancelled <- function(t) {
  list(
    subject = sprintf("Trip cancelled: %s, %s", t$site_name, fmt_day(t$trip_date)),
    body_html = email_shell("Trip cancelled", sprintf(
      "<p>%s</p><p>%s cancelled this trip. Those days are free on your schedule again.</p>",
      trip_line(t), htmltools::htmlEscape(t$requester)))
  )
}

# `personal` = TRUE for the "closest people who are free" email; FALSE for the
# email that goes to every member.
email_invite <- function(t, minutes, personal = TRUE) {
  slots <- paste0("<li>", gsub("; ", "</li><li>", htmltools::htmlEscape(t$open_slots)), "</li>")
  list(
    subject = sprintf("%s: %s, %s", if (personal) "Help wanted near you" else "Help wanted",
                      t$site_name, fmt_day(t$trip_date)),
    body_html = email_shell(if (personal) "You are close and free" else "A crew needs help",
      sprintf("<p>%s</p><p>%s needs %d helper%s:</p><ul style=\"margin-top:0\">%s</ul><p>%s</p>",
              trip_line(t), htmltools::htmlEscape(t$requester), t$needs,
              if (t$needs == 1) "" else "s", slots,
              if (personal) sprintf("It is about %s from your home office and your calendar is clear.",
                                    fmt_drive(minutes))
              else sprintf("It is about %s from your home office. Sign up in the scheduler if you can make it.",
                           fmt_drive(minutes))))
  )
}

# Sent to each person someone else put on the crew of a calendar event.
# `clash` is what they already have on those days (NA if nothing).
email_assigned <- function(t, minutes, miles, office_name, clash = NA) {
  list(
    subject = sprintf("You have been added to a trip: %s, %s", t$site_name, fmt_day(t$trip_date)),
    body_html = email_shell("You are on the crew", paste0(
      sprintf("<p>%s created an event and assigned you as a crew member.</p><p>%s</p>",
              htmltools::htmlEscape(t$requester), trip_line(t)),
      sprintf("<p>Led by %s. Crew: <strong>%s</strong>.</p>", htmltools::htmlEscape(t$requester),
              htmltools::htmlEscape(t$roster)),
      sprintf("<p>Drive from your home office (%s): about <strong>%s</strong>, %d miles.</p>",
              htmltools::htmlEscape(office_name), fmt_drive(minutes), round(miles)),
      if (!is.na(t$notes)) sprintf("<p>Notes: %s</p>", htmltools::htmlEscape(t$notes)) else "",
      if (!is.na(clash)) sprintf(
        "<p style=\"color:#b3261e\"><strong>This double books you.</strong> You already have: %s. Talk to %s, or withdraw in the scheduler if you cannot go.</p>",
        htmltools::htmlEscape(clash), htmltools::htmlEscape(t$requester))
      else "<p>If you cannot go, withdraw in the scheduler so the lead knows.</p>"))
  )
}

queue_notification <- function(pool, recipient_id, kind, email, trip_id = NA) {
  DBI::dbExecute(pool,
    "INSERT INTO notifications (notif_id, recipient_id, kind, subject, body_html, trip_id,
       created_at, sent_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(new_id("N"), recipient_id, kind, email$subject, email$body_html, trip_id,
                  now_ts(), NA))
}

send_email <- function(to, subject, body_html) {
  msg <- blastula::compose_email(body = htmltools::HTML(body_html))
  blastula::smtp_send(msg, to = to, from = Sys.getenv("SCHED_SMTP_FROM"), subject = subject,
    credentials = blastula::creds_envvar(
      user = Sys.getenv("SCHED_SMTP_USER"), pass_envvar = "SCHED_SMTP_PASSWORD",
      host = Sys.getenv("SCHED_SMTP_HOST"),
      port = as.integer(Sys.getenv("SCHED_SMTP_PORT", "587")), use_ssl = TRUE))
}

# Deliver everything still waiting in the outbox. Returns the number sent.
# Does nothing (returns 0) when SMTP is not configured.
send_pending <- function(pool) {
  if (!smtp_configured()) return(0L)
  pending <- DBI::dbGetQuery(pool,
    "SELECT n.notif_id, n.subject, n.body_html, u.email
     FROM notifications n JOIN users u ON u.user_id = n.recipient_id
     WHERE n.sent_at IS NULL")
  sent <- 0L
  for (i in seq_len(nrow(pending))) {
    if (is.na(pending$email[i]) || !nzchar(pending$email[i])) next
    ok <- tryCatch({
      send_email(pending$email[i], pending$subject[i], pending$body_html[i])
      TRUE
    }, error = function(e) {
      message("Email not sent (", pending$notif_id[i], "): ", conditionMessage(e))
      FALSE
    })
    if (ok) {
      DBI::dbExecute(pool, "UPDATE notifications SET sent_at = ? WHERE notif_id = ?",
                     params = list(now_ts(), pending$notif_id[i]))
      sent <- sent + 1L
    }
  }
  sent
}

# A personal digest: open trips this person is free for and close to.
# Returns NULL when there is nothing worth sending.
personal_digest <- function(d, user_id, max_minutes = 120, n = 5, today = today_local()) {
  t <- rank_trips_for_user(d, user_id, today)
  t <- t[t$needs > 0 & t$available & t$my_role == "none" & t$minutes <= max_minutes &
           t$trip_date >= today, ]
  if (nrow(t) == 0) return(NULL)
  t <- utils::head(t[order(t$trip_date), ], n)
  rows <- paste(sprintf(
    '<tr><td style="padding:8px 12px 8px 0;border-bottom:1px solid #e3e9e8"><strong>%s</strong><br><span style="color:#5c6f6d">%s, led by %s</span></td><td style="padding:8px 12px;border-bottom:1px solid #e3e9e8">%s<br><span style="color:#5c6f6d">%s start</span></td><td style="padding:8px 0;border-bottom:1px solid #e3e9e8">%s drive<br><span style="color:#5c6f6d">needs %d more</span></td></tr>',
    htmltools::htmlEscape(t$site_name), htmltools::htmlEscape(t$survey_type),
    htmltools::htmlEscape(t$requester), fmt_span(t$trip_date, t$end_date), t$start_time,
    fmt_drive(t$minutes), t$needs), collapse = "")
  list(
    subject = sprintf("%d survey trip%s near you could use a hand", nrow(t),
                      if (nrow(t) == 1) "" else "s"),
    body_html = email_shell("Trips near you on days you are free", sprintf(
      '<p>These crews are short-handed, within a %g-hour drive of your home office, on days your calendar is clear.</p><table style="border-collapse:collapse;font-size:14px;width:100%%">%s</table>',
      max_minutes / 60, rows)))
}
