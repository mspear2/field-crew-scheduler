# Admin: email outbox, survey sites, people -----------------------------------

adminUI <- function(id) {
  ns <- NS(id)
  uiOutput(ns("body"))
}

adminServer <- function(id, d, me, pool, bump) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # A reactiveVal only notifies when its value changes, so the admin screen
    # is not rebuilt (losing the open tab and any half-typed edit) every time
    # the data refreshes.
    is_admin <- reactiveVal(FALSE)
    observe(is_admin(isTRUE(me()$role == "admin")))

    output$body <- renderUI({
      if (!is_admin()) {
        return(card(card_body(empty_note(
          "This area is for administrators. Ask an admin if you need a site added or a role changed."))))
      }
      navset_card_tab(
        nav_panel("Email outbox",
          p(class = "cell-sub", if (smtp_configured()) {
            "SMTP is configured, so emails are sent as they are created."
          } else {
            paste("SMTP is not configured, so emails wait here. Set the SCHED_SMTP_* variables",
                  "(see the README) and they will go out as they are created.")
          }),
          layout_columns(
            col_widths = c(7, 5),
            div(reactable::reactableOutput(ns("outbox")),
                actionButton(ns("send"), "Send waiting emails now",
                             class = "btn-outline-primary btn-sm mt-2")),
            div(div(class = "cell-sub mb-2", "Select an email to preview it."),
                uiOutput(ns("preview"))))),
        nav_panel("Survey sites",
          layout_columns(
            col_widths = c(8, 4),
            reactable::reactableOutput(ns("sites")),
            div(h6("Add a site"),
                textInput(ns("s_name"), "Name"),
                selectInput(ns("s_type"), "Waterbody", c("River", "Stream", "Lake")),
                textInput(ns("s_county"), "County"),
                layout_columns(numericInput(ns("s_lat"), "Latitude", NA, step = 0.001),
                               numericInput(ns("s_lon"), "Longitude", NA, step = 0.001)),
                actionButton(ns("s_add"), "Add site", class = "btn-primary"),
                p(class = "cell-sub mt-2",
                  "Drive times from every office are estimated when a site is added.")))),
        nav_panel("People",
          layout_columns(
            col_widths = c(7, 5),
            reactable::reactableOutput(ns("people")),
            div(h6("Edit a member"),
                selectInput(ns("p_user"), "Member", choices = local({
                  u <- isolate(d())$users
                  u <- u[order(u$display_name), ]
                  stats::setNames(u$user_id, u$display_name)
                })),
                textInput(ns("p_name"), "Name"),
                textInput(ns("p_email"), "Email"),
                selectInput(ns("p_office"), "Home office", choices = NULL),
                layout_columns(
                  selectInput(ns("p_role"), "Role", c("member", "admin")),
                  div(style = "padding-top: 2rem", checkboxInput(ns("p_active"), "Active", TRUE))),
                checkboxGroupInput(ns("p_skills"), "Skills", choices = NULL),
                actionButton(ns("p_save"), "Save member", class = "btn-primary"),
                p(class = "cell-sub mt-2",
                  "The username is the person's Posit Connect login and cannot be changed here. ",
                  "Inactive members keep their history but are not offered or emailed trips."))))
      )
    })

    outbox <- reactive({
      n <- d()$notifications
      n$to <- d()$users$display_name[match(n$recipient_id, d()$users$user_id)]
      n[order(n$created_at, decreasing = TRUE), ]
    })

    output$outbox <- reactable::renderReactable({
      n <- outbox()
      reactable::reactable(
        data.frame(Created = n$created_at, To = n$to, Kind = n$kind, Subject = n$subject,
                   Status = ifelse(is.na(n$sent_at), "Waiting", paste("Sent", n$sent_at))),
        theme = tbl_theme(), selection = "single", onClick = "select", defaultPageSize = 8,
        columns = list(Created = reactable::colDef(minWidth = 150),
                       Subject = reactable::colDef(minWidth = 260)))
    })

    output$preview <- renderUI({
      i <- reactable::getReactableState("outbox", "selected")
      if (is.null(i)) return(NULL)
      div(class = "email-preview",
          div(class = "cell-sub", "Subject"), div(class = "cell-main mb-3", outbox()$subject[i]),
          HTML(outbox()$body_html[i]))
    })

    observeEvent(input$send, {
      req(is_admin())  # the screen is hidden from others; this stops crafted requests too
      if (!smtp_configured()) {
        return(toast(list(ok = FALSE, msg = "SMTP is not configured, so nothing was sent.")))
      }
      n <- send_pending(pool)
      toast(list(ok = TRUE, msg = sprintf("%d email(s) sent.", n)))
      bump()
    })

    output$sites <- reactable::renderReactable({
      dd <- d()
      dt <- dd$drive_times[order(dd$drive_times$minutes), ]
      nearest <- dt[!duplicated(dt$site_id), ]
      i <- match(dd$sites$site_id, nearest$site_id)
      reactable::reactable(
        data.frame(Site = dd$sites$site_name, Waterbody = dd$sites$waterbody_type,
                   County = dd$sites$county,
                   `Nearest office` = dd$offices$office_name[match(nearest$office_id[i], dd$offices$office_id)],
                   Drive = fmt_drive(nearest$minutes[i]), Method = nearest$method[i],
                   check.names = FALSE),
        theme = tbl_theme(), searchable = TRUE, defaultPageSize = 10,
        columns = list(Site = reactable::colDef(minWidth = 240)))
    })

    observeEvent(input$s_add, {
      req(is_admin())  # the screen is hidden from others; this stops crafted requests too
      ok <- nzchar(input$s_name) && isTruthy(input$s_lat) && isTruthy(input$s_lon) &&
        input$s_lat > 36.9 && input$s_lat < 42.6 && input$s_lon > -91.6 && input$s_lon < -87.4
      if (!ok) {
        return(toast(list(ok = FALSE, msg = "Give a name and coordinates that fall inside Illinois.")))
      }
      add_site(pool, input$s_name, input$s_type, input$s_county, input$s_lat, input$s_lon, d()$offices)
      updateTextInput(session, "s_name", value = "")
      toast(list(ok = TRUE, msg = "Site added with estimated drive times."))
      bump()
    })

    output$people <- reactable::renderReactable({
      dd <- d()
      u <- dd$users[order(dd$users$display_name), ]
      sk <- split(dd$skills$skill_name[match(dd$user_skills$skill_id, dd$skills$skill_id)],
                  dd$user_skills$user_id)
      reactable::reactable(
        data.frame(Name = u$display_name, Username = u$user_id,
                   `Home office` = dd$offices$office_name[match(u$office_id, dd$offices$office_id)],
                   Role = u$role, Active = ifelse(u$active == 1, "Yes", "No"),
                   Skills = unname(vapply(u$user_id, function(id) paste(sk[[id]], collapse = ", "),
                                          character(1))),
                   check.names = FALSE, row.names = NULL),
        theme = tbl_theme(), searchable = TRUE, defaultPageSize = 8,
        columns = list(Skills = reactable::colDef(minWidth = 220),
                       Role = reactable::colDef(maxWidth = 90),
                       Active = reactable::colDef(maxWidth = 80)))
    })

    # Keep the member list current without disturbing a half-finished edit.
    observe({
      req(is_admin())
      u <- d()$users[order(d()$users$display_name), ]
      updateSelectInput(session, "p_user", choices = stats::setNames(u$user_id, u$display_name),
                        selected = isolate(input$p_user))
    })

    # Load the chosen member into the form.
    observeEvent(input$p_user, {
      dd <- d()
      u <- dd$users[dd$users$user_id == input$p_user, ]
      req(nrow(u) == 1)
      o <- dd$offices[order(dd$offices$office_name), ]
      updateTextInput(session, "p_name", value = u$display_name)
      updateTextInput(session, "p_email", value = if (is.na(u$email)) "" else u$email)
      updateSelectInput(session, "p_office", choices = stats::setNames(o$office_id, o$office_name),
                        selected = u$office_id)
      updateSelectInput(session, "p_role", selected = u$role)
      updateCheckboxInput(session, "p_active", value = u$active == 1)
      updateCheckboxGroupInput(
        session, "p_skills", choices = stats::setNames(dd$skills$skill_id, dd$skills$skill_name),
        selected = dd$user_skills$skill_id[dd$user_skills$user_id == u$user_id])
    })

    observeEvent(input$p_save, {
      req(is_admin())  # the screen is hidden from others; this stops crafted requests too
      req(input$p_user)
      if (!nzchar(trimws(input$p_name))) {
        return(toast(list(ok = FALSE, msg = "A member needs a name.")))
      }
      if (input$p_user == me()$user_id && (input$p_role != "admin" || !isTRUE(input$p_active))) {
        return(toast(list(ok = FALSE, msg = paste(
          "You cannot remove your own admin role or deactivate yourself.",
          "Ask another admin to do it."))))
      }
      save_user(pool, input$p_user, trimws(input$p_name), trimws(input$p_email), input$p_office,
                role = input$p_role, active = isTRUE(input$p_active),
                skill_ids = if (is.null(input$p_skills)) character() else input$p_skills)
      toast(list(ok = TRUE, msg = paste("Saved", trimws(input$p_name))))
      bump()
    })
  })
}
