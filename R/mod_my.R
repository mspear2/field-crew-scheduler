# My schedule: calendar, days off, home office and skills ---------------------

myUI <- function(id) {
  ns <- NS(id)
  layout_columns(
    col_widths = c(8, 4), fill = FALSE,
    div(
      card(
        card_header(class = "d-flex justify-content-between align-items-center",
          textOutput(ns("month_label"), inline = TRUE),
          div(actionButton(ns("ev_open"), "Add event", class = "btn-sm btn-primary me-3"),
              actionButton(ns("prev"), "Earlier", class = "btn-sm btn-outline-secondary"),
              actionButton(ns("today"), "This month", class = "btn-sm btn-outline-secondary"),
              actionButton(ns("nxt"), "Later", class = "btn-sm btn-outline-secondary"))),
        div(class = "legend-row",
            span(span(class = "sw", style = "background:#143f3c"), "Leading"),
            span(span(class = "sw", style = "background:#bfe0da"), "Helping"),
            span(span(class = "sw", style = "background:#dcdcdc"), "Unavailable"),
            span(span(class = "sw", style = "background:#fff;box-shadow:inset 0 0 0 2px #b3261e"),
                 "Double booked")),
        uiOutput(ns("calendar"))
      ),
      card(card_header("My upcoming trips"),
           card_body(padding = 0, reactable::reactableOutput(ns("trips"))))
    ),
    div(
      card(
        card_header("Days I cannot help"),
        p(class = "cell-sub", "These are hard blocks: nobody, including you, can book you on these days."),
        dateRangeInput(ns("off"), "From and to", start = today_local() + 1, end = today_local() + 1,
                       min = today_local()),
        textInput(ns("reason"), "Reason (optional)", placeholder = "Leave, training, other duty"),
        actionButton(ns("add_off"), "Mark unavailable", class = "btn-primary"),
        hr(),
        uiOutput(ns("off_list"))
      ),
      card(
        card_header("My details"),
        textInput(ns("name"), "Name"),
        textInput(ns("email"), "Email for notifications"),
        selectInput(ns("office"), "Home office", choices = NULL),
        checkboxGroupInput(ns("skills"), "My skills", choices = NULL),
        actionButton(ns("save"), "Save details", class = "btn-primary")
      )
    )
  )
}

month_grid <- function(month_start, items, today = today_local()) {
  first <- month_start - (as.integer(format(month_start, "%u")) - 1)
  days <- first + 0:41
  if (format(days[36], "%m") != format(month_start, "%m")) days <- days[1:35]
  cell <- function(day) {
    hits <- items[items$start <= day & items$end >= day, ]
    cls <- c(if (format(day, "%m") != format(month_start, "%m")) "other",
             if (day == today) "today", if (nrow(hits) > 1) "double")
    tags$td(class = paste(cls, collapse = " "),
            div(class = "dnum", as.integer(format(day, "%d")),
                if (nrow(hits) > 1) span(class = "dbl-flag", "Double booked")),
            lapply(seq_len(nrow(hits)), function(i) {
              span(class = paste0("chip chip-", hits$kind[i]),
                   title = paste0(switch(hits$kind[i], leading = "Leading: ", helping = "Helping: ",
                                         "Unavailable: "), hits$label[i]),
                   hits$label[i])
            }))
  }
  tags$table(class = "cal",
    tags$thead(tags$tr(lapply(c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"), tags$th))),
    tags$tbody(lapply(split(days, (seq_along(days) - 1) %/% 7), function(week) {
      tags$tr(lapply(as.list(week), cell))
    })))
}

myServer <- function(id, d, me, pool, bump) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    month <- reactiveVal(as.Date(format(today_local(), "%Y-%m-01")))
    shift <- function(by) month(seq(month(), by = paste(by, "month"), length.out = 2)[2])
    observeEvent(input$prev, shift(-1))
    observeEvent(input$nxt, shift(1))
    observeEvent(input$today, month(as.Date(format(today_local(), "%Y-%m-01"))))

    my_busy <- reactive({
      b <- busy_table(d())
      b[b$user_id == me()$user_id, ]
    })

    output$month_label <- renderText(format(month(), "%B %Y"))
    output$calendar <- renderUI(month_grid(month(), my_busy()))

    output$trips <- reactable::renderReactable({
      t <- rank_trips_for_user(d(), me()$user_id)
      t <- t[t$my_role != "none", ]
      if (nrow(t) == 0) return(empty_table("Nothing booked. The trip board shows who needs help."))
      t <- t[order(t$trip_date), ]
      tbl <- data.frame(
        when = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s start</div>',
                       fmt_span(t$trip_date, t$end_date), t$start_time),
        trip = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s, led by %s</div>',
                       esc(t$site_name), esc(t$survey_type), esc(t$requester)),
        role = paste(ifelse(t$my_role == "leading", pill("Leading", "mine"), pill("Helping", "free")),
                     ifelse(is.na(t$conflict), "", pill("Double booked", "double"))),
        crew = crew_dots(t$n_confirmed, t$helpers_needed),
        drive = fmt_drive(t$minutes),
        action = ifelse(t$my_role == "helping",
                        js_button(ns("withdraw"), t$trip_id, "Withdraw", "btn-outline-secondary"),
                        js_button(ns("cancel"), t$trip_id, "Cancel", "btn-outline-danger"))
      )
      reactable::reactable(
        tbl, theme = tbl_theme(), sortable = FALSE, defaultPageSize = 6,
        columns = list(
          when = reactable::colDef("When", html = TRUE, minWidth = 130),
          trip = reactable::colDef("Trip", html = TRUE, minWidth = 220),
          role = reactable::colDef("Role", html = TRUE, minWidth = 130),
          crew = reactable::colDef("Crew", html = TRUE, minWidth = 95),
          drive = reactable::colDef("Drive", minWidth = 90),
          action = reactable::colDef("", html = TRUE, minWidth = 100, align = "right")
        ))
    })

    output$off_list <- renderUI({
      a <- d()$availability
      a <- a[a$user_id == me()$user_id & a$end_date >= today_local(), ]
      if (nrow(a) == 0) return(empty_note("No days blocked out."))
      a <- a[order(a$start_date), ]
      lapply(seq_len(nrow(a)), function(i) {
        div(class = "d-flex justify-content-between align-items-center mb-2",
            div(div(class = "cell-main", fmt_span(a$start_date[i], a$end_date[i])),
                div(class = "cell-sub", if (is.na(a$reason[i])) "Unavailable" else a$reason[i])),
            HTML(js_button(ns("del_off"), a$avail_id[i], "Remove", "btn-outline-secondary")))
      })
    })

    observeEvent(input$add_off, {
      req(input$off[1], input$off[2])
      res <- safely(do_unavailable(pool, d(), me()$user_id, input$off[1], input$off[2], input$reason))
      toast(res)
      if (res$ok) {
        updateTextInput(session, "reason", value = "")
        bump()
      }
    })

    observeEvent(input$del_off, {
      delete_unavailable(pool, input$del_off, me()$user_id)
      bump()
    })

    observeEvent(input$withdraw, {
      toast(safely(do_withdraw(pool, d(), me()$user_id, input$withdraw)))
      bump()
    })
    to_cancel <- reactiveVal(NULL)
    observeEvent(input$cancel, {
      t <- trip_summary(d())
      t <- t[t$trip_id == input$cancel, ]
      req(nrow(t) == 1)
      to_cancel(t$trip_id)
      showModal(cancel_modal(ns, t))
    })
    observeEvent(input$cancel_yes, {
      removeModal()
      req(to_cancel())
      toast(safely(do_cancel(pool, d(), me()$user_id, to_cancel())))
      to_cancel(NULL)
      bump()
    })

    # Add an event: a trip you lead that is not a request for help ------------
    observeEvent(input$ev_open, {
      dd <- d()
      s <- dd$sites[dd$sites$active == 1, ]
      s <- s[order(s$site_name), ]
      u <- merge(dd$users[dd$users$active == 1 & dd$users$user_id != me()$user_id, ],
                 dd$offices[, c("office_id", "office_name")])
      u <- u[order(u$display_name), ]
      showModal(modalDialog(
        title = "Add an event to my calendar", size = "l", easyClose = FALSE,
        p(class = "cell-sub", "For a trip you are leading that does not need a request: on your ",
          "own, or with a crew you have already arranged. Crew members you name are put on ",
          "the trip and emailed the details."),
        selectizeInput(ns("ev_site"), "Survey site", width = "100%",
                       choices = c(list(" " = ""), split(stats::setNames(s$site_id, s$site_name),
                                                         s$waterbody_type)),
                       options = list(placeholder = "Type a river, stream or lake")),
        layout_columns(
          col_widths = c(4, 2, 3, 3),
          dateInput(ns("ev_date"), "First day", value = today_local() + 7, min = today_local()),
          numericInput(ns("ev_days"), "Days", 1, min = 1, max = 14),
          selectInput(ns("ev_time"), "Start", selected = "07:30",
                      choices = sprintf("%02d:%s", rep(5:20, each = 2), c("00", "30"))),
          selectInput(ns("ev_survey"), "Survey type", choices = survey_types)),
        selectizeInput(ns("ev_crew"), "Pre-arranged crew (leave empty for a lead-only trip)",
                       choices = stats::setNames(u$user_id,
                                                 paste0(u$display_name, " (", u$office_name, ")")),
                       multiple = TRUE, width = "100%"),
        uiOutput(ns("ev_crew_check")),
        textAreaInput(ns("ev_notes"), "Notes", rows = 2, width = "100%",
                      placeholder = "Where to meet, what to bring"),
        footer = tagList(modalButton("Close"),
                         actionButton(ns("ev_save"), "Add event", class = "btn-primary"))))
    })

    ev_span <- reactive({
      req(input$ev_date)
      list(start = input$ev_date, end = input$ev_date + clean_int(input$ev_days, 1, 14, 1) - 1)
    })

    # Drive time and availability of each named crew member.
    output$ev_crew_check <- renderUI({
      if (!isTruthy(input$ev_crew) || !isTruthy(input$ev_site)) return(NULL)
      c <- rank_candidates(d(), input$ev_site, ev_span()$start, ev_span()$end)
      c <- c[match(input$ev_crew, c$user_id), ]
      blocks <- unavailable_reason(d(), c$user_id, ev_span()$start, ev_span()$end)
      div(class = "slot-box",
          if (any(!is.na(blocks))) div(class = "cell-sub mb-2", style = "color:#8f1d15",
            "Someone here has marked those days unavailable. The event cannot be added with them on the crew."), lapply(seq_len(nrow(c)), function(i) {
        div(class = "d-flex justify-content-between mb-2",
            div(tags$strong(c$display_name[i]),
                span(class = "cell-sub", paste0(" ", fmt_drive(c$minutes[i]), " from ",
                                                c$office_name[i]))),
            HTML(if (c$available[i]) pill("Free", "free")
                 else if (!is.na(blocks[i])) pill(paste("Unavailable:", blocks[i]), "muted")
                 else pill(paste("Double books:", c$conflict[i]), "double")))
      }))
    })

    add_event <- function(allow_conflict = FALSE) {
      safely(do_event(pool, d(), me()$user_id, input$ev_site, input$ev_date, input$ev_days,
                      input$ev_time, input$ev_survey, input$ev_notes,
                      if (is.null(input$ev_crew)) character() else input$ev_crew,
                      allow_conflict = allow_conflict))
    }
    ev_site_name <- function() d()$sites$site_name[d()$sites$site_id == input$ev_site]

    observeEvent(input$ev_save, {
      res <- add_event()
      if (isTRUE(res$conflict)) {
        return(showModal(modalDialog(
          title = "You are already booked then", easyClose = FALSE,
          div(class = "dbl-banner", "Double booking warning"),
          p("You want to add ", tags$strong(ev_site_name()), " on ",
            tags$strong(fmt_span(ev_span()$start, ev_span()$end), .noWS = "after"),
            ", but you already have this on:"),
          schedule_list(conflicts_for(d(), me()$user_id, ev_span()$start, ev_span()$end)),
          p(tags$strong("Do you want to double book yourself with this event?")),
          footer = tagList(modalButton("No, cancel"),
                           actionButton(ns("ev_dbl_yes"), "Yes, double book me",
                                        class = "btn-warning")))))
      }
      toast(res)
      if (res$ok) {
        removeModal()
        bump()
      }
    })

    observeEvent(input$ev_dbl_yes, {
      clash <- conflicts_for(d(), me()$user_id, ev_span()$start, ev_span()$end)
      clash$new <- FALSE
      mine <- data.frame(what = paste("Leading trip:", ev_site_name()), start = ev_span()$start,
                         end = ev_span()$end, start_time = input$ev_time, new = TRUE)
      both <- rbind(clash[, names(mine)], mine)
      both <- both[order(both$start, both$start_time), ]
      showModal(modalDialog(
        title = "Check your new schedule", easyClose = FALSE,
        div(class = "dbl-banner", "Second confirmation"),
        p("If you go ahead, this is what you will be committed to on ",
          tags$strong(fmt_span(ev_span()$start, ev_span()$end), .noWS = "after"), ":"),
        schedule_list(both),
        p(tags$strong("Are you sure?")),
        footer = tagList(modalButton("No, cancel"),
                         actionButton(ns("ev_dbl_confirm"), "Yes, I am sure", class = "btn-danger"))))
    })

    observeEvent(input$ev_dbl_confirm, {
      removeModal()
      toast(add_event(allow_conflict = TRUE))
      bump()
    })

    # Fill the details form whenever the signed-in person changes.
    observeEvent(me()$user_id, {
      u <- me()
      dd <- isolate(d())
      o <- dd$offices[order(dd$offices$office_name), ]
      updateTextInput(session, "name", value = u$display_name)
      updateTextInput(session, "email", value = if (is.na(u$email)) "" else u$email)
      updateSelectInput(session, "office", choices = stats::setNames(o$office_id, o$office_name),
                        selected = u$office_id)
      updateCheckboxGroupInput(
        session, "skills", choices = stats::setNames(dd$skills$skill_id, dd$skills$skill_name),
        selected = dd$user_skills$skill_id[dd$user_skills$user_id == u$user_id])
    })

    observeEvent(input$save, {
      if (!nzchar(trimws(input$name))) {
        return(toast(list(ok = FALSE, msg = "Your name cannot be blank.")))
      }
      save_user(pool, me()$user_id, input$name, input$email, input$office,
                skill_ids = if (is.null(input$skills)) character() else input$skills)
      toast(list(ok = TRUE, msg = "Details saved. Drive times now use your new home office."))
      bump()
    })
  })
}
