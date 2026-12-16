# Request help: post a trip and see who is closest and free -------------------

requestUI <- function(id) {
  ns <- NS(id)
  layout_columns(
    col_widths = c(4, 8), fill = FALSE,
    card(
      card_header("Ask for help on a survey trip"),
      selectizeInput(ns("site"), "Survey site", choices = NULL,
                     options = list(placeholder = "Type a river, stream or lake")),
      layout_columns(
        col_widths = c(7, 5),
        dateInput(ns("date"), "First day", value = today_local() + 7, min = today_local()),
        numericInput(ns("days"), "Days", 1, min = 1, max = 14)),
      layout_columns(
        col_widths = c(7, 5),
        selectInput(ns("survey"), "Survey type", choices = survey_types),
        selectInput(ns("time"), "Start", selected = "07:30",
                    choices = sprintf("%02d:%s", rep(5:20, each = 2), c("00", "30")))),
      numericInput(ns("need"), "Helpers needed", 2, min = 1, max = 8),
      div(class = "slot-box",
          div(class = "d-flex justify-content-between align-items-baseline",
              tags$label(class = "form-label mb-1", "Skills wanted from each helper"),
              actionLink(ns("copy"), "Copy helper 1 to all")),
          div(class = "cell-sub mb-2", "Leave a helper blank if anyone will do."),
          uiOutput(ns("slot_inputs"))),
      textAreaInput(ns("notes"), "Notes for helpers", rows = 2,
                    placeholder = "Where to meet, what to bring"),
      radioButtons(ns("invite"), "Who to email when this is posted",
                   choices = c("The 5 closest people who are free" = "closest",
                               "All members" = "all", "Nobody" = "none")),
      conditionalPanel(
        "input.invite == 'closest'", ns = ns,
        checkboxInput(ns("require"), "Only people with every skill wanted from at least one helper",
                      FALSE),
        uiOutput(ns("require_note"))),
      actionButton(ns("post"), "Post request", class = "btn-primary")
    ),
    div(
      card(card_header(textOutput(ns("cand_title"), inline = TRUE)),
           card_body(padding = 0, reactable::reactableOutput(ns("cand"))),
           card_footer(class = "cell-sub",
             "Match score: 60% how close their home office is (0 at a 3-hour drive), ",
             "40% how much of the skill list they have for the helper slot they fit best. ",
             "Busy people score 0.")),
      card(card_header("My requests and events"),
           card_body(padding = 0, reactable::reactableOutput(ns("mine"))))
    )
  )
}

requestServer <- function(id, d, me, pool, bump) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    n_slots <- reactive(clean_int(input$need, 1, 8, 1))
    n_days <- reactive(clean_int(input$days, 1, 14, 1))

    # If someone types a number outside the allowed range, show what will be used.
    observe({
      if (isTruthy(input$need) && !identical(as.numeric(input$need), as.numeric(n_slots()))) {
        updateNumericInput(session, "need", value = n_slots())
      }
      if (isTruthy(input$days) && !identical(as.numeric(input$days), as.numeric(n_days()))) {
        updateNumericInput(session, "days", value = n_days())
      }
    })

    just_posted <- FALSE  # set after a successful post so the site box is cleared
    observe({
      s <- d()$sites
      s <- s[s$active == 1, ]
      s <- s[order(s$site_name), ]
      groups <- split(stats::setNames(s$site_id, s$site_name), s$waterbody_type)
      updateSelectizeInput(session, "site", choices = c(list(" " = ""), groups),
                           selected = if (just_posted) "" else isolate(input$site))
      just_posted <<- FALSE
    })

    # One skills box per helper. Existing choices survive a change in the count.
    output$slot_inputs <- renderUI({
      sk <- isolate(d())$skills
      lapply(seq_len(n_slots()), function(i) {
        selectInput(ns(paste0("slot_", i)), paste("Helper", i),
                    choices = stats::setNames(sk$skill_id, sk$skill_name), multiple = TRUE,
                    selected = isolate(input[[paste0("slot_", i)]]))
      })
    })

    slot_skills <- reactive({
      lapply(seq_len(n_slots()), function(i) {
        x <- input[[paste0("slot_", i)]]
        if (is.null(x)) character() else x
      })
    })

    observeEvent(input$copy, {
      for (i in seq_len(n_slots())[-1]) {
        updateSelectInput(session, paste0("slot_", i), selected = slot_skills()[[1]])
      }
    })

    span <- reactive({
      req(input$date)
      list(start = input$date, end = input$date + n_days() - 1)
    })

    candidates <- reactive({
      req(nzchar(input$site), me())
      rank_candidates(d(), input$site, span()$start, span()$end, slot_skills(),
                      exclude_users = me()$user_id)
    })

    # Who the current email choice would reach.
    recipients <- reactive({
      req(nzchar(input$site), me())
      invite_recipients(d(), input$site, span()$start, span()$end, slot_skills(), me()$user_id,
                        input$invite, isTRUE(input$require))$user_id
    })

    output$cand_title <- renderText({
      if (!isTruthy(input$site)) return("Who is closest and free")
      s <- d()$sites
      sprintf("Who is closest and free: %s, %s", s$site_name[s$site_id == input$site],
              fmt_span(span()$start, span()$end))
    })

    output$cand <- reactable::renderReactable({
      if (!isTruthy(input$site)) {
        return(empty_table("Choose a site and date to see who could help."))
      }
      c <- candidates()
      any_skills <- any(lengths(slot_skills()) > 0)
      tbl <- data.frame(
        who = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s</div>',
                      esc(c$display_name), esc(c$office_name)),
        drive = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s mi</div>',
                        fmt_drive(c$minutes), round(c$miles)),
        skills = ifelse(c$skill_frac == 1, pill(paste("Fits helper", c$best_slot), "free"),
          sprintf('<div class="cell-main">Closest to helper %d</div><div class="cell-sub">Missing: %s</div>',
                  c$best_slot, esc(c$skills_missing))),
        free = ifelse(c$available, pill("Free", "free"), pill(c$conflict, "busy")),
        score = ifelse(c$available, score_bar(c$score), ""),
        email = ifelse(c$user_id %in% recipients(), pill("Will be emailed", "mine"), "")
      )
      reactable::reactable(
        tbl, theme = tbl_theme(), sortable = FALSE, defaultPageSize = 8, highlight = TRUE,
        columns = list(
          who = reactable::colDef("Person and home office", html = TRUE, minWidth = 200),
          drive = reactable::colDef("Drive to site", html = TRUE, minWidth = 95),
          skills = reactable::colDef("Skills", html = TRUE, minWidth = 160, show = any_skills),
          free = reactable::colDef("Those days", html = TRUE, minWidth = 150),
          score = reactable::colDef("Match", html = TRUE, minWidth = 115),
          email = reactable::colDef("", html = TRUE, minWidth = 125)
        ))
    })

    output$mine <- reactable::renderReactable({
      t <- trip_summary(d())
      t <- t[t$requester_id == me()$user_id & t$end_date >= today_local() & t$status != "cancelled", ]
      if (nrow(t) == 0) return(empty_table("You have no upcoming requests or events."))
      t <- t[order(t$trip_date), ]
      tbl <- data.frame(
        trip = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s, %s</div>',
                       esc(t$site_name), fmt_span(t$trip_date, t$end_date), esc(t$survey_type)),
        crew = crew_dots(t$n_confirmed, t$helpers_needed),
        roster = paste0(
          ifelse(nzchar(t$roster), esc(t$roster), '<span class="cell-sub">Nobody yet</span>'),
          ifelse(nzchar(t$open_slots),
                 sprintf('<div class="cell-sub">Still open: %s</div>', esc(t$open_slots)), "")),
        status = ifelse(t$needs == 0, pill("Filled", "free"),
                        ifelse(t$urgency == "urgent", pill("Short-handed", "urgent"),
                               pill("Open", "muted"))),
        action = js_button(ns("cancel"), t$trip_id, "Cancel", "btn-outline-danger")
      )
      reactable::reactable(
        tbl, theme = tbl_theme(), sortable = FALSE, defaultPageSize = 6,
        columns = list(
          trip = reactable::colDef("Trip", html = TRUE, minWidth = 220),
          crew = reactable::colDef("Crew", html = TRUE, minWidth = 90),
          roster = reactable::colDef("Signed up", html = TRUE, minWidth = 240),
          status = reactable::colDef("Status", html = TRUE, minWidth = 110),
          action = reactable::colDef("", html = TRUE, minWidth = 90, align = "right")
        ))
    })

    output$require_note <- renderUI({
      if (isTRUE(input$require) && any(lengths(slot_skills()) == 0)) {
        div(class = "cell-sub mb-3", "At least one helper has no skills listed, so anyone ",
            "qualifies and this filter changes nothing.")
      }
    })

    # Posting. If the requester already has something on those days they can
    # still post, but only after two confirmations, the same as for sign-ups.
    post <- function(allow_conflict = FALSE) {
      safely(do_post(pool, d(), me()$user_id, input$site, input$date, input$days,
                     input$time, input$survey, input$need, input$notes, slot_skills(),
                     invite_mode = input$invite, require_skills = isTRUE(input$require),
                     allow_conflict = allow_conflict))
    }
    finish <- function(res) {
      toast(res)
      if (res$ok) {
        # Clear the form so a second click cannot post the same request twice.
        just_posted <<- TRUE
        updateSelectizeInput(session, "site", selected = "")
        updateTextAreaInput(session, "notes", value = "")
        for (i in seq_len(n_slots())) {
          updateSelectInput(session, paste0("slot_", i), selected = character(0))
        }
        bump()
      }
    }
    site_name <- function() d()$sites$site_name[d()$sites$site_id == input$site]

    observeEvent(input$post, {
      res <- post()
      if (!isTRUE(res$conflict)) return(finish(res))
      showModal(modalDialog(
        title = "You are already booked then", easyClose = TRUE,
        div(class = "dbl-banner", "Double booking warning"),
        p("You want to lead a trip to ", tags$strong(site_name()), " on ",
          tags$strong(fmt_span(span()$start, span()$end), .noWS = "after"),
          ", but you already have this on:"),
        schedule_list(conflicts_for(d(), me()$user_id, span()$start, span()$end)),
        p(tags$strong("Do you want to double book yourself by posting this request?")),
        footer = tagList(modalButton("No, go back"),
                         actionButton(ns("dbl_yes"), "Yes, double book me", class = "btn-warning"))))
    })

    observeEvent(input$dbl_yes, {
      clash <- conflicts_for(d(), me()$user_id, span()$start, span()$end)
      clash$new <- FALSE
      mine <- data.frame(what = paste("Leading trip:", site_name()), start = span()$start,
                         end = span()$end, start_time = input$time, new = TRUE)
      both <- rbind(clash[, names(mine)], mine)
      both <- both[order(both$start, both$start_time), ]
      showModal(modalDialog(
        title = "Check your new schedule", easyClose = FALSE,
        div(class = "dbl-banner", "Second confirmation"),
        p("If you go ahead, this is what you will be committed to on ",
          tags$strong(fmt_span(span()$start, span()$end), .noWS = "after"), ":"),
        schedule_list(both),
        p("Helpers will sign up expecting you to lead this trip. ", tags$strong("Are you sure?")),
        footer = tagList(modalButton("No, cancel"),
                         actionButton(ns("dbl_confirm"), "Yes, I am sure", class = "btn-danger"))))
    })

    observeEvent(input$dbl_confirm, {
      removeModal()
      finish(post(allow_conflict = TRUE))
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
  })
}
