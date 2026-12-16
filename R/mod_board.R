# Trip board: every open request, best fit for the signed-in person first ----

boardUI <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(
      title = "Filter requests", width = 270,
      dateRangeInput(ns("dates"), "Trip dates", start = today_local(), end = today_local() + 45),
      selectInput(ns("survey"), "Survey type", choices = survey_types, multiple = TRUE),
      checkboxGroupInput(ns("wtype"), "Waterbody", choices = c("River", "Stream", "Lake"),
                         selected = c("River", "Stream", "Lake"), inline = TRUE),
      selectInput(ns("max_min"), "Drive from my office",
                  choices = c("Any distance" = 9999, "Within 1 hour" = 60, "Within 1.5 hours" = 90,
                              "Within 2 hours" = 120, "Within 3 hours" = 180)),
      checkboxInput(ns("free_only"), "Only days I am free", FALSE),
      checkboxInput(ns("show_filled"), "Show filled requests, including mine", FALSE),
      selectInput(ns("sort"), "List order",
                  choices = c("Best fit for me" = "fit", "Soonest first" = "date",
                              "Shortest drive first" = "drive"))
    ),
    uiOutput(ns("boxes")),
    layout_columns(
      col_widths = c(4, 8),
      card(full_screen = TRUE, class = "map-card", fill = FALSE,
           card_header("Where help is needed"),
           card_body(padding = 0, fillable = FALSE, leaflet::leafletOutput(ns("map"), height = 540))),
      card(card_header(textOutput(ns("tbl_title"), inline = TRUE)),
           card_body(padding = 0, reactable::reactableOutput(ns("tbl"))))
    )
  )
}

boardServer <- function(id, d, me, pool, bump) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ranked <- reactive({
      req(me())
      rank_trips_for_user(d(), me()$user_id)
    })

    shown <- reactive({
      t <- ranked()
      req(input$dates[1], input$dates[2])
      mine <- t$my_role != "none"
      keep <- t$trip_date >= input$dates[1] & t$trip_date <= input$dates[2] &
        t$waterbody_type %in% input$wtype
      if (length(input$survey)) keep <- keep & t$survey_type %in% input$survey
      keep <- keep & (mine | t$minutes <= as.numeric(input$max_min))
      if (input$free_only) keep <- keep & (mine | t$available)
      if (!input$show_filled) keep <- keep & t$needs > 0
      t <- t[keep, ]
      switch(input$sort,
             date = t[order(t$trip_date, t$start_time), ],
             drive = t[order(t$minutes, t$trip_date), ],
             t)
    })

    output$tbl_title <- renderText({
      paste0(if (input$show_filled) "Requests and filled trips, " else "Open requests, ",
             switch(input$sort, date = "soonest first", drive = "shortest drive first",
                    "best fit for you first"))
    })

    output$boxes <- renderUI({
      t <- ranked()
      open <- t[t$needs > 0, ]
      mine <- t[t$my_role != "none", ]
      near <- open[open$available & open$minutes <= 90 & open$my_role == "none", ]
      stat <- function(label, value, class = "") {
        div(class = paste("stat", class), div(class = "stat-n", value), div(class = "stat-l", label))
      }
      div(class = "stat-row",
          stat("Open requests", nrow(open)),
          stat("Helper slots to fill", sum(open$needs)),
          stat("Short-handed within 3 days", sum(open$urgency == "urgent"), "stat-warn"),
          stat("Within 90 min, and you are free", nrow(near), "stat-key"),
          stat("My upcoming trips", nrow(mine)))
    })

    # The button (or note) at the end of each row and in each map popup.
    action_html <- function(t) {
      ifelse(t$my_role == "leading", pill("Your trip", "mine"),
        ifelse(t$my_role == "helping",
               js_button(ns("withdraw"), t$trip_id, "Withdraw", "btn-outline-secondary"),
          ifelse(t$needs == 0, pill("Full", "muted"),
            ifelse(t$available, js_button(ns("signup"), t$trip_id, "Sign up"),
              ifelse(t$blocked, '<span class="cell-sub">Blocked day</span>',
                     js_button(ns("signup"), t$trip_id, "Not free", "btn-notfree"))))))
    }

    output$tbl <- reactable::renderReactable({
      t <- shown()
      if (nrow(t) == 0) return(empty_table("No requests match these filters."))
      slots <- slot_table(d())
      urgent_pill <- ifelse(t$urgency == "urgent", paste0(" ", pill("Urgent", "urgent")),
                            ifelse(t$urgency == "soon", paste0(" ", pill("Soon", "soon")), ""))
      tbl <- data.frame(
        when = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s start%s</div>',
                       fmt_span(t$trip_date, t$end_date), t$start_time, urgent_pill),
        where = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s, led by %s</div>',
                        esc(t$site_name), esc(t$survey_type), esc(t$requester)),
        crew = crew_dots(t$n_confirmed, t$helpers_needed),
        drive = sprintf('<div class="cell-main">%s</div><div class="cell-sub">%s mi</div>',
                        fmt_drive(t$minutes), round(t$miles)),
        fit = ifelse(t$my_role != "none",
                     ifelse(is.na(t$conflict), "", pill("Double booked", "double")),
                     ifelse(t$available, paste0(pill("Free", "free"), "<div>", score_bar(t$score), "</div>"),
                            pill(t$conflict, "busy"))),
        action = action_html(t)
      )
      reactable::reactable(
        tbl, theme = tbl_theme(), sortable = FALSE, pagination = TRUE, defaultPageSize = 8,
        highlight = TRUE, onClick = "expand",
        columns = list(
          when = reactable::colDef("When", html = TRUE, minWidth = 120),
          where = reactable::colDef("Where and what", html = TRUE, minWidth = 200),
          crew = reactable::colDef("Crew", html = TRUE, minWidth = 80),
          drive = reactable::colDef("Drive", html = TRUE, minWidth = 90),
          fit = reactable::colDef("Your fit", html = TRUE, minWidth = 120),
          action = reactable::colDef("", html = TRUE, minWidth = 95, align = "right")
        ),
        details = function(i) {
          htmltools::div(class = "detail", htmltools::tags$dl(
            htmltools::tags$dt("Helpers wanted"),
            htmltools::tags$dd(
              if (t$helpers_needed[i] == 0) "None. The lead is doing this one alone.",
              lapply(which(slots$trip_id == t$trip_id[i]), function(k) {
                open <- is.na(slots$user_id[k])
                htmltools::div(
                  sprintf("Helper %d: %s. ", slots$slot_no[k], slots$skills[k]),
                  if (open) htmltools::span(class = "pill pill-soon", "Open")
                  else htmltools::tags$strong(slots$filled_by[k]),
                  if (open && t$my_role[i] == "none" && isTRUE(slots$slot_no[k] == t$best_slot[i])) {
                    htmltools::span(class = "cell-sub", " your best fit")
                  })
              })),
            htmltools::tags$dt("Notes from the lead"),
            htmltools::tags$dd(if (is.na(t$notes[i])) "None" else t$notes[i]),
            htmltools::tags$dt("Location"),
            htmltools::tags$dd(sprintf("%s County (%.3f, %.3f)", t$county[i], t$lat[i], t$lon[i]))
          ))
        }
      )
    })

    # The map is drawn once. Markers are then swapped in and out, so changing
    # a filter or signing up does not reset the zoom, the basemap, or the view.
    output$map <- leaflet::renderLeaflet(base_map())

    observe({
      t <- shown()
      office <- d()$offices[d()$offices$office_id == me()$office_id, ]
      req(input$map_zoom)  # wait until the map exists in the browser
      m <- leaflet::leafletProxy("map", session) |>
        leaflet::clearMarkers() |>
        leaflet::clearControls() |>
        leaflet::clearPopups()
      if (nrow(office)) {
        m <- leaflet::addMarkers(m, lng = office$lon, lat = office$lat,
                                 label = paste("Your home office:", office$office_name))
      }
      if (nrow(t) == 0) return()

      # One marker per site. Its popup lists every trip there, each with its
      # own button, so trips at the same site never hide behind one another.
      t$mine <- t$my_role != "none"
      t <- t[order(t$trip_date, t$start_time), ]
      t$block <- sprintf(
        "<div class='pop-trip'>%s<strong>%s, %s start</strong><br>%s, led by %s<br>Crew %d of %d<div style='margin-top:5px'>%s</div></div>",
        ifelse(t$mine, paste0(pill(ifelse(t$my_role == "leading", "You are leading this trip",
                                          "You are on this crew"), "mine"), "<br>"), ""),
        fmt_span(t$trip_date, t$end_date), t$start_time, esc(t$survey_type), esc(t$requester),
        t$n_confirmed, t$helpers_needed, action_html(t))
      rank <- c(urgent = 1, soon = 2, open = 3, filled = 4)
      sites <- do.call(rbind, lapply(split(t, t$site_id), function(x) {
        data.frame(
          lon = x$lon[1], lat = x$lat[1], n = nrow(x), needs = sum(x$needs), mine = any(x$mine),
          urgency = names(rank)[min(rank[x$urgency])],
          label = sprintf("%s%s: %d trip%s", if (any(x$mine)) "You are on a trip here. " else "",
                          x$site_name[1], nrow(x), if (nrow(x) == 1) "" else "s"),
          popup = sprintf("<div class='pop-site'>%s</div><div class='cell-sub'>%s from your office</div>%s",
                          esc(x$site_name[1]), fmt_drive(x$minutes[1]),
                          paste(x$block, collapse = "")))
      }))
      for (grp in c(FALSE, TRUE)) {
        s <- sites[sites$mine == grp, ]
        if (!nrow(s)) next
        m <- leaflet::addCircleMarkers(
          m, lng = s$lon, lat = s$lat, radius = pmin(22, 7 + 2.5 * s$needs + if (grp) 2 else 0),
          stroke = TRUE, color = if (grp) "#111111" else "#ffffff",
          weight = if (grp) 3 else 1.5, opacity = 1, dashArray = if (grp) "5 5" else NULL,
          fillColor = unname(urgency_colors[s$urgency]), fillOpacity = 0.9,
          popup = s$popup, popupOptions = leaflet::popupOptions(maxHeight = 280, minWidth = 230),
          label = s$label)
      }
      present <- names(urgency_colors)[names(urgency_colors) %in% sites$urgency]
      m <- leaflet::addLegend(m, "bottomright", colors = unname(urgency_colors[present]),
                              labels = unname(urgency_labels[present]), opacity = 0.9)
      if (any(sites$mine)) {
        leaflet::addControl(m, position = "bottomright", html = paste0(
          '<span class="map-mine-key"></span> Dashed outline: you are already on a trip here'))
      }
    })

    # Signing up. If the person already has another trip on those days they
    # can still go ahead, but only after two confirmations: first what they
    # are already booked on, then what their day would look like.
    pending <- reactiveVal(NULL)

    observeEvent(input$signup, {
      t <- ranked()[ranked()$trip_id == input$signup, ]
      req(nrow(t) == 1)
      clash <- conflicts_for(d(), me()$user_id, t$trip_date, t$end_date)
      # No clash, or a day marked unavailable (which do_signup refuses outright).
      if (nrow(clash) == 0 || t$blocked) {
        toast(safely(do_signup(pool, d(), me()$user_id, t$trip_id)))
        return(bump())
      }
      pending(t$trip_id)
      showModal(modalDialog(
        title = "You are already booked then", easyClose = TRUE,
        div(class = "dbl-banner", "Double booking warning"),
        p("You want to sign up for ", tags$strong(t$site_name), paste0(" (", t$survey_type, ") on "),
          tags$strong(fmt_span(t$trip_date, t$end_date), .noWS = "after"),
          ", but you already have this on:"),
        schedule_list(clash),
        p(tags$strong("Do you want to double book yourself with this new sign-up?")),
        footer = tagList(modalButton("No, go back"),
                         actionButton(ns("dbl_yes"), "Yes, double book me", class = "btn-warning"))))
    })

    observeEvent(input$dbl_yes, {
      t <- ranked()[ranked()$trip_id == pending(), ]
      req(nrow(t) == 1)
      clash <- conflicts_for(d(), me()$user_id, t$trip_date, t$end_date)
      clash$new <- FALSE
      mine <- data.frame(what = paste("Helping on trip:", t$site_name), start = t$trip_date,
                         end = t$end_date, start_time = t$start_time, new = TRUE)
      both <- rbind(clash[, names(mine)], mine)
      both <- both[order(both$start, both$start_time), ]
      showModal(modalDialog(
        title = "Check your new schedule", easyClose = FALSE,
        div(class = "dbl-banner", "Second confirmation"),
        p("If you go ahead, this is what you will be committed to on ",
          tags$strong(fmt_span(t$trip_date, t$end_date), .noWS = "after"), ":"),
        schedule_list(both),
        p("The trip lead will count on you being there. ", tags$strong("Are you sure?")),
        footer = tagList(modalButton("No, cancel"),
                         actionButton(ns("dbl_confirm"), "Yes, I am sure", class = "btn-danger"))))
    })

    observeEvent(input$dbl_confirm, {
      removeModal()
      req(pending())
      toast(safely(do_signup(pool, d(), me()$user_id, pending(), allow_conflict = TRUE)))
      pending(NULL)
      bump()
    })

    observeEvent(input$withdraw, {
      toast(safely(do_withdraw(pool, d(), me()$user_id, input$withdraw)))
      bump()
    })
  })
}
