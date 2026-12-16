# Small pieces of HTML shared by the screens ---------------------------------

urgency_colors <- c(urgent = "#c4472d", soon = "#d99a1e", open = "#1f7a72", filled = "#93a3a1")
urgency_labels <- c(urgent = "Needs help within 3 days", soon = "Needs help within 10 days",
                    open = "Needs help, later", filled = "Crew filled")

esc <- function(x) htmltools::htmlEscape(x)

pill <- function(text, kind = "muted") sprintf('<span class="pill pill-%s">%s</span>', kind, esc(text))

# Row of dots: filled slots solid, open slots hollow.
crew_dots <- function(n, need) {
  vapply(seq_along(n), function(i) {
    if (need[i] == 0) return('<span class="dots-n">Lead only</span>')
    sprintf('<span class="dots" title="%d of %d helpers">%s%s</span> <span class="dots-n">%d/%d</span>',
            n[i], need[i], strrep('<i class="dot on"></i>', min(n[i], need[i])),
            strrep('<i class="dot"></i>', max(0, need[i] - n[i])), n[i], need[i])
  }, character(1))
}

js_button <- function(input_id, value, label, class = "btn-primary") {
  sprintf(paste0('<button class="btn btn-sm %s" onclick="event.stopPropagation();',
                 "Shiny.setInputValue('%s','%s',{priority:'event'})\">%s</button>"),
          class, input_id, value, label)
}

score_bar <- function(score) {
  sprintf(paste0('<div class="score"><div class="score-fill" style="width:%d%%"></div></div>',
                 '<span class="score-n">%d</span>'), as.integer(score), as.integer(score))
}

toast <- function(res) {
  shiny::showNotification(res$msg, type = if (res$ok) "message" else "error", duration = 6)
}

illinois_outline <- function() {
  m <- maps::map("state", "illinois", plot = FALSE, fill = TRUE)
  data.frame(lng = m$x, lat = m$y)
}

base_map <- function() {
  il <- illinois_outline()
  leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 6, scrollWheelZoom = FALSE)) |>
    leaflet::addProviderTiles("Esri.WorldGrayCanvas", group = "Esri gray") |>
    leaflet::addProviderTiles("OpenStreetMap", group = "OpenStreetMap") |>
    leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
    leaflet::addLayersControl(baseGroups = c("Esri gray", "OpenStreetMap", "Satellite"),
                              position = "topright",
                              options = leaflet::layersControlOptions(collapsed = FALSE)) |>
    leaflet::addPolygons(lng = il$lng, lat = il$lat, fill = FALSE, color = "#1f5f5b",
                         weight = 2, opacity = 0.7) |>
    leaflet::fitBounds(-91.6, 36.9, -87.4, 42.6) |>
    leaflet::setMaxBounds(-94.5, 35.5, -84.5, 44)
}

empty_note <- function(text) shiny::div(class = "empty-note", text)

tbl_theme <- function() {
  reactable::reactableTheme(
    borderColor = "#e3e9e8", headerStyle = list(fontSize = "12px", textTransform = "uppercase",
      letterSpacing = ".05em", color = "#5c6f6d", fontWeight = 600),
    cellPadding = "10px 12px")
}

# A person's commitments as a list, for the double-booking warnings. `items`
# has columns what, start, end, start_time and (optionally) new.
schedule_list <- function(items) {
  shiny::tags$ul(class = "sched-list", lapply(seq_len(nrow(items)), function(i) {
    is_new <- isTRUE(items$new[i])
    shiny::tags$li(class = if (is_new) "new",
      shiny::tags$strong(items$what[i]),
      shiny::div(class = "cell-sub", paste0(
        fmt_span(items$start[i], items$end[i]),
        if (!is.na(items$start_time[i])) paste0(", ", items$start_time[i], " start"))),
      if (is_new) shiny::HTML(pill("New", "double")))
  }))
}

# Run an action; if it throws, tell the person instead of ending their session.
safely <- function(expr) {
  tryCatch(expr, error = function(e) {
    message("Action failed: ", conditionMessage(e))
    list(ok = FALSE, msg = "Something went wrong and nothing was saved. Please try again.")
  })
}

# A one-line message in place of an empty table.
empty_table <- function(text) {
  reactable::reactable(
    data.frame(x = text), sortable = FALSE, pagination = FALSE, borderless = TRUE,
    columns = list(x = reactable::colDef(name = "", headerStyle = list(display = "none"),
                                         style = list(color = "#5c6f6d", padding = "18px 16px"))))
}

# Ask before cancelling a trip: it cannot be undone and helpers are emailed.
cancel_modal <- function(ns, t) {
  shiny::modalDialog(
    title = "Cancel this trip?", easyClose = TRUE,
    shiny::p(shiny::tags$strong(t$site_name), paste0(", ", fmt_span(t$trip_date, t$end_date), ".")),
    shiny::p(if (t$n_confirmed > 0) {
      sprintf("%s will be emailed that it is off. This cannot be undone.", t$roster)
    } else "Nobody has signed up yet. This cannot be undone."),
    footer = shiny::tagList(shiny::modalButton("Keep the trip"),
                            shiny::actionButton(ns("cancel_yes"), "Cancel the trip",
                                                class = "btn-danger")))
}
