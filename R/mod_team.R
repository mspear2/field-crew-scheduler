# Team: who is where over the next few weeks ---------------------------------

teamUI <- function(id) {
  ns <- NS(id)
  card(
    card_header("Who is free, and who is already out"),
    layout_columns(
      col_widths = c(3, 3, 3), fill = FALSE,
      dateInput(ns("start"), "Starting", value = today_local()),
      selectInput(ns("days"), "Showing", choices = c("2 weeks" = 14, "3 weeks" = 21, "4 weeks" = 28)),
      selectInput(ns("region"), "Region", choices = "All regions")),
    div(class = "legend-row",
        span(span(class = "sw", style = "background:#e4f1ee"), "Free"),
        span(span(class = "sw", style = "background:#4fa39a"), "Helping on a trip"),
        span(span(class = "sw", style = "background:#143f3c"), "Leading a trip"),
        span(span(class = "sw", style = "background:#cfcfcf"), "Unavailable"),
        span(span(class = "sw", style = "background:#b3261e"), "Double booked"),
        span("Hover over a cell for details.")),
    div(class = "team-wrap", uiOutput(ns("grid")))
  )
}

teamServer <- function(id, d, me) {
  moduleServer(id, function(input, output, session) {
    observe({
      updateSelectInput(session, "region",
                        choices = c("All regions", sort(unique(d()$offices$region))),
                        selected = isolate(input$region))
    })

    output$grid <- renderUI({
      req(input$start)
      dd <- d()
      days <- input$start + seq_len(as.integer(input$days)) - 1
      u <- merge(dd$users[dd$users$active == 1, ], dd$offices[, c("office_id", "office_name", "region")])
      if (input$region != "All regions") u <- u[u$region == input$region, ]
      u <- u[order(u$region, u$office_name, u$display_name), ]
      busy <- busy_table(dd)
      wkend <- format(days, "%u") %in% c("6", "7")
      head_row <- tags$tr(
        tags$th(""), tags$th(""),
        lapply(seq_along(days), function(j) {
          tags$th(class = if (wkend[j]) "wkend", format(days[j], "%a"), tags$br(),
                  paste(format(days[j], "%b"), as.integer(format(days[j], "%d"))))
        }))
      rows <- lapply(seq_len(nrow(u)), function(i) {
        b <- busy[busy$user_id == u$user_id[i], ]
        tags$tr(
          class = if (u$user_id[i] == me()$user_id) "me",
          tags$td(class = "name", u$display_name[i], if (u$user_id[i] == me()$user_id) " (you)"),
          tags$td(class = "office", u$office_name[i]),
          lapply(seq_along(days), function(j) {
            hit <- b[b$start <= days[j] & b$end >= days[j], ]
            kind <- if (nrow(hit) > 1) "double" else if (nrow(hit)) hit$kind[1] else "free"
            tags$td(class = paste("c", kind, if (wkend[j]) "wkend"),
                    title = if (nrow(hit) > 1) {
                      paste("Double booked:", paste(hit$label, collapse = " + "))
                    } else if (nrow(hit)) {
                      paste0(tools::toTitleCase(kind), ": ", hit$label[1])
                    } else "Free")
          }))
      })
      tags$table(class = "team", tags$thead(head_row), tags$tbody(rows))
    })
  })
}
