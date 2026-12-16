# Field crew scheduler
# Shiny app for IDNR field crews to ask for help on survey trips and to sign
# up for each other's trips. See README.md for setup and deployment.

library(shiny)
library(bslib)

# Files in R/ are sourced automatically by Shiny before this file runs.

pool <- db_connect()
db_init(pool)
onStop(function() pool::poolClose(pool))

# Bumped after every write so all open sessions in this R process refresh.
db_version <- reactiveVal(0)
bump <- function() db_version(isolate(db_version()) + 1)

# In demo mode, start as whoever has the most open trips close by, so the
# board has something to show.
demo_default <- local({
  d <- db_read(pool)
  n_near <- vapply(d$users$user_id, function(id) {
    t <- rank_trips_for_user(d, id)
    sum(t$needs > 0 & t$available & t$minutes <= 90 & t$my_role == "none")
  }, numeric(1))
  d$users$user_id[which.max(n_near)]
})

demo_env <- Sys.getenv("SCHED_DEMO_MODE", "auto")  # "true", "false" or "auto"
admin_users <- trimws(strsplit(Sys.getenv("SCHED_ADMIN_USERS", ""), ",")[[1]])

# A function, so dates in the screens are worked out afresh for each visitor
# rather than once when the server process starts.
ui <- function(request) page_navbar(
  title = "Field Crew Scheduler",
  id = "nav",
  theme = bs_theme(version = 5, primary = "#1f5f5b", secondary = "#5c6f6d",
                   "border-radius" = "0.5rem", "font-size-base" = "0.95rem"),
  header = tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
  fillable = FALSE,
  nav_panel("Trip board", boardUI("board")),
  nav_panel("Request help", requestUI("request")),
  nav_panel("My schedule", myUI("my")),
  nav_panel("Team", teamUI("team")),
  nav_panel("Admin", adminUI("admin")),
  nav_spacer(),
  nav_item(uiOutput("who"))
)

server <- function(input, output, session) {
  # On Posit Connect, session$user is the signed-in person's username.
  # Locally it is NULL, so the app falls back to demo mode with a "view as" switcher.
  connect_user <- session$user
  demo_mode <- demo_env == "true" || (demo_env == "auto" && is.null(connect_user))

  # The data, re-read after every change in this process and once a minute to
  # pick up changes made elsewhere. Screens only redraw when something actually
  # changed, so an idle screen is not reset every minute.
  data_now <- reactiveVal(db_read(pool))
  observe({
    db_version()
    invalidateLater(60000)
    fresh <- db_read(pool)
    if (!identical(fresh, isolate(data_now()))) data_now(fresh)
  })
  d <- reactive(data_now())

  user_id <- reactive({
    if (demo_mode) {
      if (isTruthy(input$view_as)) input$view_as else demo_default
    } else {
      connect_user
    }
  })

  me <- reactive({
    u <- d()$users[d()$users$user_id == user_id(), ]
    req(nrow(u) == 1)
    if (u$user_id %in% admin_users) u$role <- "admin"
    u
  })

  output$who <- renderUI({
    if (demo_mode) {
      u <- isolate(d())$users
      u <- u[order(u$display_name), ]
      div(class = "who", span(class = "demo-flag", "DEMO"), "Viewing as",
          tags$select(
            id = "view_as", class = "form-select form-select-sm",
            onchange = "Shiny.setInputValue('view_as', this.value)",
            lapply(seq_len(nrow(u)), function(i) {
              tags$option(value = u$user_id[i], selected = if (u$user_id[i] == isolate(user_id())) NA,
                          paste0(u$display_name[i], if (u$role[i] == "admin") " (admin)"))
            })))
    } else {
      div(class = "who", paste("Signed in as", me()$display_name))
    }
  })

  # First visit from a Connect account the app has not seen: ask for the basics.
  observe({
    if (demo_mode || is.null(connect_user)) return()
    if (connect_user %in% d()$users$user_id) return()
    o <- d()$offices[order(d()$offices$office_name), ]
    showModal(modalDialog(
      title = "Welcome. Tell us where you are based.",
      textInput("new_name", "Your name", value = connect_user),
      textInput("new_email", "Email for notifications"),
      selectInput("new_office", "Home office", stats::setNames(o$office_id, o$office_name)),
      checkboxGroupInput("new_skills", "Your skills",
                         stats::setNames(d()$skills$skill_id, d()$skills$skill_name)),
      footer = actionButton("new_save", "Save and continue", class = "btn-primary"),
      easyClose = FALSE))
  })
  observeEvent(input$new_save, {
    req(nzchar(input$new_name))
    save_user(pool, connect_user, input$new_name, input$new_email, input$new_office,
              skill_ids = if (is.null(input$new_skills)) character() else input$new_skills)
    removeModal()
    bump()
  })

  boardServer("board", d, me, pool, bump)
  requestServer("request", d, me, pool, bump)
  myServer("my", d, me, pool, bump)
  teamServer("team", d, me)
  adminServer("admin", d, me, pool, bump)
}

shinyApp(ui, server)
