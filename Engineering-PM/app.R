# app.R — Engineering Project Manager
# Run with: shiny::runApp("Engineering-PM")

source("global.R")

# ── UI ─────────────────────────────────────────────────────────────────────────
ui <- fluidPage(
  title = "Engineering Project Manager",

  # Head: stylesheet + Bootstrap 5 compat classes
  tags$head(
    tags$link(rel = "stylesheet", href = "custom.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),

  # Top navbar
  navbarPage(
    title = tags$span(
      tags$strong("Engineering PM")
    ),
    id    = "main_nav",
    fluid = TRUE,

    tabPanel(
      title = "Dashboard",
      value = "tab_dashboard",
      icon  = icon("table-columns"),
      div(class = "container-fluid mt-3",
        dashboardUI("dash")
      )
    ),

    tabPanel(
      title = "Project Detail",
      value = "tab_detail",
      icon  = icon("diagram-project"),
      div(class = "container-fluid mt-3",
        projectDetailUI("detail")
      )
    ),

    tabPanel(
      title = uiOutput("alerts_nav_label"),
      value = "tab_alerts",
      icon  = icon("bell"),
      div(class = "container-fluid mt-3",
        alertsUI("alerts")
      )
    ),

    tabPanel(
      title = "Templates",
      value = "tab_templates",
      icon  = icon("file-lines"),
      div(class = "container-fluid mt-3",
        templateEditorUI("tmpl")
      )
    )
  )
)

# ── Server ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # Shared state across all modules
  shared <- reactiveValues(
    selected_project_id = NULL,
    edit_project_id     = NULL,
    refresh_counter     = 0L
  )

  # Initialise modules
  dashboardServer("dash",   shared)
  projectDetailServer("detail", shared)
  alertsServer("alerts",    shared)
  templateEditorServer("tmpl")

  # Navigate to detail tab when a project is selected
  observeEvent(shared$selected_project_id, {
    req(shared$selected_project_id)
    updateNavbarPage(session, "main_nav", selected = "tab_detail")
  })

  # Navigate back to dashboard when project is deselected
  observeEvent(shared$selected_project_id, {
    if (is.null(shared$selected_project_id)) {
      updateNavbarPage(session, "main_nav", selected = "tab_dashboard")
    }
  }, ignoreNULL = FALSE)

  # Alerts nav badge
  alert_count_rv <- reactive({
    shared$refresh_counter
    proj <- readProjects()
    if (nrow(proj) == 0) return(0L)
    active <- proj[!status %in% c("Complete", "Cancelled")]
    if (nrow(active) == 0) return(0L)
    statuses <- sapply(active$deadline, deadlineStatus)
    sum(statuses %in% c("overdue", "critical", "warning"))
  })

  output$alerts_nav_label <- renderUI({
    n <- alert_count_rv()
    if (n > 0) {
      tagList("Alerts ", tags$span(class = "badge bg-danger", n))
    } else {
      "Alerts"
    }
  })
}

shinyApp(ui, server)
