# dashboard_module.R — Project list dashboard with summary stats and CRUD

dashboardUI <- function(id) {
  ns <- NS(id)
  tagList(
    # ── Stat boxes ──────────────────────────────────────────────────────────────
    fluidRow(
      column(3,
        div(class = "stat-card stat-total",
          div(class = "stat-number", textOutput(ns("stat_total"))),
          div(class = "stat-label", "Total Projects")
        )
      ),
      column(3,
        div(class = "stat-card stat-active",
          div(class = "stat-number", textOutput(ns("stat_active"))),
          div(class = "stat-label", "In Progress")
        )
      ),
      column(3,
        div(class = "stat-card stat-overdue",
          div(class = "stat-number", textOutput(ns("stat_overdue"))),
          div(class = "stat-label", "Overdue")
        )
      ),
      column(3,
        div(class = "stat-card stat-week",
          div(class = "stat-number", textOutput(ns("stat_week"))),
          div(class = "stat-label", "Due This Week")
        )
      )
    ),

    hr(),

    # ── Controls ────────────────────────────────────────────────────────────────
    fluidRow(
      column(3,
        selectInput(ns("filter_status"), "Status",
          choices  = c("All", STATUS_LEVELS),
          selected = "All", multiple = FALSE)
      ),
      column(3,
        selectInput(ns("filter_priority"), "Priority",
          choices  = c("All", PRIORITY_LEVELS),
          selected = "All", multiple = FALSE)
      ),
      column(3,
        textInput(ns("search_name"), "Search", placeholder = "Filter by name…")
      ),
      column(3,
        br(),
        actionButton(ns("btn_new_project"), "New Project",
          class = "btn btn-primary", icon = icon("plus"))
      )
    ),

    # ── Projects table ───────────────────────────────────────────────────────────
    fluidRow(
      column(12,
        DT::dataTableOutput(ns("tbl_projects"))
      )
    ),

    # ── Confirm delete modal placeholder ────────────────────────────────────────
    uiOutput(ns("delete_confirm_ui"))
  )
}

dashboardServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Reactive data ────────────────────────────────────────────────────────────
    projects_rv <- reactive({
      shared$refresh_counter  # declare dependency
      readProjects()
    })

    tasks_rv <- reactive({
      shared$refresh_counter
      readTasks()
    })

    templates_rv <- reactive({
      shared$refresh_counter
      readTemplates()
    })

    # Projects enriched with progress % and template name
    enriched_projects <- reactive({
      proj <- projects_rv()
      if (nrow(proj) == 0) return(proj)

      tasks  <- tasks_rv()
      tmpls  <- templates_rv()

      prog <- if (nrow(tasks) > 0) {
        tasks[, .(progress = round(100 * sum(status == "Complete") / .N)),
              by = project_id]
      } else {
        data.table(project_id = character(), progress = integer())
      }

      proj <- merge(proj, prog, by = "project_id", all.x = TRUE)
      proj[is.na(progress), progress := 0L]

      tmpl_map <- if (nrow(tmpls) > 0) {
        tmpls[, .(template_id, template_name)]
      } else {
        data.table(template_id = character(), template_name = character())
      }
      proj <- merge(proj, tmpl_map, by = "template_id", all.x = TRUE)
      proj[is.na(template_name), template_name := "—"]

      proj[, deadline_status := sapply(deadline, deadlineStatus)]
      proj
    })

    filtered_projects <- reactive({
      proj <- enriched_projects()
      if (nrow(proj) == 0) return(proj)

      if (input$filter_status != "All") {
        proj <- proj[status == input$filter_status]
      }
      if (input$filter_priority != "All") {
        proj <- proj[priority == input$filter_priority]
      }
      if (nchar(trimws(input$search_name)) > 0) {
        q <- tolower(trimws(input$search_name))
        proj <- proj[grepl(q, tolower(name))]
      }
      proj
    })

    # ── Stat boxes ───────────────────────────────────────────────────────────────
    output$stat_total   <- renderText(nrow(projects_rv()))
    output$stat_active  <- renderText({
      p <- projects_rv()
      if (nrow(p) == 0) return("0")
      sum(p$status == "In Progress")
    })
    output$stat_overdue <- renderText({
      p <- enriched_projects()
      if (nrow(p) == 0) return("0")
      sum(p$deadline_status == "overdue" & !p$status %in% c("Complete", "Cancelled"))
    })
    output$stat_week <- renderText({
      p <- enriched_projects()
      if (nrow(p) == 0) return("0")
      sum(p$deadline_status %in% c("warning", "critical") &
            !p$status %in% c("Complete", "Cancelled"))
    })

    # ── Projects DT ─────────────────────────────────────────────────────────────
    output$tbl_projects <- DT::renderDataTable({
      proj <- filtered_projects()
      if (nrow(proj) == 0) {
        return(DT::datatable(
          data.frame(Message = "No projects found. Click 'New Project' to get started."),
          options = list(dom = "t"), rownames = FALSE
        ))
      }

      display <- data.frame(
        Name      = proj$name,
        Status    = sapply(proj$status,   statusBadgeHTML),
        Priority  = sapply(proj$priority, priorityPillHTML),
        Owner     = proj$owner,
        Deadline  = sapply(proj$deadline, deadlineLabelHTML),
        Progress  = paste0(proj$progress, "%"),
        Template  = proj$template_name,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        rownames  = FALSE,
        escape    = FALSE,
        selection = "single",
        options   = list(
          dom        = "tip",
          pageLength = 15,
          order      = list(list(4, "asc")),
          columnDefs = list(list(className = "dt-center", targets = c(1, 2, 5)))
        )
      )
    })

    # Row click → navigate to detail
    observeEvent(input$tbl_projects_rows_selected, {
      idx  <- input$tbl_projects_rows_selected
      proj <- filtered_projects()
      if (length(idx) > 0 && nrow(proj) >= idx) {
        shared$selected_project_id <- proj$project_id[idx]
      }
    })

    # ── New / Edit project modal ─────────────────────────────────────────────────
    editing_project_id <- reactiveVal(NULL)

    showProjectModal <- function(project_id = NULL) {
      editing_project_id(project_id)

      proj <- if (!is.null(project_id)) {
        p <- projects_rv()
        p[project_id == ..project_id]
      } else NULL

      tmpls <- readTemplates()
      tmpl_choices <- setNames(tmpls$template_id, tmpls$template_name)
      tmpl_choices <- c("None" = "", tmpl_choices)

      showModal(modalDialog(
        title = if (is.null(project_id)) "New Project" else "Edit Project",
        size  = "l",
        tagList(
          fluidRow(
            column(6, textInput(ns("proj_name"), "Project Name *",
              value = if (!is.null(proj)) proj$name else "")),
            column(6, textInput(ns("proj_owner"), "Owner",
              value = if (!is.null(proj)) proj$owner else ""))
          ),
          textAreaInput(ns("proj_desc"), "Description", rows = 3,
            value = if (!is.null(proj)) proj$description else ""),
          fluidRow(
            column(4, selectInput(ns("proj_status"), "Status",
              choices  = STATUS_LEVELS,
              selected = if (!is.null(proj)) proj$status else "Planning")),
            column(4, selectInput(ns("proj_priority"), "Priority",
              choices  = PRIORITY_LEVELS,
              selected = if (!is.null(proj)) proj$priority else "Medium")),
            column(4, selectInput(ns("proj_template"), "Workflow Template",
              choices  = tmpl_choices,
              selected = if (!is.null(proj)) proj$template_id else ""))
          ),
          fluidRow(
            column(6, dateInput(ns("proj_start_date"), "Start Date",
              value = if (!is.null(proj) && proj$start_date != "") proj$start_date else Sys.Date())),
            column(6, dateInput(ns("proj_deadline"), "Deadline",
              value = if (!is.null(proj) && proj$deadline != "") proj$deadline else NA))
          ),
          textAreaInput(ns("proj_notes"), "Notes", rows = 2,
            value = if (!is.null(proj)) proj$notes else ""),
          textOutput(ns("form_error"))
        ),
        footer = tagList(
          modalButton("Cancel"),
          if (!is.null(project_id)) {
            actionButton(ns("btn_delete_project"), "Delete",
              class = "btn btn-danger me-auto")
          },
          actionButton(ns("btn_save_project"), "Save Project",
            class = "btn btn-primary")
        )
      ))
    }

    observeEvent(input$btn_new_project, {
      showProjectModal(NULL)
    })

    output$form_error <- renderText({ "" })

    observeEvent(input$btn_save_project, {
      result <- validateProjectInput(
        name       = input$proj_name,
        start_date = as.character(input$proj_start_date),
        deadline   = as.character(input$proj_deadline),
        status     = input$proj_status,
        priority   = input$proj_priority
      )

      if (!result$valid) {
        output$form_error <- renderText(result$message)
        return()
      }

      pid         <- editing_project_id()
      is_new      <- is.null(pid)
      now         <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      selected_tmpl <- input$proj_template

      row <- list(
        project_id  = if (is_new) generateId("proj") else pid,
        name        = trimws(input$proj_name),
        description = trimws(input$proj_desc),
        status      = input$proj_status,
        priority    = input$proj_priority,
        owner       = trimws(input$proj_owner),
        template_id = selected_tmpl,
        start_date  = as.character(input$proj_start_date),
        deadline    = as.character(input$proj_deadline),
        created_at  = if (is_new) now else {
          p <- projects_rv(); p[project_id == pid, created_at]
        },
        updated_at  = now,
        notes       = trimws(input$proj_notes)
      )

      upsertProject(row)

      # When creating a new project from a template, generate tasks
      if (is_new && nchar(selected_tmpl) > 0) {
        makeTasksFromTemplate(row$project_id, selected_tmpl)
      }

      shared$refresh_counter <- shared$refresh_counter + 1L
      removeModal()
    })

    # Edit button in detail view (triggered via shared)
    observeEvent(shared$edit_project_id, {
      req(shared$edit_project_id)
      showProjectModal(shared$edit_project_id)
      shared$edit_project_id <- NULL
    })

    # Delete from modal
    observeEvent(input$btn_delete_project, {
      pid <- editing_project_id()
      req(pid)
      removeModal()
      showModal(modalDialog(
        title = "Confirm Delete",
        "Are you sure you want to delete this project and all its tasks? This cannot be undone.",
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("btn_confirm_delete"), "Delete",
            class = "btn btn-danger")
        )
      ))
    })

    observeEvent(input$btn_confirm_delete, {
      pid <- editing_project_id()
      req(pid)
      deleteProject(pid)
      if (!is.null(shared$selected_project_id) &&
            shared$selected_project_id == pid) {
        shared$selected_project_id <- NULL
      }
      shared$refresh_counter <- shared$refresh_counter + 1L
      removeModal()
    })
  })
}
