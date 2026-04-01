# project_detail_module.R — Detailed view of a single project

projectDetailUI <- function(id) {
  ns <- NS(id)
  uiOutput(ns("detail_body"))
}

projectDetailServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    tasks_rv <- reactive({
      shared$refresh_counter
      pid <- shared$selected_project_id
      req(pid)
      tasks <- readTasks()
      if (nrow(tasks) == 0) return(data.table())
      t <- tasks[project_id == pid]
      if (nrow(t) > 0) {
        t[, stage_order := as.integer(stage_order)]
        setorder(t, stage_order)
      }
      t
    })

    current_project <- reactive({
      shared$refresh_counter
      pid <- shared$selected_project_id
      req(pid)
      p <- readProjects()
      if (nrow(p) == 0) return(NULL)
      p[project_id == pid]
    })

    template_name <- reactive({
      proj <- current_project()
      req(proj)
      if (is.na(proj$template_id) || proj$template_id == "") return("None")
      tmpls <- readTemplates()
      if (nrow(tmpls) == 0) return("None")
      nm <- tmpls[template_id == proj$template_id, template_name]
      if (length(nm) == 0) "None" else nm
    })

    # ── Main body — rendered conditionally ──────────────────────────────────────
    output$detail_body <- renderUI({
      proj <- current_project()

      if (is.null(proj) || nrow(proj) == 0) {
        return(div(class = "text-center mt-5 text-muted",
          h4("No project selected"),
          p("Go to the Dashboard and click a project to view its details.")
        ))
      }

      tagList(
        # Header
        fluidRow(
          column(8,
            h2(proj$name),
            tagList(statusBadge(proj$status), " ", priorityPill(proj$priority))
          ),
          column(4, class = "text-end",
            actionButton(ns("btn_back"), "Back to Dashboard",
              class = "btn btn-outline-secondary", icon = icon("arrow-left")),
            " ",
            actionButton(ns("btn_edit_meta"), "Edit",
              class = "btn btn-outline-primary", icon = icon("pencil"))
          )
        ),

        hr(),

        fluidRow(
          # Left info panel
          column(4,
            wellPanel(
              h5("Project Info"),
              tags$dl(class = "row mb-0",
                tags$dt(class = "col-sm-5", "Owner"),
                tags$dd(class = "col-sm-7", if (proj$owner != "") proj$owner else "—"),
                tags$dt(class = "col-sm-5", "Template"),
                tags$dd(class = "col-sm-7", template_name()),
                tags$dt(class = "col-sm-5", "Start Date"),
                tags$dd(class = "col-sm-7", if (proj$start_date != "") proj$start_date else "—"),
                tags$dt(class = "col-sm-5", "Deadline"),
                tags$dd(class = "col-sm-7", deadlineLabel(proj$deadline)),
                tags$dt(class = "col-sm-5", "Created"),
                tags$dd(class = "col-sm-7",
                  tags$small(class = "text-muted", proj$created_at)),
                tags$dt(class = "col-sm-5", "Updated"),
                tags$dd(class = "col-sm-7",
                  tags$small(class = "text-muted", proj$updated_at))
              )
            ),

            if (!is.null(proj$description) && proj$description != "") {
              wellPanel(
                h5("Description"),
                p(proj$description)
              )
            },

            wellPanel(
              h5("Notes"),
              textAreaInput(ns("proj_notes"), NULL,
                value = proj$notes, rows = 4,
                placeholder = "Add notes…"),
              actionButton(ns("btn_save_notes"), "Save Notes",
                class = "btn btn-sm btn-secondary")
            )
          ),

          # Right task panel
          column(8,
            h5("Workflow Progress"),
            uiOutput(ns("progress_bar_ui")),
            br(),
            fluidRow(
              column(12,
                actionButton(ns("btn_add_task"), "Add Task",
                  class = "btn btn-sm btn-outline-primary mb-2",
                  icon  = icon("plus")),
                DT::dataTableOutput(ns("tbl_tasks"))
              )
            )
          )
        )
      )
    })

    output$progress_bar_ui <- renderUI({
      progressBar(tasks_rv())
    })

    # ── Tasks table ──────────────────────────────────────────────────────────────
    output$tbl_tasks <- DT::renderDataTable({
      t <- tasks_rv()
      if (nrow(t) == 0) {
        return(DT::datatable(
          data.frame(Message = "No tasks. Add tasks or apply a workflow template."),
          options = list(dom = "t"), rownames = FALSE
        ))
      }

      display <- data.frame(
        "#"          = t$stage_order,
        Stage        = t$stage_name,
        Status       = sapply(t$status, statusBadgeHTML),
        Assignee     = t$assignee,
        "Due Date"   = t$due_date,
        "Completed"  = t$completed_date,
        stringsAsFactors = FALSE,
        check.names  = FALSE
      )

      DT::datatable(
        display,
        rownames  = FALSE,
        escape    = FALSE,
        selection = "single",
        options   = list(
          dom        = "tip",
          pageLength = 20,
          columnDefs = list(
            list(className = "dt-center", targets = c(0, 2))
          )
        )
      )
    })

    # ── Edit selected task ────────────────────────────────────────────────────────
    observeEvent(input$tbl_tasks_rows_selected, {
      idx <- input$tbl_tasks_rows_selected
      t   <- tasks_rv()
      if (length(idx) == 0 || nrow(t) < idx) return()
      task <- t[idx]
      showTaskModal(task)
    })

    showTaskModal <- function(task = NULL) {
      is_new <- is.null(task)

      showModal(modalDialog(
        title  = if (is_new) "Add Task" else paste("Edit Task:", task$stage_name),
        size   = "m",
        tagList(
          fluidRow(
            column(8, textInput(ns("task_name"), "Stage / Task Name *",
              value = if (!is_new) task$stage_name else "")),
            column(4, numericInput(ns("task_order"), "Order",
              value = if (!is_new) as.integer(task$stage_order) else {
                t <- tasks_rv(); if (nrow(t) > 0) max(as.integer(t$stage_order)) + 1L else 1L
              }, min = 1))
          ),
          fluidRow(
            column(6, selectInput(ns("task_status"), "Status",
              choices  = TASK_STATUS_LEVELS,
              selected = if (!is_new) task$status else "Not Started")),
            column(6, textInput(ns("task_assignee"), "Assignee",
              value = if (!is_new) task$assignee else ""))
          ),
          fluidRow(
            column(6, dateInput(ns("task_due_date"), "Due Date",
              value = if (!is_new && task$due_date != "") task$due_date else NA)),
            column(6, dateInput(ns("task_completed_date"), "Completed Date",
              value = if (!is_new && task$completed_date != "") task$completed_date else NA))
          ),
          textAreaInput(ns("task_notes"), "Notes", rows = 2,
            value = if (!is_new) task$notes else ""),
          textOutput(ns("task_form_error"))
        ),
        footer = tagList(
          modalButton("Cancel"),
          if (!is_new) {
            actionButton(ns("btn_delete_task"), "Delete Task",
              class = "btn btn-danger me-auto",
              `data-task-id` = task$task_id)
          },
          actionButton(ns("btn_save_task"), "Save",
            class = "btn btn-primary",
            `data-task-id` = if (!is_new) task$task_id else "")
        )
      ))

      # Store task id for save/delete handlers
      if (!is_new) {
        session$userData$editing_task_id <- task$task_id
      } else {
        session$userData$editing_task_id <- NULL
      }
    }

    observeEvent(input$btn_add_task, {
      showTaskModal(NULL)
    })

    output$task_form_error <- renderText({ "" })

    observeEvent(input$btn_save_task, {
      if (is.null(input$task_name) || trimws(input$task_name) == "") {
        output$task_form_error <- renderText("Task name is required.")
        return()
      }

      existing_id <- session$userData$editing_task_id
      is_new      <- is.null(existing_id)
      now         <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

      # Auto-set completed_date when status is Complete
      comp_date <- if (input$task_status == "Complete") {
        if (!is_new) {
          t   <- tasks_rv()
          existing <- t[task_id == existing_id]
          if (nrow(existing) > 0 && existing$completed_date != "") {
            existing$completed_date
          } else {
            as.character(Sys.Date())
          }
        } else {
          as.character(Sys.Date())
        }
      } else {
        ""
      }

      row <- list(
        task_id        = if (is_new) generateId("task") else existing_id,
        project_id     = shared$selected_project_id,
        stage_order    = as.integer(input$task_order),
        stage_name     = trimws(input$task_name),
        status         = input$task_status,
        assignee       = trimws(input$task_assignee),
        due_date       = tryCatch(as.character(input$task_due_date), error = function(e) ""),
        completed_date = comp_date,
        notes          = trimws(input$task_notes)
      )

      upsertTask(row)
      shared$refresh_counter <- shared$refresh_counter + 1L
      removeModal()
    })

    observeEvent(input$btn_delete_task, {
      tid <- session$userData$editing_task_id
      req(tid)
      removeModal()
      showModal(modalDialog(
        title = "Confirm Delete",
        "Delete this task? This cannot be undone.",
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("btn_confirm_delete_task"), "Delete",
            class = "btn btn-danger")
        )
      ))
      session$userData$deleting_task_id <- tid
    })

    observeEvent(input$btn_confirm_delete_task, {
      tid <- session$userData$deleting_task_id
      req(tid)
      deleteTask(tid)
      shared$refresh_counter <- shared$refresh_counter + 1L
      removeModal()
    })

    # ── Save notes ───────────────────────────────────────────────────────────────
    observeEvent(input$btn_save_notes, {
      proj <- current_project()
      req(proj)
      row        <- as.list(proj)
      row$notes  <- trimws(input$proj_notes)
      upsertProject(row)
      shared$refresh_counter <- shared$refresh_counter + 1L
      showNotification("Notes saved.", type = "message", duration = 2)
    })

    # ── Navigation ───────────────────────────────────────────────────────────────
    observeEvent(input$btn_back, {
      shared$selected_project_id <- NULL
    })

    observeEvent(input$btn_edit_meta, {
      proj <- current_project()
      req(proj)
      shared$edit_project_id <- proj$project_id
    })
  })
}
