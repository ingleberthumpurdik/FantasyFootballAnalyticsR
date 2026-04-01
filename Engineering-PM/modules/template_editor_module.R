# template_editor_module.R — CRUD for workflow templates and their stages

templateEditorUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      # Left: template list
      column(4,
        wellPanel(
          h5("Workflow Templates"),
          actionButton(ns("btn_new_template"), "New Template",
            class = "btn btn-sm btn-primary mb-2", icon = icon("plus")),
          actionButton(ns("btn_delete_template"), "Delete Selected",
            class = "btn btn-sm btn-danger mb-2"),
          DT::dataTableOutput(ns("tbl_templates"))
        )
      ),

      # Right: stage editor
      column(8,
        uiOutput(ns("stage_editor_ui"))
      )
    )
  )
}

templateEditorServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    templates_rv <- reactiveVal(readTemplates())
    selected_tmpl_id <- reactiveVal(NULL)

    # Stages for the currently selected template (held in memory until saved)
    stages_working <- reactiveVal(data.table())

    refresh_templates <- function() {
      templates_rv(readTemplates())
    }

    # ── Templates table ──────────────────────────────────────────────────────────
    output$tbl_templates <- DT::renderDataTable({
      tmpls <- templates_rv()
      if (nrow(tmpls) == 0) {
        return(DT::datatable(
          data.frame(Message = "No templates."),
          options = list(dom = "t"), rownames = FALSE
        ))
      }

      # Count stages per template
      stages <- readTemplateStages()
      stage_counts <- if (nrow(stages) > 0) {
        stages[, .(stage_count = .N), by = template_id]
      } else {
        data.table(template_id = character(), stage_count = integer())
      }

      display_dt <- merge(tmpls, stage_counts, by = "template_id", all.x = TRUE)
      display_dt[is.na(stage_count), stage_count := 0L]

      display <- data.frame(
        Name   = display_dt$template_name,
        Stages = display_dt$stage_count,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display,
        rownames  = FALSE,
        selection = "single",
        options   = list(dom = "tip", pageLength = 10)
      )
    })

    observeEvent(input$tbl_templates_rows_selected, {
      idx   <- input$tbl_templates_rows_selected
      tmpls <- templates_rv()
      if (length(idx) == 0 || nrow(tmpls) < idx) {
        selected_tmpl_id(NULL)
        stages_working(data.table())
        return()
      }
      tid <- tmpls$template_id[idx]
      selected_tmpl_id(tid)
      stages <- readTemplateStages()
      t_stages <- if (nrow(stages) > 0) {
        s <- stages[template_id == tid]
        s[, stage_order := as.integer(stage_order)]
        setorder(s, stage_order)
        s
      } else data.table()
      stages_working(t_stages)
    })

    # ── Stage editor (right panel) ───────────────────────────────────────────────
    output$stage_editor_ui <- renderUI({
      tid <- selected_tmpl_id()
      if (is.null(tid)) {
        return(div(class = "text-muted mt-4 text-center",
          p("Select a template on the left to edit its stages.")))
      }

      tmpls <- templates_rv()
      tmpl  <- tmpls[template_id == tid]
      if (nrow(tmpl) == 0) return(NULL)

      stages <- stages_working()

      tagList(
        wellPanel(
          fluidRow(
            column(8,
              h5(paste("Editing:", tmpl$template_name)),
              tags$small(class = "text-muted", tmpl$description)
            ),
            column(4, class = "text-end",
              actionButton(ns("btn_edit_tmpl_meta"), "Edit Name/Desc",
                class = "btn btn-sm btn-outline-secondary")
            )
          ),
          hr(),
          h6("Stages"),
          if (nrow(stages) == 0) {
            p(class = "text-muted", "No stages yet. Add one below.")
          } else {
            tags$table(class = "table table-sm table-bordered",
              tags$thead(
                tags$tr(
                  tags$th("#", style = "width:40px"),
                  tags$th("Stage Name"),
                  tags$th("Duration (days)", style = "width:130px"),
                  tags$th("Actions", style = "width:100px")
                )
              ),
              tags$tbody(
                lapply(seq_len(nrow(stages)), function(i) {
                  s <- stages[i]
                  tags$tr(
                    tags$td(s$stage_order),
                    tags$td(textInput(ns(paste0("sname_", i)), NULL,
                      value = s$stage_name, placeholder = "Stage name")),
                    tags$td(numericInput(ns(paste0("sdur_", i)), NULL,
                      value = as.integer(s$default_duration_days),
                      min = 0, max = 365)),
                    tags$td(
                      actionButton(ns(paste0("smove_up_", i)), "",
                        icon = icon("arrow-up"),
                        class = "btn btn-xs btn-outline-secondary",
                        style = "padding:2px 6px;"),
                      actionButton(ns(paste0("smove_dn_", i)), "",
                        icon = icon("arrow-down"),
                        class = "btn btn-xs btn-outline-secondary",
                        style = "padding:2px 6px;"),
                      actionButton(ns(paste0("sdel_", i)), "",
                        icon = icon("trash"),
                        class = "btn btn-xs btn-outline-danger",
                        style = "padding:2px 6px;")
                    )
                  )
                })
              )
            )
          },
          fluidRow(
            column(12,
              actionButton(ns("btn_add_stage"), "Add Stage",
                class = "btn btn-sm btn-outline-primary", icon = icon("plus")),
              " ",
              actionButton(ns("btn_save_template"), "Save Template",
                class = "btn btn-sm btn-success", icon = icon("save"))
            )
          ),
          br(),
          textOutput(ns("tmpl_form_error"))
        )
      )
    })

    # Register observers for stage row buttons dynamically
    observe({
      stages <- stages_working()
      n <- nrow(stages)
      if (n == 0) return()

      lapply(seq_len(n), function(i) {
        # Move up
        observeEvent(input[[paste0("smove_up_", i)]], {
          s <- stages_working()
          if (i <= 1) return()
          s[i,   stage_order := as.integer(i - 1)]
          s[i-1, stage_order := as.integer(i)]
          setorder(s, stage_order)
          stages_working(s)
        }, ignoreInit = TRUE)

        # Move down
        observeEvent(input[[paste0("smove_dn_", i)]], {
          s <- stages_working()
          if (i >= nrow(s)) return()
          s[i,   stage_order := as.integer(i + 1)]
          s[i+1, stage_order := as.integer(i)]
          setorder(s, stage_order)
          stages_working(s)
        }, ignoreInit = TRUE)

        # Delete stage row
        observeEvent(input[[paste0("sdel_", i)]], {
          s <- stages_working()
          s <- s[-i]
          s[, stage_order := seq_len(.N)]
          stages_working(s)
        }, ignoreInit = TRUE)
      })
    })

    # Add a blank stage row
    observeEvent(input$btn_add_stage, {
      s <- stages_working()
      new_row <- data.table(
        stage_id              = generateId("stg"),
        template_id           = selected_tmpl_id(),
        stage_order           = as.integer(nrow(s) + 1L),
        stage_name            = "",
        default_duration_days = as.integer(3),
        description           = ""
      )
      stages_working(rbindlist(list(s, new_row), fill = TRUE))
    })

    # Save template (collect current input values from the rendered fields)
    output$tmpl_form_error <- renderText({ "" })

    observeEvent(input$btn_save_template, {
      tid    <- selected_tmpl_id()
      req(tid)
      stages <- stages_working()
      n      <- nrow(stages)

      # Collect current values from inputs
      updated_stages <- copy(stages)
      for (i in seq_len(n)) {
        nm  <- input[[paste0("sname_", i)]]
        dur <- input[[paste0("sdur_", i)]]
        if (!is.null(nm)) updated_stages[i, stage_name := nm]
        if (!is.null(dur)) updated_stages[i, default_duration_days := as.integer(dur)]
      }

      # Validate
      stage_list <- lapply(seq_len(nrow(updated_stages)), function(i) {
        list(stage_name = updated_stages$stage_name[i])
      })
      tmpls    <- templates_rv()
      tmpl_row <- tmpls[template_id == tid]
      vr <- validateTemplateInput(tmpl_row$template_name, stage_list)
      if (!vr$valid) {
        output$tmpl_form_error <- renderText(vr$message)
        return()
      }

      updated_stages[, template_id := tid]
      upsertTemplateStages(updated_stages)
      stages_working(updated_stages)
      showNotification("Template saved.", type = "message", duration = 2)
    })

    # ── New template modal ────────────────────────────────────────────────────────
    observeEvent(input$btn_new_template, {
      showModal(modalDialog(
        title = "New Workflow Template",
        textInput(ns("new_tmpl_name"), "Template Name *"),
        textAreaInput(ns("new_tmpl_desc"), "Description", rows = 2),
        textOutput(ns("new_tmpl_error")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("btn_create_template"), "Create",
            class = "btn btn-primary")
        )
      ))
    })

    output$new_tmpl_error <- renderText({ "" })

    observeEvent(input$btn_create_template, {
      nm <- trimws(input$new_tmpl_name)
      if (nm == "") {
        output$new_tmpl_error <- renderText("Template name is required.")
        return()
      }
      now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      row <- list(
        template_id   = generateId("tmpl"),
        template_name = nm,
        description   = trimws(input$new_tmpl_desc),
        created_at    = now
      )
      upsertTemplate(row)
      refresh_templates()
      removeModal()
    })

    # ── Edit template metadata ────────────────────────────────────────────────────
    observeEvent(input$btn_edit_tmpl_meta, {
      tid   <- selected_tmpl_id()
      req(tid)
      tmpls <- templates_rv()
      tmpl  <- tmpls[template_id == tid]
      showModal(modalDialog(
        title = "Edit Template",
        textInput(ns("edit_tmpl_name"), "Template Name *",
          value = tmpl$template_name),
        textAreaInput(ns("edit_tmpl_desc"), "Description", rows = 2,
          value = tmpl$description),
        textOutput(ns("edit_tmpl_error")),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("btn_save_tmpl_meta"), "Save",
            class = "btn btn-primary")
        )
      ))
    })

    output$edit_tmpl_error <- renderText({ "" })

    observeEvent(input$btn_save_tmpl_meta, {
      nm <- trimws(input$edit_tmpl_name)
      if (nm == "") {
        output$edit_tmpl_error <- renderText("Template name is required.")
        return()
      }
      tid   <- selected_tmpl_id()
      tmpls <- templates_rv()
      tmpl  <- tmpls[template_id == tid]
      row <- list(
        template_id   = tid,
        template_name = nm,
        description   = trimws(input$edit_tmpl_desc),
        created_at    = tmpl$created_at
      )
      upsertTemplate(row)
      refresh_templates()
      removeModal()
    })

    # ── Delete template ───────────────────────────────────────────────────────────
    observeEvent(input$btn_delete_template, {
      tid <- selected_tmpl_id()
      if (is.null(tid)) {
        showNotification("Select a template first.", type = "warning")
        return()
      }
      tmpls <- templates_rv()
      tmpl  <- tmpls[template_id == tid]
      showModal(modalDialog(
        title = "Confirm Delete",
        paste0("Delete template '", tmpl$template_name, "'? ",
               "This will remove all its stages. Projects using this template are not affected."),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("btn_confirm_delete_tmpl"), "Delete",
            class = "btn btn-danger")
        )
      ))
    })

    observeEvent(input$btn_confirm_delete_tmpl, {
      tid <- selected_tmpl_id()
      req(tid)
      deleteTemplate(tid)
      selected_tmpl_id(NULL)
      stages_working(data.table())
      refresh_templates()
      removeModal()
    })
  })
}
