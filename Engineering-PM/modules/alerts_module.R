# alerts_module.R — Deadline alerts view

alertsUI <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("alert_banner")),
    br(),
    fluidRow(
      column(12,
        uiOutput(ns("alerts_content"))
      )
    )
  )
}

alertsServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    alert_data <- reactive({
      shared$refresh_counter
      proj <- readProjects()
      if (nrow(proj) == 0) return(data.table())

      # Exclude completed / cancelled
      active <- proj[!status %in% c("Complete", "Cancelled")]
      if (nrow(active) == 0) return(data.table())

      active[, deadline_status := sapply(deadline, deadlineStatus)]
      active[, days_remaining  := sapply(deadline, function(d) {
        if (is.na(d) || d == "") return(NA_integer_)
        as.integer(as.Date(d) - Sys.Date())
      })]

      alerts <- active[deadline_status %in% c("overdue", "critical", "warning")]
      if (nrow(alerts) == 0) return(data.table())

      # Sort: overdue first, then by days_remaining ascending
      alerts[, severity_order := fcase(
        deadline_status == "overdue",   1L,
        deadline_status == "critical",  2L,
        deadline_status == "warning",   3L,
        default = 4L
      )]
      setorder(alerts, severity_order, days_remaining)
      alerts
    })

    # Expose count for navbar badge
    alert_count <- reactive({
      nrow(alert_data())
    })

    output$alerts_count_text <- renderText({
      n <- alert_count()
      if (n == 0) "" else as.character(n)
    })

    # Banner summary
    output$alert_banner <- renderUI({
      alerts <- alert_data()
      n_total    <- nrow(alerts)

      if (n_total == 0) {
        return(
          div(class = "alert alert-success d-flex align-items-center",
            icon("circle-check"), " ",
            strong(" All clear!"), " No projects have upcoming or overdue deadlines."
          )
        )
      }

      n_overdue  <- sum(alerts$deadline_status == "overdue")
      n_critical <- sum(alerts$deadline_status == "critical")
      n_warning  <- sum(alerts$deadline_status == "warning")

      parts <- c(
        if (n_overdue  > 0) paste0("<strong>", n_overdue,  " overdue</strong>"),
        if (n_critical > 0) paste0("<strong>", n_critical, " due within ", ALERT_DAYS_CRITICAL, " days</strong>"),
        if (n_warning  > 0) paste0(n_warning, " due within ", ALERT_DAYS_WARNING, " days")
      )
      summary_txt <- paste(parts, collapse = ", ")

      div(class = "alert alert-danger",
        HTML(paste0(icon("triangle-exclamation"), " ", summary_txt,
                    " — review the projects below."))
      )
    })

    # Alerts table or empty state
    output$alerts_content <- renderUI({
      alerts <- alert_data()
      if (nrow(alerts) == 0) return(NULL)

      DT::dataTableOutput(ns("tbl_alerts"))
    })

    output$tbl_alerts <- DT::renderDataTable({
      alerts <- alert_data()
      req(nrow(alerts) > 0)

      severity_icon <- function(s) {
        switch(s,
          overdue  = '<span class="deadline-overdue">&#9679; Overdue</span>',
          critical = '<span class="deadline-critical">&#9650; Critical</span>',
          warning  = '<span class="deadline-warning">&#9651; Warning</span>',
          ""
        )
      }

      days_label <- function(days) {
        if (is.na(days)) return("—")
        if (days < 0) paste0(abs(days), "d overdue")
        else if (days == 0) "Due today"
        else paste0(days, "d remaining")
      }

      display <- data.frame(
        Severity = sapply(alerts$deadline_status, severity_icon),
        Project  = alerts$name,
        Deadline = sapply(alerts$deadline, deadlineLabelHTML),
        Timeline = sapply(alerts$days_remaining, days_label),
        Status   = sapply(alerts$status,   statusBadgeHTML),
        Priority = sapply(alerts$priority, priorityPillHTML),
        Owner    = alerts$owner,
        stringsAsFactors = FALSE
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
            list(className = "dt-center", targets = c(0, 4, 5))
          )
        )
      )
    })

    # Row click → navigate to project detail
    observeEvent(input$tbl_alerts_rows_selected, {
      idx    <- input$tbl_alerts_rows_selected
      alerts <- alert_data()
      if (length(idx) > 0 && nrow(alerts) >= idx) {
        shared$selected_project_id <- alerts$project_id[idx]
      }
    })
  })
}
