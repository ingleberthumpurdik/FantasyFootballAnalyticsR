# ui_helpers.R — Reusable UI fragments used across modules

statusBadge <- function(status) {
  cls <- paste0("badge status-", tolower(gsub(" ", "-", status)))
  tags$span(class = cls, status)
}

priorityPill <- function(priority) {
  cls <- paste0("pill priority-", tolower(priority))
  tags$span(class = cls, priority)
}

deadlineLabel <- function(deadline_str) {
  if (is.na(deadline_str) || deadline_str == "") {
    return(tags$span(class = "text-muted", "No deadline"))
  }
  d <- tryCatch(as.Date(deadline_str), error = function(e) NA)
  if (is.na(d)) return(tags$span(class = "text-muted", deadline_str))

  days_left <- as.integer(d - Sys.Date())
  status    <- deadlineStatus(deadline_str)

  label <- if (days_left < 0) {
    paste0(format(d, "%b %d, %Y"), " (", abs(days_left), "d overdue)")
  } else if (days_left == 0) {
    paste0(format(d, "%b %d, %Y"), " (today)")
  } else {
    paste0(format(d, "%b %d, %Y"), " (", days_left, "d left)")
  }

  cls <- switch(status,
    overdue  = "deadline-overdue",
    critical = "deadline-critical",
    warning  = "deadline-warning",
    ok       = "deadline-ok",
    "text-muted"
  )
  tags$span(class = cls, label)
}

progressBar <- function(tasks_dt) {
  if (is.null(tasks_dt) || nrow(tasks_dt) == 0) {
    pct <- 0
  } else {
    pct <- round(100 * sum(tasks_dt$status == "Complete") / nrow(tasks_dt))
  }
  colour <- if (pct == 100) "bg-success" else if (pct > 50) "bg-primary" else "bg-warning"
  tags$div(
    class = "progress mb-2",
    style = "height: 18px;",
    tags$div(
      class = paste("progress-bar", colour),
      role  = "progressbar",
      style = paste0("width: ", pct, "%;"),
      `aria-valuenow` = pct,
      `aria-valuemin` = 0,
      `aria-valuemax` = 100,
      paste0(pct, "%")
    )
  )
}

# Render status as HTML for DT tables
statusBadgeHTML <- function(status) {
  cls <- paste0("badge status-", tolower(gsub(" ", "-", status)))
  paste0('<span class="', cls, '">', status, '</span>')
}

priorityPillHTML <- function(priority) {
  cls <- paste0("pill priority-", tolower(priority))
  paste0('<span class="', cls, '">', priority, '</span>')
}

deadlineLabelHTML <- function(deadline_str) {
  if (is.na(deadline_str) || deadline_str == "") return('<span class="text-muted">—</span>')
  d <- tryCatch(as.Date(deadline_str), error = function(e) NA)
  if (is.na(d)) return(paste0('<span class="text-muted">', deadline_str, '</span>'))

  days_left <- as.integer(d - Sys.Date())
  status    <- deadlineStatus(deadline_str)

  label <- if (days_left < 0) {
    paste0(format(d, "%b %d"), " <small>(", abs(days_left), "d over)</small>")
  } else if (days_left == 0) {
    paste0(format(d, "%b %d"), " <small>(today)</small>")
  } else {
    paste0(format(d, "%b %d"), " <small>(", days_left, "d)</small>")
  }

  cls <- switch(status,
    overdue  = "deadline-overdue",
    critical = "deadline-critical",
    warning  = "deadline-warning",
    ok       = "deadline-ok",
    "text-muted"
  )
  paste0('<span class="', cls, '">', label, '</span>')
}
