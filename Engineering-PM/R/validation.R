# validation.R — Pure validation functions
# Return list(valid = TRUE/FALSE, message = "...")

validateProjectInput <- function(name, start_date, deadline, status, priority) {
  if (is.null(name) || trimws(name) == "") {
    return(list(valid = FALSE, message = "Project name is required."))
  }

  if (!is.null(start_date) && start_date != "") {
    sd <- tryCatch(as.Date(start_date), error = function(e) NA)
    if (is.na(sd)) return(list(valid = FALSE, message = "Invalid start date."))
  }

  if (!is.null(deadline) && deadline != "") {
    dd <- tryCatch(as.Date(deadline), error = function(e) NA)
    if (is.na(dd)) return(list(valid = FALSE, message = "Invalid deadline."))

    if (!is.null(start_date) && start_date != "") {
      sd <- as.Date(start_date)
      if (dd < sd) return(list(valid = FALSE, message = "Deadline must be on or after start date."))
    }
  }

  if (!status %in% STATUS_LEVELS) {
    return(list(valid = FALSE, message = paste("Invalid status:", status)))
  }

  if (!priority %in% PRIORITY_LEVELS) {
    return(list(valid = FALSE, message = paste("Invalid priority:", priority)))
  }

  list(valid = TRUE, message = "")
}

validateTemplateInput <- function(template_name, stages_list) {
  if (is.null(template_name) || trimws(template_name) == "") {
    return(list(valid = FALSE, message = "Template name is required."))
  }

  if (length(stages_list) == 0) {
    return(list(valid = FALSE, message = "At least one stage is required."))
  }

  stage_names <- sapply(stages_list, function(s) trimws(s$stage_name))
  if (any(stage_names == "")) {
    return(list(valid = FALSE, message = "All stages must have a name."))
  }

  if (length(unique(stage_names)) != length(stage_names)) {
    return(list(valid = FALSE, message = "Stage names must be unique."))
  }

  list(valid = TRUE, message = "")
}

validateDateField <- function(date_str) {
  if (is.null(date_str) || date_str == "") return(NULL)
  d <- tryCatch(as.Date(date_str), error = function(e) NA)
  if (is.na(d)) return("Invalid date format. Use YYYY-MM-DD.")
  NULL
}
