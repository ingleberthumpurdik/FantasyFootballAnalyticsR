# data_helpers.R — All CSV read/write and data operations
# No Shiny code here; pure R functions returning data.table

library(data.table)

# DATA_DIR is expected to be set in global.R before this file is sourced.
# Fall back to getwd()/data if not set.
if (!exists("DATA_DIR")) DATA_DIR <- file.path(getwd(), "data")

# Path helpers (functions so they always reflect the current DATA_DIR)
.pth <- function(name) file.path(DATA_DIR, name)

# ─── ID generation ─────────────────────────────────────────────────────────────

generateId <- function(prefix = "id") {
  paste0(prefix, "_", format(Sys.time(), "%Y%m%d%H%M%OS3"))
}

# ─── File initialisation ────────────────────────────────────────────────────────

initDataFiles <- function() {
  if (!dir.exists(DATA_DIR)) dir.create(DATA_DIR, recursive = TRUE)

  if (!file.exists(.pth("projects.csv"))) {
    fwrite(data.table(
      project_id  = character(),
      name        = character(),
      description = character(),
      status      = character(),
      priority    = character(),
      owner       = character(),
      template_id = character(),
      start_date  = character(),
      deadline    = character(),
      created_at  = character(),
      updated_at  = character(),
      notes       = character()
    ), .pth("projects.csv"))
  }

  if (!file.exists(.pth("tasks.csv"))) {
    fwrite(data.table(
      task_id        = character(),
      project_id     = character(),
      stage_order    = integer(),
      stage_name     = character(),
      status         = character(),
      assignee       = character(),
      due_date       = character(),
      completed_date = character(),
      notes          = character()
    ), .pth("tasks.csv"))
  }

  if (!file.exists(.pth("templates.csv"))) {
    fwrite(data.table(
      template_id   = character(),
      template_name = character(),
      description   = character(),
      created_at    = character()
    ), .pth("templates.csv"))
  }

  if (!file.exists(.pth("template_stages.csv"))) {
    fwrite(data.table(
      stage_id              = character(),
      template_id           = character(),
      stage_order           = integer(),
      stage_name            = character(),
      default_duration_days = integer(),
      description           = character()
    ), .pth("template_stages.csv"))
  }

  # Seed built-in templates if none exist
  templates <- readTemplates()
  if (nrow(templates) == 0) {
    seedDefaultTemplates()
  }
}

seedDefaultTemplates <- function() {
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  default_templates <- list(
    list(
      id   = generateId("tmpl"),
      name = "Software Feature",
      desc = "Standard workflow for developing a software feature",
      stages = list(
        c("Design",          "5", "Architecture and technical design"),
        c("Implementation",  "7", "Development and coding"),
        c("Testing",         "3", "Unit and integration testing"),
        c("Code Review",     "2", "Peer review and feedback"),
        c("Deployment",      "1", "Release to production"),
        c("Monitoring",      "3", "Post-release monitoring")
      )
    ),
    list(
      id   = generateId("tmpl"),
      name = "Infrastructure",
      desc = "Workflow for infrastructure provisioning and changes",
      stages = list(
        c("Requirements",   "3", "Gather and document requirements"),
        c("Architecture",   "3", "Design the infrastructure solution"),
        c("Provisioning",   "2", "Provision resources"),
        c("Configuration",  "2", "Configure and set up systems"),
        c("Validation",     "2", "Test and validate setup"),
        c("Handoff",        "1", "Documentation and handoff")
      )
    ),
    list(
      id   = generateId("tmpl"),
      name = "Research",
      desc = "Workflow for engineering research and investigation",
      stages = list(
        c("Literature Review",  "5", "Review existing work and resources"),
        c("Hypothesis",         "2", "Define hypothesis and goals"),
        c("Experiment Design",  "3", "Design the experiment or investigation"),
        c("Data Collection",    "5", "Gather data and run experiments"),
        c("Analysis",           "4", "Analyse results"),
        c("Report",             "3", "Write up findings and recommendations")
      )
    )
  )

  templates_dt <- rbindlist(lapply(default_templates, function(t) {
    data.table(
      template_id   = t$id,
      template_name = t$name,
      description   = t$desc,
      created_at    = now
    )
  }))
  writeTemplates(templates_dt)

  stages_dt <- rbindlist(lapply(default_templates, function(t) {
    rbindlist(lapply(seq_along(t$stages), function(i) {
      s <- t$stages[[i]]
      data.table(
        stage_id              = generateId("stg"),
        template_id           = t$id,
        stage_order           = as.integer(i),
        stage_name            = s[1],
        default_duration_days = as.integer(s[2]),
        description           = s[3]
      )
    }))
  }))
  writeTemplateStages(stages_dt)
}

# ─── Readers ────────────────────────────────────────────────────────────────────

readProjects <- function() {
  p <- .pth("projects.csv")
  if (!file.exists(p)) return(data.table())
  fread(p, colClasses = "character")
}

readTasks <- function() {
  p <- .pth("tasks.csv")
  if (!file.exists(p)) return(data.table())
  fread(p, colClasses = "character")
}

readTemplates <- function() {
  p <- .pth("templates.csv")
  if (!file.exists(p)) return(data.table())
  fread(p, colClasses = "character")
}

readTemplateStages <- function() {
  p <- .pth("template_stages.csv")
  if (!file.exists(p)) return(data.table())
  fread(p, colClasses = "character")
}

# ─── Writers ────────────────────────────────────────────────────────────────────

writeProjects <- function(dt) {
  fwrite(dt, .pth("projects.csv"))
  invisible(dt)
}

writeTasks <- function(dt) {
  fwrite(dt, .pth("tasks.csv"))
  invisible(dt)
}

writeTemplates <- function(dt) {
  fwrite(dt, .pth("templates.csv"))
  invisible(dt)
}

writeTemplateStages <- function(dt) {
  fwrite(dt, .pth("template_stages.csv"))
  invisible(dt)
}

# ─── Upsert / Delete helpers ────────────────────────────────────────────────────

upsertProject <- function(row_list) {
  dt  <- readProjects()
  row <- as.data.table(row_list)
  row[, updated_at := format(Sys.time(), "%Y-%m-%d %H:%M:%S")]
  pid <- row$project_id
  if (nrow(dt) > 0 && pid %in% dt$project_id) {
    dt <- dt[project_id != pid]
  }
  dt <- rbindlist(list(dt, row), fill = TRUE)
  writeProjects(dt)
  invisible(dt)
}

deleteProject <- function(project_id) {
  pid <- project_id
  dt  <- readProjects()
  dt  <- dt[project_id != pid]
  writeProjects(dt)
  tasks <- readTasks()
  tasks <- tasks[project_id != pid]
  writeTasks(tasks)
  invisible(NULL)
}

upsertTask <- function(row_list) {
  dt  <- readTasks()
  row <- as.data.table(row_list)
  tid <- row$task_id
  if (nrow(dt) > 0 && tid %in% dt$task_id) {
    dt <- dt[task_id != tid]
  }
  dt <- rbindlist(list(dt, row), fill = TRUE)
  writeTasks(dt)
  invisible(dt)
}

deleteTask <- function(task_id) {
  tid <- task_id
  dt  <- readTasks()
  dt  <- dt[task_id != tid]
  writeTasks(dt)
  invisible(NULL)
}

upsertTemplate <- function(row_list) {
  dt  <- readTemplates()
  row <- as.data.table(row_list)
  mid <- row$template_id
  if (nrow(dt) > 0 && mid %in% dt$template_id) {
    dt <- dt[template_id != mid]
  }
  dt <- rbindlist(list(dt, row), fill = TRUE)
  writeTemplates(dt)
  invisible(dt)
}

deleteTemplate <- function(template_id) {
  mid <- template_id
  dt  <- readTemplates()
  dt  <- dt[template_id != mid]
  writeTemplates(dt)
  stages <- readTemplateStages()
  stages <- stages[template_id != mid]
  writeTemplateStages(stages)
  invisible(NULL)
}

upsertTemplateStages <- function(stages_dt) {
  if (nrow(stages_dt) == 0) return(invisible(NULL))
  tmpl_id  <- stages_dt$template_id[1]
  existing <- readTemplateStages()
  existing <- existing[template_id != tmpl_id]
  combined <- rbindlist(list(existing, stages_dt), fill = TRUE)
  writeTemplateStages(combined)
  invisible(combined)
}

# ─── Business logic ─────────────────────────────────────────────────────────────

makeTasksFromTemplate <- function(project_id, template_id) {
  pid <- project_id
  tid <- template_id
  stages <- readTemplateStages()
  stages <- stages[template_id == tid]
  if (nrow(stages) == 0) return(invisible(NULL))
  stages[, stage_order := as.integer(stage_order)]
  setorder(stages, stage_order)

  rows <- lapply(seq_len(nrow(stages)), function(i) {
    s <- stages[i]
    data.table(
      task_id        = generateId("task"),
      project_id     = pid,
      stage_order    = s$stage_order,
      stage_name     = s$stage_name,
      status         = "Not Started",
      assignee       = "",
      due_date       = "",
      completed_date = "",
      notes          = ""
    )
  })
  new_tasks <- rbindlist(rows)
  existing  <- readTasks()
  existing  <- existing[project_id != pid]
  combined  <- rbindlist(list(existing, new_tasks), fill = TRUE)
  writeTasks(combined)
  invisible(new_tasks)
}

deadlineStatus <- function(deadline_str, as_of = Sys.Date()) {
  if (is.na(deadline_str) || deadline_str == "") return("none")
  d <- tryCatch(as.Date(deadline_str), error = function(e) NA)
  if (is.na(d)) return("none")
  days_left <- as.integer(d - as_of)
  if      (days_left < 0)                    "overdue"
  else if (days_left <= ALERT_DAYS_CRITICAL) "critical"
  else if (days_left <= ALERT_DAYS_WARNING)  "warning"
  else                                       "ok"
}

projectProgress <- function(project_id) {
  pid   <- project_id
  tasks <- readTasks()
  tasks <- tasks[project_id == pid]
  if (nrow(tasks) == 0) return(NA_real_)
  round(100 * sum(tasks$status == "Complete") / nrow(tasks))
}
