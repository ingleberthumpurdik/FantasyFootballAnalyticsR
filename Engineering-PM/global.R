# global.R — Loaded by Shiny before UI/server. Establishes shared state and sources all code.

suppressPackageStartupMessages({
  library(shiny)
  library(data.table)
  library(DT)
})

# ── Constants ──────────────────────────────────────────────────────────────────
STATUS_LEVELS      <- c("Planning", "In Progress", "Blocked", "Complete", "Cancelled")
PRIORITY_LEVELS    <- c("Low", "Medium", "High", "Critical")
TASK_STATUS_LEVELS <- c("Not Started", "In Progress", "Blocked", "Complete")

ALERT_DAYS_WARNING  <- 7L   # orange: due within 7 days
ALERT_DAYS_CRITICAL <- 3L   # red: due within 3 days

# ── Data directory ─────────────────────────────────────────────────────────────
# When running via runApp() the working directory is the app folder
DATA_DIR <- file.path(getwd(), "data")

# ── Source helpers and modules ─────────────────────────────────────────────────
source(file.path(getwd(), "R", "data_helpers.R"),  local = FALSE)
source(file.path(getwd(), "R", "ui_helpers.R"),    local = FALSE)
source(file.path(getwd(), "R", "validation.R"),    local = FALSE)

source(file.path(getwd(), "modules", "dashboard_module.R"),       local = FALSE)
source(file.path(getwd(), "modules", "project_detail_module.R"),  local = FALSE)
source(file.path(getwd(), "modules", "template_editor_module.R"), local = FALSE)
source(file.path(getwd(), "modules", "alerts_module.R"),          local = FALSE)

# ── Initialise data files (creates CSVs and seeds default templates) ───────────
initDataFiles()
