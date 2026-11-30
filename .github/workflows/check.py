
cd "$HOME/SageMaker/stage4-notebooks/stage4_validations" || exit 1

cat > scripts/00_validation_config.R <<'EOF'

# =============================================================================
# STAGE 4 VALIDATION
# SHARED CONFIGURATION
# =============================================================================

required_packages <- c(
  "dplyr",
  "tidyr",
  "readr",
  "lubridate",
  "openxlsx",
  "purrr",
  "stringr"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    paste(
      "Missing R packages:",
      paste(missing_packages, collapse = ", "),
      "\nInstall them before running validation."
    ),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(openxlsx)
  library(purrr)
  library(stringr)
})

# ---------------------------------------------------------------------------
# PROJECT PATHS
# ---------------------------------------------------------------------------

validation_root <- normalizePath(
  Sys.getenv("STAGE4_VALIDATION_ROOT"),
  winslash = "/",
  mustWork = TRUE
)

scripts_dir <- file.path(validation_root, "scripts")
input_dir <- file.path(validation_root, "data", "input")
output_dir <- file.path(validation_root, "output")
logs_dir <- file.path(validation_root, "logs")

report_directories <- c(
  file.path(output_dir, "daily"),
  file.path(output_dir, "weekly"),
  file.path(output_dir, "monthly"),
  file.path(output_dir, "model_accuracy"),
  file.path(output_dir, "feature_drift"),
  file.path(output_dir, "year_over_year"),
  logs_dir
)

invisible(lapply(
  report_directories,
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
))

# ---------------------------------------------------------------------------
# STAGE 4 INPUT FILES
# ---------------------------------------------------------------------------

imputed_filename <-
  "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"

imputed_file <- Sys.getenv(
  "STAGE4_IMPUTED_FILE",
  unset = file.path(input_dir, imputed_filename)
)

location_file <- file.path(
  input_dir,
  "location_tbl.csv"
)

calendar_file <- file.path(
  input_dir,
  "time_dimension_tbl.csv"
)

# ---------------------------------------------------------------------------
# LOGGING
# ---------------------------------------------------------------------------

validation_execution_time <- Sys.time()

validation_log_file <- file.path(
  logs_dir,
  paste0(
    "stage4_validation_",
    format(validation_execution_time, "%Y%m%d_%H%M%S"),
    ".log"
  )
)

log_message <- function(...) {

  message_text <- paste0(...)

  message(message_text)

  cat(
    paste0(
      format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      " | ",
      message_text,
      "\n"
    ),
    file = validation_log_file,
    append = TRUE
  )
}

# ---------------------------------------------------------------------------
# INPUT VALIDATION
# ---------------------------------------------------------------------------

check_required_file <- function(path) {

  if (!file.exists(path)) {
    stop(
      paste("Required file not found:", path),
      call. = FALSE
    )
  }

  if (file.info(path)$size <= 0) {
    stop(
      paste("File is empty:", path),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

read_validation_csv <- function(path) {

  check_required_file(path)

  readr::read_csv(
    path,
    show_col_types = FALSE,
    progress = FALSE
  )
}

# ---------------------------------------------------------------------------
# DATE DISCOVERY
# ---------------------------------------------------------------------------

get_latest_available_date <- function(data, date_column = "trans_date") {

  if (!date_column %in% names(data)) {
    stop(
      paste("Date column not found:", date_column),
      call. = FALSE
    )
  }

  dates <- as.Date(data[[date_column]])

  if (all(is.na(dates))) {
    stop("No valid dates found in the input data.")
  }

  max(dates, na.rm = TRUE)
}

# ---------------------------------------------------------------------------
# REPORT HELPERS
# ---------------------------------------------------------------------------

write_validation_excel <- function(
  data,
  output_file,
  sheet_name = "Report"
) {

  dir.create(
    dirname(output_file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  workbook <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(
    workbook,
    sheet_name
  )

  openxlsx::writeData(
    workbook,
    sheet_name,
    data,
    withFilter = TRUE
  )

  openxlsx::freezePane(
    workbook,
    sheet_name,
    firstRow = TRUE
  )

  openxlsx::setColWidths(
    workbook,
    sheet_name,
    cols = seq_len(ncol(data)),
    widths = "auto"
  )

  openxlsx::saveWorkbook(
    workbook,
    output_file,
    overwrite = TRUE
  )

  log_message("Report saved: ", output_file)

  invisible(output_file)
}

EOF

cat > scripts/07_run_all_reports.R <<'EOF'

# =============================================================================
# STAGE 4 VALIDATION
# MASTER REPORT RUNNER
# =============================================================================

runner_file <- sys.frame(1)$ofile

if (is.null(runner_file)) {
  stop("Run this script using source().")
}

runner_file <- normalizePath(
  runner_file,
  winslash = "/"
)

validation_root <- normalizePath(
  file.path(dirname(runner_file), ".."),
  winslash = "/"
)

Sys.setenv(
  STAGE4_VALIDATION_ROOT = validation_root
)

source(
  file.path(
    validation_root,
    "scripts",
    "00_validation_config.R"
  )
)

log_message("==========================================")
log_message("STAGE 4 VALIDATION STARTED")
log_message("==========================================")

# ---------------------------------------------------------------------------
# VALIDATION MODULES
# ---------------------------------------------------------------------------

validation_modules <- c(
  "01_daily_validation.R",
  "02_weekly_validation.R",
  "03_monthly_traffic.R",
  "04_model_accuracy.R",
  "05_feature_drift.R",
  "06_year_over_year.R"
)

module_paths <- file.path(
  scripts_dir,
  validation_modules
)

missing_modules <- module_paths[
  !file.exists(module_paths) |
    file.info(module_paths)$size == 0
]

if (length(missing_modules) > 0) {

  stop(
    paste0(
      "The following validation modules are not implemented yet:\n",
      paste(missing_modules, collapse = "\n")
    ),
    call. = FALSE
  )
}

# ---------------------------------------------------------------------------
# INPUT DISCOVERY
# ---------------------------------------------------------------------------

check_required_file(imputed_file)
check_required_file(location_file)
check_required_file(calendar_file)

traffic_data <- read_validation_csv(imputed_file)

latest_date <- get_latest_available_date(
  traffic_data,
  "trans_date"
)

log_message(
  "Latest available traffic date: ",
  latest_date
)

rm(traffic_data)

# ---------------------------------------------------------------------------
# EXECUTE VALIDATION MODULES
# ---------------------------------------------------------------------------

for (module in module_paths) {

  log_message("Executing: ", basename(module))

  tryCatch({

    source(module, local = .GlobalEnv)

    log_message(
      "Completed: ",
      basename(module)
    )

  }, error = function(e) {

    log_message(
      "FAILED: ",
      basename(module),
      " | ",
      conditionMessage(e)
    )

    stop(e)
  })
}

log_message("==========================================")
log_message("STAGE 4 VALIDATION COMPLETED")
log_message("==========================================")

EOF

echo "Created configuration and runner:"
ls -lh scripts/00_validation_config.R scripts/07_run_all_reports.R
