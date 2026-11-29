# =============================================================================
# STAGE 3 VALIDATION REPORT PIPELINE CONFIGURATION
# FILE: 00_packages_and_configuration_for_validations.R
# AWS SAGEMAKER
# =============================================================================

options(
  warn = 1,
  stringsAsFactors = FALSE
)


# =============================================================================
# EXECUTION ENVIRONMENT
# =============================================================================

aws_region <- Sys.getenv(
  "AWS_REGION",
  unset = "us-east-2"
)

validation_time_zone <- Sys.getenv(
  "VALIDATION_TIME_ZONE",
  unset = "America/Chicago"
)

Sys.setenv(
  TZ = validation_time_zone
)


# =============================================================================
# S3 LOCATIONS
# =============================================================================

validation_s3_bucket <- Sys.getenv(
  "VALIDATION_S3_BUCKET",
  unset = "analytics-ea-ds-dev"
)

validation_s3_input_prefix <- Sys.getenv(
  "VALIDATION_S3_INPUT_PREFIX",
  unset = paste0(
    "ELASTICITY/",
    "Missing_Days_Imputation/",
    "output/output"
  )
)

validation_s3_report_prefix <- Sys.getenv(
  "VALIDATION_S3_REPORT_PREFIX",
  unset = paste0(
    validation_s3_input_prefix,
    "/combined_reports"
  )
)

validation_s3_input_uri <- paste0(
  "s3://",
  validation_s3_bucket,
  "/",
  validation_s3_input_prefix,
  "/"
)

validation_s3_report_uri <- paste0(
  "s3://",
  validation_s3_bucket,
  "/",
  validation_s3_report_prefix,
  "/"
)


# =============================================================================
# LOCAL DIRECTORIES
# =============================================================================

code_dir <- Sys.getenv(
  "STAGE3_VALIDATION_CODE_DIR",
  unset = getwd()
)

# The runner is currently executed on a SageMaker Notebook instance,
# not inside a SageMaker Processing container. Therefore, use the
# stage3_validations project directory as the local root by default.
validation_root_dir <- Sys.getenv(
  "STAGE3_VALIDATION_ROOT_DIR",
  unset = dirname(normalizePath(code_dir, winslash = "/", mustWork = FALSE))
)

input_dir <- Sys.getenv(
  "STAGE3_VALIDATION_INPUT_DIR",
  unset = file.path(validation_root_dir, "input")
)

validation_dir <- Sys.getenv(
  "STAGE3_VALIDATION_WORK_DIR",
  unset = file.path(validation_root_dir, "work", "validation")
)

work_dir <- Sys.getenv(
  "STAGE3_VALIDATION_WORK_ROOT",
  unset = file.path(validation_root_dir, "work")
)

output_dir <- Sys.getenv(
  "STAGE3_VALIDATION_OUTPUT_DIR",
  unset = file.path(validation_root_dir, "output")
)


# =============================================================================
# NORMALIZE LOCAL PATHS
# =============================================================================

input_dir <- normalizePath(
  input_dir,
  winslash = "/",
  mustWork = FALSE
)

validation_dir <- normalizePath(
  validation_dir,
  winslash = "/",
  mustWork = FALSE
)

work_dir <- normalizePath(
  work_dir,
  winslash = "/",
  mustWork = FALSE
)

output_dir <- normalizePath(
  output_dir,
  winslash = "/",
  mustWork = FALSE
)

code_dir <- normalizePath(
  code_dir,
  winslash = "/",
  mustWork = FALSE
)


# =============================================================================
# CREATE REQUIRED LOCAL DIRECTORIES
# =============================================================================

combined_reports_dir <- Sys.getenv(
  "STAGE3_COMBINED_REPORTS_DIR",
  unset = file.path(
    output_dir,
    "combined_reports"
  )
)

combined_reports_dir <- normalizePath(
  combined_reports_dir,
  winslash = "/",
  mustWork = FALSE
)

required_local_directories <- unique(
  c(
    input_dir,
    validation_dir,
    work_dir,
    output_dir,
    combined_reports_dir
  )
)

for (
  directory_path in required_local_directories
) {
  dir.create(
    directory_path,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(directory_path)) {
    stop(
      paste0(
        "Unable to create required local directory:\n",
        directory_path
      ),
      call. = FALSE
    )
  }
}


# =============================================================================
# COMMON INPUT DIRECTORIES
# =============================================================================

rds_dir <- input_dir
stage1_rds_dir <- input_dir


# =============================================================================
# REQUIRED INPUT FILENAMES
# =============================================================================

stage3_output_filename <-
  "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"

traffic_history_filename <-
  "full_traffic_history.rds"

traffic_locations_filename <-
  "traff_locs_tbl.rds"

calendar_filename <-
  "time_dimension_tbl.rds"

sales_filename <-
  "sales.rds"

transactions_filename <-
  "transactions.rds"

training_baseline_filename <-
  "traffic_training.rds"

model_wrapper_filename <-
  "official_missing_days_model_merch_Q4_2026.rds"

prepared_recipe_filename <-
  "missing_days_recipe_prep.rds"


# =============================================================================
# COMPLETE LOCAL INPUT PATHS
# =============================================================================

stage3_output_file <- file.path(
  input_dir,
  stage3_output_filename
)

traffic_history_rds <- file.path(
  input_dir,
  traffic_history_filename
)

traffic_locations_rds <- file.path(
  input_dir,
  traffic_locations_filename
)

calendar_rds <- file.path(
  input_dir,
  calendar_filename
)

sales_rds <- file.path(
  input_dir,
  sales_filename
)

transactions_rds <- file.path(
  input_dir,
  transactions_filename
)

training_baseline_rds <- file.path(
  input_dir,
  training_baseline_filename
)

model_wrapper_rds <- file.path(
  input_dir,
  model_wrapper_filename
)

prepared_recipe_rds <- file.path(
  input_dir,
  prepared_recipe_filename
)


# =============================================================================
# REQUIRED VALIDATION INPUT FILES
# =============================================================================

required_validation_input_files <- c(
  stage3_output_file,
  traffic_history_rds,
  traffic_locations_rds,
  calendar_rds,
  sales_rds,
  transactions_rds,
  training_baseline_rds,
  model_wrapper_rds,
  prepared_recipe_rds
)

names(
  required_validation_input_files
) <- c(
  "Stage 3 final traffic",
  "Full traffic history",
  "Traffic locations",
  "Fiscal calendar",
  "Sales",
  "Transactions",
  "Stage 1 training baseline",
  "Approved Stage 1 model RDS",
  "Approved Stage 1 prepared recipe"
)

expected_validation_input_count <- 9L

if (
  length(
    required_validation_input_files
  ) != expected_validation_input_count
) {
  stop(
    paste0(
      "Validation input configuration is incorrect. Expected ",
      expected_validation_input_count,
      " input files but configured ",
      length(
        required_validation_input_files
      ),
      "."
    ),
    call. = FALSE
  )
}


# =============================================================================
# MONTHLY VALIDATION ARTIFACT PATHS
# =============================================================================

stage1_training_rds <- training_baseline_rds

stage1_model_rds <- model_wrapper_rds
stage1_recipe_rds <- prepared_recipe_rds

Sys.setenv(
  STAGE1_MODEL_RDS_FILE =
    stage1_model_rds,

  STAGE1_RECIPE_RDS_FILE =
    stage1_recipe_rds
)


# =============================================================================
# YOY VALIDATION SETTINGS
# =============================================================================

yoy_prior_year <- as.integer(
  Sys.getenv(
    "YOY_PRIOR_YEAR",
    unset = "2025"
  )
)

yoy_current_year <- as.integer(
  Sys.getenv(
    "YOY_CURRENT_YEAR",
    unset = "2026"
  )
)

yoy_minimum_coverage_percent <- as.numeric(
  Sys.getenv(
    "YOY_MINIMUM_COVERAGE_PERCENT",
    unset = "80"
  )
)

yoy_pass_coverage_percent <- as.numeric(
  Sys.getenv(
    "YOY_PASS_COVERAGE_PERCENT",
    unset = "90"
  )
)

yoy_maximum_pass_gap_points <- as.numeric(
  Sys.getenv(
    "YOY_MAXIMUM_PASS_GAP_POINTS",
    unset = "5"
  )
)

yoy_flat_tolerance_percent <- as.numeric(
  Sys.getenv(
    "YOY_FLAT_TOLERANCE_PERCENT",
    unset = "1"
  )
)

Sys.setenv(
  YOY_STAGE3_FILE =
    stage3_output_file,

  YOY_TRAFFIC_HISTORY_FILE =
    traffic_history_rds,

  YOY_COUNTER_LOCATIONS_FILE =
    traffic_locations_rds,

  YOY_CALENDAR_FILE =
    calendar_rds,

  YOY_PRIOR_YEAR =
    as.character(
      yoy_prior_year
    ),

  YOY_CURRENT_YEAR =
    as.character(
      yoy_current_year
    ),

  YOY_MINIMUM_COVERAGE_PERCENT =
    as.character(
      yoy_minimum_coverage_percent
    ),

  YOY_PASS_COVERAGE_PERCENT =
    as.character(
      yoy_pass_coverage_percent
    ),

  YOY_MAXIMUM_PASS_GAP_POINTS =
    as.character(
      yoy_maximum_pass_gap_points
    ),

  YOY_FLAT_TOLERANCE_PERCENT =
    as.character(
      yoy_flat_tolerance_percent
    )
)


# =============================================================================
# COMMON OUTPUT ENVIRONMENT VARIABLES
# =============================================================================

Sys.setenv(
  VALIDATION_DIR =
    validation_dir,

  REPORT_DIR =
    combined_reports_dir,

  STAGE3_COMBINED_REPORTS_DIR =
    combined_reports_dir
)


# =============================================================================
# INPUT FILE VERIFICATION
# =============================================================================

verify_validation_input_files <- function(
  stop_on_failure = TRUE
) {
  missing_file_flags <- !file.exists(
    required_validation_input_files
  )

  if (any(missing_file_flags)) {
    missing_file_names <- names(
      required_validation_input_files
    )[
      missing_file_flags
    ]

    missing_file_paths <-
      required_validation_input_files[
        missing_file_flags
      ]

    error_message <- paste0(
      "Required validation input file(s) are missing:\n",
      paste(
        paste0(
          missing_file_names,
          ": ",
          missing_file_paths
        ),
        collapse = "\n"
      )
    )

    if (isTRUE(stop_on_failure)) {
      stop(
        error_message,
        call. = FALSE
      )
    }

    return(FALSE)
  }

  file_information <- file.info(
    required_validation_input_files
  )

  invalid_file_flags <- (
    is.na(
      file_information$size
    ) |
      file_information$size <= 0
  )

  if (any(invalid_file_flags)) {
    invalid_file_names <- names(
      required_validation_input_files
    )[
      invalid_file_flags
    ]

    invalid_file_paths <-
      required_validation_input_files[
        invalid_file_flags
      ]

    error_message <- paste0(
      "Required validation input file(s) are empty or unreadable:\n",
      paste(
        paste0(
          invalid_file_names,
          ": ",
          invalid_file_paths
        ),
        collapse = "\n"
      )
    )

    if (isTRUE(stop_on_failure)) {
      stop(
        error_message,
        call. = FALSE
      )
    }

    return(FALSE)
  }

  invisible(TRUE)
}


# =============================================================================
# BUSINESS-DATE MODE
# =============================================================================

validation_business_date <- toupper(
  trimws(
    Sys.getenv(
      "STAGE3_BUSINESS_DATE",
      unset = "AUTO"
    )
  )
)

if (!nzchar(validation_business_date)) {
  validation_business_date <- "AUTO"
}

Sys.setenv(
  STAGE3_BUSINESS_DATE =
    validation_business_date
)


# =============================================================================
# REPORT EXECUTION DATE
# =============================================================================

supplied_report_execution_date <- trimws(
  Sys.getenv(
    "VALIDATION_REPORT_EXECUTION_DATE",
    unset = ""
  )
)

if (
  !nzchar(
    supplied_report_execution_date
  )
) {
  report_execution_date <- as.Date(
    format(
      Sys.time(),
      tz = validation_time_zone,
      format = "%Y-%m-%d"
    ),
    format = "%Y-%m-%d"
  )

  report_execution_date_source <-
    "CURRENT CENTRAL DATE"
} else {
  report_execution_date <- suppressWarnings(
    as.Date(
      supplied_report_execution_date,
      format = "%Y-%m-%d"
    )
  )

  if (
    length(report_execution_date) != 1L ||
      is.na(report_execution_date)
  ) {
    stop(
      paste0(
        "VALIDATION_REPORT_EXECUTION_DATE is invalid. ",
        "Use YYYY-MM-DD. Received: ",
        supplied_report_execution_date
      ),
      call. = FALSE
    )
  }

  report_execution_date_source <-
    "PIPELINE PARAMETER"
}

report_execution_date_suffix <- format(
  report_execution_date,
  "%m_%d_%Y"
)


# =============================================================================
# FINAL REPORT FILENAMES
# =============================================================================

daily_report_filename <- paste0(
  "daily_",
  report_execution_date_suffix,
  ".xlsx"
)

weekly_report_filename <- paste0(
  "weekly_",
  report_execution_date_suffix,
  ".xlsx"
)

monthly_report_filename <- paste0(
  "monthly_",
  report_execution_date_suffix,
  ".xlsx"
)

yoy_report_filename <- paste0(
  "yoy_",
  report_execution_date_suffix,
  ".xlsx"
)

daily_report_file <- file.path(
  combined_reports_dir,
  daily_report_filename
)

weekly_report_file <- file.path(
  combined_reports_dir,
  weekly_report_filename
)

monthly_report_file <- file.path(
  combined_reports_dir,
  monthly_report_filename
)

yoy_report_file <- file.path(
  combined_reports_dir,
  yoy_report_filename
)

expected_final_report_files <- c(
  "Daily report" =
    daily_report_file,

  "Weekly report" =
    weekly_report_file,

  "Monthly report" =
    monthly_report_file,

  "YoY report" =
    yoy_report_file
)

expected_final_report_count <- 4L

if (
  length(
    expected_final_report_files
  ) != expected_final_report_count
) {
  stop(
    paste0(
      "Final report configuration is incorrect. Expected ",
      expected_final_report_count,
      " reports but configured ",
      length(
        expected_final_report_files
      ),
      "."
    ),
    call. = FALSE
  )
}


# =============================================================================
# SAME-DAY REPORT OVERWRITE SETTING
# =============================================================================

overwrite_setting <- tolower(
  trimws(
    Sys.getenv(
      "VALIDATION_OVERWRITE_REPORTS",
      unset = "true"
    )
  )
)

valid_overwrite_true_values <- c(
  "true",
  "1",
  "yes",
  "y"
)

valid_overwrite_false_values <- c(
  "false",
  "0",
  "no",
  "n"
)

valid_overwrite_values <- c(
  valid_overwrite_true_values,
  valid_overwrite_false_values
)

if (
  !overwrite_setting %in%
    valid_overwrite_values
) {
  stop(
    paste0(
      "VALIDATION_OVERWRITE_REPORTS is invalid. ",
      "Use true or false. Received: ",
      overwrite_setting
    ),
    call. = FALSE
  )
}

overwrite_same_day_reports <- (
  overwrite_setting %in%
    valid_overwrite_true_values
)


# =============================================================================
# VALIDATION MODULE FILENAMES
# =============================================================================

daily_validation_module_filename <-
  "daily_validation.R"

daily_report_module_filename <-
  "daily_report.R"

weekly_validation_module_filename <-
  "weekly_validation.R"

weekly_report_module_filename <-
  "weekly_report.R"

monthly_feature_drift_module_filename <-
  "monthly_feature_drift.R"

monthly_prediction_drift_module_filename <-
  "monthly_prediction_drift.R"

monthly_model_accuracy_module_filename <-
  "monthly_model_accuracy.R"

monthly_report_module_filename <-
  "monthly_report.R"

year_over_year_validation_module_filename <-
  "12_year_over_year_validation.R"

year_over_year_report_module_filename <-
  "12_year_over_year_report.R"

validation_runner_filename <-
  "run_validation_reports.R"


# =============================================================================
# COMPLETE VALIDATION MODULE PATHS
# =============================================================================

daily_validation_module_file <- file.path(
  code_dir,
  daily_validation_module_filename
)

daily_report_module_file <- file.path(
  code_dir,
  daily_report_module_filename
)

weekly_validation_module_file <- file.path(
  code_dir,
  weekly_validation_module_filename
)

weekly_report_module_file <- file.path(
  code_dir,
  weekly_report_module_filename
)

monthly_feature_drift_module_file <- file.path(
  code_dir,
  monthly_feature_drift_module_filename
)

monthly_prediction_drift_module_file <- file.path(
  code_dir,
  monthly_prediction_drift_module_filename
)

monthly_model_accuracy_module_file <- file.path(
  code_dir,
  monthly_model_accuracy_module_filename
)

monthly_report_module_file <- file.path(
  code_dir,
  monthly_report_module_filename
)

year_over_year_validation_module_file <- file.path(
  code_dir,
  year_over_year_validation_module_filename
)

year_over_year_report_module_file <- file.path(
  code_dir,
  year_over_year_report_module_filename
)

validation_runner_file <- file.path(
  code_dir,
  validation_runner_filename
)


# =============================================================================
# VALIDATION EXECUTION ORDER
# =============================================================================

validation_module_execution_order <- c(
  "DAILY_VALIDATION" =
    daily_validation_module_file,

  "DAILY_REPORT" =
    daily_report_module_file,

  "WEEKLY_VALIDATION" =
    weekly_validation_module_file,

  "WEEKLY_REPORT" =
    weekly_report_module_file,

  "MONTHLY_FEATURE_DRIFT" =
    monthly_feature_drift_module_file,

  "MONTHLY_PREDICTION_DRIFT" =
    monthly_prediction_drift_module_file,

  "MONTHLY_MODEL_ACCURACY" =
    monthly_model_accuracy_module_file,

  "MONTHLY_REPORT" =
    monthly_report_module_file,

  "YEAR_OVER_YEAR_VALIDATION" =
    year_over_year_validation_module_file,

  "YEAR_OVER_YEAR_REPORT" =
    year_over_year_report_module_file
)

expected_validation_module_count <- 10L

if (
  length(
    validation_module_execution_order
  ) != expected_validation_module_count
) {
  stop(
    paste0(
      "Validation module configuration is incorrect. Expected ",
      expected_validation_module_count,
      " modules but configured ",
      length(
        validation_module_execution_order
      ),
      "."
    ),
    call. = FALSE
  )
}

required_validation_code_files <- c(
  validation_module_execution_order,
  "VALIDATION_RUNNER" =
    validation_runner_file
)


# =============================================================================
# CODE FILE VERIFICATION
# =============================================================================

verify_validation_code_files <- function(
  stop_on_failure = TRUE
) {
  missing_file_flags <- !file.exists(
    required_validation_code_files
  )

  if (any(missing_file_flags)) {
    missing_file_names <- names(
      required_validation_code_files
    )[
      missing_file_flags
    ]

    missing_file_paths <-
      required_validation_code_files[
        missing_file_flags
      ]

    error_message <- paste0(
      "Required validation code file(s) are missing:\n",
      paste(
        paste0(
          missing_file_names,
          ": ",
          missing_file_paths
        ),
        collapse = "\n"
      )
    )

    if (isTRUE(stop_on_failure)) {
      stop(
        error_message,
        call. = FALSE
      )
    }

    return(FALSE)
  }

  file_information <- file.info(
    required_validation_code_files
  )

  invalid_file_flags <- (
    is.na(
      file_information$size
    ) |
      file_information$size <= 0
  )

  if (any(invalid_file_flags)) {
    invalid_file_names <- names(
      required_validation_code_files
    )[
      invalid_file_flags
    ]

    invalid_file_paths <-
      required_validation_code_files[
        invalid_file_flags
      ]

    error_message <- paste0(
      "Required validation code file(s) are empty or unreadable:\n",
      paste(
        paste0(
          invalid_file_names,
          ": ",
          invalid_file_paths
        ),
        collapse = "\n"
      )
    )

    if (isTRUE(stop_on_failure)) {
      stop(
        error_message,
        call. = FALSE
      )
    }

    return(FALSE)
  }

  invisible(TRUE)
}


# =============================================================================
# COMMON VALIDATION THRESHOLDS
# =============================================================================

PASS_STORE_COVERAGE <- 0.95
FAIL_STORE_COVERAGE <- 0.90
DATE_LOOKBACK_DAYS <- 14L
MAX_PREDICTED_SHARE <- 0.20
EXTREME_TRAFFIC_LIMIT <- 2000


# =============================================================================
# CONFIGURATION SUMMARY
# =============================================================================

message("")
message("========================================")
message("VALIDATION PIPELINE CONFIGURATION LOADED")
message("========================================")

message(
  "AWS region: ",
  aws_region
)

message(
  "Validation time zone: ",
  validation_time_zone
)

message(
  "Common S3 input location: ",
  validation_s3_input_uri
)

message(
  "Final S3 report location: ",
  validation_s3_report_uri
)

message(
  "Code directory: ",
  code_dir
)

message(
  "Local input directory: ",
  input_dir
)

message(
  "Temporary validation directory: ",
  validation_dir
)

message(
  "Final reports directory: ",
  combined_reports_dir
)

message(
  "Stage 3 final output: ",
  stage3_output_file
)

message(
  "Business-date mode: ",
  validation_business_date
)

message(
  "Report execution date: ",
  as.character(
    report_execution_date
  )
)

message(
  "Report execution date source: ",
  report_execution_date_source
)

message(
  "Daily report filename: ",
  daily_report_filename
)

message(
  "Weekly report filename: ",
  weekly_report_filename
)

message(
  "Monthly report filename: ",
  monthly_report_filename
)

message(
  "YoY report filename: ",
  yoy_report_filename
)

message(
  "Overwrite same-day reports: ",
  overwrite_same_day_reports
)

message(
  "Expected final report count: ",
  expected_final_report_count
)

message("")
message("Validation input files:")

for (
  input_index in seq_along(
    required_validation_input_files
  )
) {
  message(
    " ",
    input_index,
    ". ",
    names(
      required_validation_input_files
    )[input_index],
    ": ",
    required_validation_input_files[
      input_index
    ]
  )
}

message("")
message(
  "Expected validation input count: ",
  expected_validation_input_count
)

message("")
message("Validation execution order:")

for (
  module_index in seq_along(
    validation_module_execution_order
  )
) {
  message(
    " ",
    module_index,
    ". ",
    basename(
      validation_module_execution_order[
        module_index
      ]
    )
  )
}

message("")
message(
  "Expected validation module count: ",
  expected_validation_module_count
)

message("")
message(
  "Training baseline: ",
  stage1_training_rds
)

message(
  "Approved model wrapper: ",
  stage1_model_rds
)

message(
  "Approved prepared recipe: ",
  stage1_recipe_rds
)

message("")
message(
  "YoY comparison: ",
  yoy_prior_year,
  " versus ",
  yoy_current_year
)

message(
  "YoY minimum coverage: ",
  yoy_minimum_coverage_percent,
  "%"
)

message("")
message("CONFIGURATION LOAD COMPLETE")
