
cat > scripts/00_validation_config.R <<'EOF'
# =============================================================================
# STAGE 4 VALIDATION
# CENTRAL CONFIGURATION
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999)

# =============================================================================
# 1. PROJECT PATHS
# =============================================================================

current_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (basename(current_dir) == "stage4_validations") {
  validation_root <- current_dir
} else if (basename(current_dir) == "stage4-notebooks") {
  validation_root <- file.path(current_dir, "stage4_validations")
} else {
  validation_root <- Sys.getenv(
    "STAGE4_VALIDATION_ROOT",
    unset = file.path(current_dir, "stage4_validations")
  )
}

validation_root <- normalizePath(
  validation_root,
  winslash = "/",
  mustWork = FALSE
)

project_root <- dirname(validation_root)

scripts_dir <- file.path(validation_root, "scripts")
notebooks_dir <- file.path(validation_root, "notebooks")
data_dir <- file.path(validation_root, "data")
input_dir <- file.path(data_dir, "input")

stage4_output_dir <- file.path(input_dir, "stage4_output")
reference_dir <- file.path(input_dir, "reference_data")

output_dir <- file.path(validation_root, "output")
daily_output_dir <- file.path(output_dir, "daily")
weekly_output_dir <- file.path(output_dir, "weekly")
monthly_output_dir <- file.path(output_dir, "monthly")
accuracy_output_dir <- file.path(output_dir, "model_accuracy")
drift_output_dir <- file.path(output_dir, "feature_drift")
yoy_output_dir <- file.path(output_dir, "year_over_year")

logs_dir <- file.path(validation_root, "logs")


# =============================================================================
# 2. AWS CONFIGURATION
# =============================================================================

aws_region <- Sys.getenv(
  "AWS_REGION",
  unset = "us-east-2"
)

aws_bucket <- "analytics-ea-ds-dev"

# Stage 4 validation code
stage4_code_s3_uri <- paste0(
  "s3://", aws_bucket,
  "/ELASTICITY/Stage4_Validation/Code/"
)

# Stage 4 production output prefix.
# Set STAGE4_OUTPUT_S3_URI to the actual SageMaker pipeline output prefix.
stage4_output_s3_uri <- Sys.getenv(
  "STAGE4_OUTPUT_S3_URI",
  unset = ""
)

# Reference data S3 prefix.
# Set STAGE4_REFERENCE_S3_URI to the actual reference-data prefix.
stage4_reference_s3_uri <- Sys.getenv(
  "STAGE4_REFERENCE_S3_URI",
  unset = ""
)

# Validation reports destination
stage4_reports_s3_uri <- paste0(
  "s3://", aws_bucket,
  "/ELASTICITY/Stage4_Validation/Reports/"
)


# =============================================================================
# 3. STAGE 4 OUTPUT FILENAMES
# =============================================================================

imputed_traffic_filename <-
  "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"

cds_traffic_filename <- "cds_traffic.csv"

sandbox_update_filename <- "sandbox_traffic_update.csv"

imputed_traffic_file <- file.path(
  stage4_output_dir,
  imputed_traffic_filename
)

cds_traffic_file <- file.path(
  stage4_output_dir,
  cds_traffic_filename
)

sandbox_update_file <- file.path(
  stage4_output_dir,
  sandbox_update_filename
)


# =============================================================================
# 4. REFERENCE DATA FILENAMES
# =============================================================================

location_filename <- "location_tbl.csv"

calendar_filename <- "time_dimension_tbl.csv"

traffic_history_filename <-
  "full_traffic_history_storehours.csv"

merch_positive_filename <-
  "full_sales_and_transactions_merch_positive.csv"

merch_net_filename <-
  "full_sales_and_transactions_merch_net.csv"

transactions_master_filename <- "transactions_master.csv"

location_file <- file.path(reference_dir, location_filename)

calendar_file <- file.path(reference_dir, calendar_filename)

traffic_history_file <- file.path(
  reference_dir,
  traffic_history_filename
)

merch_positive_file <- file.path(
  reference_dir,
  merch_positive_filename
)

merch_net_file <- file.path(
  reference_dir,
  merch_net_filename
)

transactions_master_file <- file.path(
  reference_dir,
  transactions_master_filename
)


# =============================================================================
# 5. REPORT CONFIGURATION
# =============================================================================

report_timezone <- "America/Chicago"

date_column <- "trans_date"
store_column <- "ssc_store_number"
traffic_column <- "traffic_out"
status_column <- "complete_day_status"

brand_column <- "banner"

# These values will be derived from the actual latest available data.
latest_available_date <- as.Date(NA)
latest_fiscal_week <- NA
latest_fiscal_month <- NA
latest_fiscal_year <- NA


# =============================================================================
# 6. REQUIRED R PACKAGES
# =============================================================================

required_packages <- c(
  "dplyr",
  "tidyr",
  "readr",
  "stringr",
  "purrr",
  "lubridate",
  "openxlsx"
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
      "Missing required R packages:",
      paste(missing_packages, collapse = ", "),
      "\nInstall them in the Stage 4 R environment before running reports."
    ),
    call. = FALSE
  )
}


# =============================================================================
# 7. CREATE DIRECTORIES
# =============================================================================

required_directories <- c(
  scripts_dir,
  notebooks_dir,
  input_dir,
  stage4_output_dir,
  reference_dir,
  daily_output_dir,
  weekly_output_dir,
  monthly_output_dir,
  accuracy_output_dir,
  drift_output_dir,
  yoy_output_dir,
  logs_dir
)

for (directory in required_directories) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# =============================================================================
# 8. LOGGING
# =============================================================================

validation_log_file <- file.path(
  logs_dir,
  paste0(
    "stage4_validation_",
    format(Sys.time(), "%Y%m%d_%H%M%S"),
    ".log"
  )
)

stage4_log <- function(...) {

  message_text <- paste0(
    format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S"
    ),
    " | ",
    paste(..., collapse = "")
  )

  message(message_text)

  cat(
    message_text,
    "\n",
    file = validation_log_file,
    append = TRUE
  )
}


# =============================================================================
# 9. AWS CLI HELPERS
# =============================================================================

check_aws_cli <- function() {

  aws_path <- Sys.which("aws")

  if (aws_path == "") {
    stop(
      "AWS CLI was not found in PATH.",
      call. = FALSE
    )
  }

  invisible(aws_path)
}


sync_s3_to_local <- function(
    s3_uri,
    local_directory,
    required = TRUE
) {

  if (is.null(s3_uri) || !nzchar(s3_uri)) {

    if (required) {
      stop(
        "S3 input URI has not been configured.",
        call. = FALSE
      )
    }

    stage4_log("S3 input URI not configured; skipping download.")

    return(invisible(FALSE))
  }

  check_aws_cli()

  dir.create(
    local_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stage4_log("Downloading from: ", s3_uri)

  result <- system2(
    "aws",
    args = c(
      "s3",
      "sync",
      s3_uri,
      local_directory,
      "--region",
      aws_region,
      "--only-show-errors"
    )
  )

  if (!identical(result, 0L)) {
    stop(
      "S3 download failed: ",
      s3_uri,
      call. = FALSE
    )
  }

  stage4_log("S3 download completed.")

  invisible(TRUE)
}


sync_local_to_s3 <- function(
    local_directory,
    s3_uri
) {

  if (!dir.exists(local_directory)) {
    stop(
      "Local output directory does not exist: ",
      local_directory,
      call. = FALSE
    )
  }

  if (is.null(s3_uri) || !nzchar(s3_uri)) {
    stop(
      "S3 destination URI has not been configured.",
      call. = FALSE
    )
  }

  check_aws_cli()

  stage4_log("Uploading reports to: ", s3_uri)

  result <- system2(
    "aws",
    args = c(
      "s3",
      "sync",
      local_directory,
      s3_uri,
      "--region",
      aws_region,
      "--exclude",
      "*.log",
      "--exclude",
      ".ipynb_checkpoints/*",
      "--exclude",
      "**/.ipynb_checkpoints/*",
      "--only-show-errors"
    )
  )

  if (!identical(result, 0L)) {
    stop(
      "S3 report upload failed.",
      call. = FALSE
    )
  }

  stage4_log("Report upload completed.")

  invisible(TRUE)
}


# =============================================================================
# 10. INPUT VALIDATION
# =============================================================================

validate_required_files <- function(
    files,
    description = "Required input files"
) {

  missing_files <- files[!file.exists(files)]

  if (length(missing_files) > 0) {
    stop(
      paste0(
        description,
        " are missing:\n",
        paste(missing_files, collapse = "\n")
      ),
      call. = FALSE
    )
  }

  empty_files <- files[
    file.info(files)$size <= 0
  ]

  if (length(empty_files) > 0) {
    stop(
      paste0(
        "Empty input files:\n",
        paste(empty_files, collapse = "\n")
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# =============================================================================
# 11. CONFIGURATION SUMMARY
# =============================================================================

stage4_log("==============================================")
stage4_log("STAGE 4 VALIDATION CONFIGURATION")
stage4_log("==============================================")

stage4_log("Project root: ", project_root)
stage4_log("Validation root: ", validation_root)
stage4_log("AWS region: ", aws_region)
stage4_log("Code S3: ", stage4_code_s3_uri)
stage4_log("Stage 4 output S3: ",
           ifelse(nzchar(stage4_output_s3_uri),
                  stage4_output_s3_uri,
                  "NOT CONFIGURED"))
stage4_log("Reference data S3: ",
           ifelse(nzchar(stage4_reference_s3_uri),
                  stage4_reference_s3_uri,
                  "NOT CONFIGURED"))
stage4_log("Report S3: ", stage4_reports_s3_uri)
stage4_log("Log file: ", validation_log_file)

stage4_log("Configuration loaded successfully.")
stage4_log("==============================================")

EOF
