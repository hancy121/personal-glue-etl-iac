# =============================================================================
# STAGE 4: FINAL TRAFFIC PIPELINE
# MODULE 00: PACKAGES AND CONFIGURATION
# =============================================================================


# =============================================================================
# PACKAGES
# =============================================================================

library(tidyverse)
library(lubridate)
library(tidyquant)
library(readxl)
library(janitor)
library(rsample)
library(recipes)
library(forcats)
library(fs)
library(xgboost)
library(tis)
library(stats)
library(parsnip)
library(purrr)
library(gt)


# =============================================================================
# FUNCTIONS
# =============================================================================

rsquared <- function(x, y) {

  valid_rows <- is.finite(x) & is.finite(y)

  x <- x[valid_rows]
  y <- y[valid_rows]

  if (length(x) == 0L) {
    return(NA_real_)
  }

  rss <- sum((x - y)^2)
  tss <- sum((y - mean(y))^2)

  if (!is.finite(tss) || tss == 0) {
    return(NA_real_)
  }

  1 - rss / tss
}


# =============================================================================
# ROOT PATH
# =============================================================================

project_root <- getwd()


# =============================================================================
# SAGEMAKER INPUT DIRECTORIES
# =============================================================================

reference_dir <-
  "/opt/ml/processing/input/reference_data"

data_dir <- reference_dir

stage2_dir <-
  "/opt/ml/processing/input/stage2_output"

stage3_dir <-
  "/opt/ml/processing/input/stage3_output"

previous_output_dir <-
  "/opt/ml/processing/input/previous_output"


# =============================================================================
# MODEL CONFIGURATION
# =============================================================================

# Select which Model 2 booster Stage 4 should use.
# Valid values: "production_json" or "aws_json".
# Default is production_json for the production-equivalence test.
model_source <- tolower(
  Sys.getenv("STAGE4_MODEL_SOURCE", unset = "production_json")
)

valid_model_sources <- c("production_json", "aws_json")

if (!model_source %in% valid_model_sources) {
  stop(
    paste0(
      "Invalid STAGE4_MODEL_SOURCE: ", model_source,
      ". Choose production_json or aws_json."
    ),
    call. = FALSE
  )
}

# Production Model 2 JSON (known S3 artifact).
production_model_json <- file.path(
  stage2_dir,
  "official_imputed_model_Q4_2025_update_1.2.26_v2.json"
)

production_model_s3_uri <- paste0(
  "s3://analytics-ea-ds-dev/",
  "ELASTICITY/Imputed_Traffic_Model/rds/",
  "official_imputed_model_Q4_2025_update_1.2.26_v2.json"
)

# AWS Model 2 JSON path is supplied by the SageMaker processing job.
# Set STAGE4_AWS_MODEL_JSON to the mounted file path when using aws_json.
aws_model_json <- Sys.getenv("STAGE4_AWS_MODEL_JSON", unset = "")

# Keep one common variable for Module 03 to load the selected booster.
if (identical(model_source, "production_json")) {
  imputed_model_json <- production_model_json
  imputed_model_s3_uri <- production_model_s3_uri
} else {
  if (!nzchar(aws_model_json)) {
    stop(
      paste0(
        "STAGE4_MODEL_SOURCE is aws_json, but STAGE4_AWS_MODEL_JSON is empty. ",
        "Set it to the mounted AWS Model 2 JSON file path."
      ),
      call. = FALSE
    )
  }
  imputed_model_json <- normalizePath(
    aws_model_json,
    winslash = "/",
    mustWork = FALSE
  )
  imputed_model_s3_uri <- "AWS model path supplied by STAGE4_AWS_MODEL_JSON"
}

# Module 03 currently extracts the prepared recipes object from an RDS file.
# The JSON booster does NOT contain this recipe. Supply the compatible RDS
# path separately; this dependency must be resolved before JSON-only scoring.
imputed_model_rds <- Sys.getenv("STAGE4_RECIPE_RDS", unset = "")

# Stage 2 transaction converter.
transaction_converter_file <- file.path(
  stage2_dir,
  "transaction_converter_12.09.25.rds"
)

# =============================================================================
# STAGE 3 INPUT
# =============================================================================

missing_days_input_file <- file.path(
  stage3_dir,
  "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
)


# =============================================================================
# REFERENCE DATASET PATHS
# =============================================================================

full_traffic_history_file <- file.path(
  reference_dir,
  "full_traffic_history_storehours.csv"
)

location_file <- file.path(
  reference_dir,
  "location_tbl.csv"
)

calendar_file <- file.path(
  reference_dir,
  "time_dimension_tbl.csv"
)

merch_positive_file <- file.path(
  reference_dir,
  "full_sales_and_transactions_merch_positive.csv"
)

merch_net_file <- file.path(
  reference_dir,
  "full_sales_and_transactions_merch_net.csv"
)

transactions_master_file <- file.path(
  reference_dir,
  "transactions_master.csv"
)


# =============================================================================
# PREVIOUS PRODUCTION FILES
# =============================================================================

previous_imputed_output_file <- file.path(
  previous_output_dir,
  "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"
)

previous_cds_traffic_file <- file.path(
  previous_output_dir,
  "cds_traffic.csv"
)

previous_timestamp_file <- file.path(
  previous_output_dir,
  "timestamp.rds"
)


# =============================================================================
# SAGEMAKER OUTPUT PATHS
# =============================================================================

output_dir <-
  "/opt/ml/processing/output"

rds_dir <- file.path(
  output_dir,
  "rds"
)

validation_dir <- file.path(
  output_dir,
  "validation"
)

logs_dir <- file.path(
  output_dir,
  "logs"
)


# =============================================================================
# FINAL OUTPUT FILES
# =============================================================================

imputed_output_file <- file.path(
  output_dir,
  "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"
)

imputed_output_rds <- file.path(
  rds_dir,
  "traff_tbl_complete_missing_imputed.rds"
)

cds_traffic_output_file <- file.path(
  output_dir,
  "cds_traffic.csv"
)

sandbox_update_file <- file.path(
  output_dir,
  "sandbox_traffic_update.csv"
)

timestamp_output_file <- file.path(
  output_dir,
  "timestamp.rds"
)


# =============================================================================
# CREATE OUTPUT DIRECTORIES
# =============================================================================

output_directories <- c(
  output_dir,
  rds_dir,
  validation_dir,
  logs_dir
)

invisible(
  lapply(
    output_directories,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )
)


# =============================================================================
# VALIDATE INPUT DIRECTORIES
# =============================================================================

required_input_directories <- c(
  reference_dir,
  stage2_dir,
  stage3_dir,
  previous_output_dir
)

missing_input_directories <- required_input_directories[
  !dir.exists(required_input_directories)
]

if (length(missing_input_directories) > 0L) {

  stop(
    paste0(
      "Required Stage 4 input directories are missing:\n",
      paste(
        missing_input_directories,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# REQUIRED INPUT FILES
# =============================================================================

required_reference_files <- c(
  full_traffic_history_file,
  location_file,
  calendar_file,
  merch_positive_file,
  merch_net_file,
  transactions_master_file
)

required_stage2_files <- c(
  imputed_model_json,
  transaction_converter_file
)

# Module 03 requires this file today. Keep it separate from the JSON booster.
if (nzchar(imputed_model_rds)) {
  required_stage2_files <- c(
    required_stage2_files,
    imputed_model_rds
  )
}

required_stage3_files <- c(
  missing_days_input_file
)

required_previous_output_files <- c(
  previous_imputed_output_file,
  previous_cds_traffic_file,
  previous_timestamp_file
)

required_input_files <- c(
  required_reference_files,
  required_stage2_files,
  required_stage3_files,
  required_previous_output_files
)


# =============================================================================
# VALIDATE REQUIRED INPUT FILES
# =============================================================================

missing_input_files <- required_input_files[
  !file.exists(required_input_files)
]

if (length(missing_input_files) > 0L) {

  mounted_stage2_files <- if (dir.exists(stage2_dir)) {
    list.files(
      stage2_dir,
      recursive = TRUE,
      full.names = TRUE
    )
  } else {
    character(0)
  }

  mounted_stage3_files <- if (dir.exists(stage3_dir)) {
    list.files(
      stage3_dir,
      recursive = TRUE,
      full.names = TRUE
    )
  } else {
    character(0)
  }

  stop(
    paste0(
      "Required Stage 4 input files are missing:\n",
      paste(
        missing_input_files,
        collapse = "\n"
      ),
      "\n\nFiles found under the Stage 2 mount:\n",
      if (length(mounted_stage2_files) > 0L) {
        paste(
          mounted_stage2_files,
          collapse = "\n"
        )
      } else {
        "<no Stage 2 files found>"
      },
      "\n\nFiles found under the Stage 3 mount:\n",
      if (length(mounted_stage3_files) > 0L) {
        paste(
          mounted_stage3_files,
          collapse = "\n"
        )
      } else {
        "<no Stage 3 files found>"
      }
    ),
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE INPUT FILE SIZES
# =============================================================================

input_file_information <- file.info(
  required_input_files
)

invalid_input_files <- required_input_files[
  is.na(input_file_information$size) |
    input_file_information$size <= 0
]

if (length(invalid_input_files) > 0L) {

  stop(
    paste0(
      "Required Stage 4 input files are empty or unreadable:\n",
      paste(
        invalid_input_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE SELECTED MODEL AND STAGE 2 ARTIFACT SIZES
# =============================================================================

model_json_size <- file.info(
  imputed_model_json
)$size

transaction_converter_size <- file.info(
  transaction_converter_file
)$size

if (
  is.na(model_json_size) ||
    model_json_size < 100000
) {

  stop(
    paste0(
      "The selected Model 2 JSON is missing ",
      "or unexpectedly small: ",
      imputed_model_json
    ),
    call. = FALSE
  )
}

if (
  is.na(transaction_converter_size) ||
    transaction_converter_size <= 0
) {

  stop(
    paste0(
      "The Stage 2 transaction converter is ",
      "missing or empty: ",
      transaction_converter_file
    ),
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE SELECTED MODEL JSON
# =============================================================================

selected_model_validation <- tryCatch(
  {

    model <- xgboost::xgb.load(
      imputed_model_json
    )

    if (
      !any(
        class(model) %in%
          c("xgb.Booster", "_xgb.Booster")
      )
    ) {

      stop(
        paste0(
          "Loaded object has unexpected class: ",
          paste(
            class(model),
            collapse = ", "
          )
        )
      )
    }

    model
  },
  error = function(error_condition) {

    stop(
      paste0(
        "The selected Model 2 JSON could not be loaded:\n",
        imputed_model_json,
        "\n\nReason:\n",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

rm(selected_model_validation)

invisible(gc())


# =============================================================================
# VALIDATE OUTPUT DIRECTORIES
# =============================================================================

missing_output_directories <- output_directories[
  !dir.exists(output_directories)
]

if (length(missing_output_directories) > 0L) {

  stop(
    paste0(
      "Stage 4 output directories could not be created:\n",
      paste(
        missing_output_directories,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# DEBUG INFORMATION
# =============================================================================

message("---------------------------------------")
message("STAGE 4 FINAL TRAFFIC PIPELINE")
message("---------------------------------------")

message(
  "Project Root: ",
  project_root
)

message(
  "Reference Directory: ",
  reference_dir
)

message(
  "Stage 2 Artifact Directory: ",
  stage2_dir
)

message(
  "Stage 3 Directory: ",
  stage3_dir
)

message(
  "Previous Output Directory: ",
  previous_output_dir
)

message(
  "Output Directory: ",
  output_dir
)

message(
  "RDS Directory: ",
  rds_dir
)

message(
  "Validation Directory: ",
  validation_dir
)

message(
  "Logs Directory: ",
  logs_dir
)


# =============================================================================
# STAGE 2 ARTIFACT SUMMARY
# =============================================================================

message("---------------------------------------")
message("STAGE 2 PRODUCTION ARTIFACTS")
message("---------------------------------------")

message(
  "Selected Model Source: ",
  model_source
)

message(
  "Selected Model S3 URI / Location: ",
  imputed_model_s3_uri
)

message(
  "Selected Model JSON: ",
  imputed_model_json
)

message(
  "Selected Model JSON Exists: ",
  file.exists(imputed_model_json)
)

message(
  "Production Model JSON Size: ",
  format(
    model_json_size,
    big.mark = ",",
    scientific = FALSE
  ),
  " bytes"
)

message(
  "Production Model JSON MD5: ",
  unname(
    tools::md5sum(
      imputed_model_json
    )
  )
)

message(
  "Prepared Recipe RDS (required by current Module 03): ",
  if (nzchar(imputed_model_rds)) imputed_model_rds else "NOT CONFIGURED"
)

message(
  "Transaction Converter: ",
  transaction_converter_file
)

message(
  "Transaction Converter Exists: ",
  file.exists(
    transaction_converter_file
  )
)

message(
  "Transaction Converter Size: ",
  format(
    transaction_converter_size,
    big.mark = ",",
    scientific = FALSE
  ),
  " bytes"
)


# =============================================================================
# STAGE 3 INPUT SUMMARY
# =============================================================================

message("---------------------------------------")
message("STAGE 3 APPROVED INPUT")
message("---------------------------------------")

message(
  "Stage 3 Input File: ",
  missing_days_input_file
)

message(
  "Stage 3 Output Exists: ",
  file.exists(
    missing_days_input_file
  )
)

message(
  "Stage 3 Output Size: ",
  format(
    file.info(
      missing_days_input_file
    )$size,
    big.mark = ",",
    scientific = FALSE
  ),
  " bytes"
)


# =============================================================================
# PREVIOUS PRODUCTION INPUT SUMMARY
# =============================================================================

message("---------------------------------------")
message("PREVIOUS PRODUCTION INPUTS")
message("---------------------------------------")

message(
  "Previous Imputed Output: ",
  previous_imputed_output_file
)

message(
  "Previous Imputed Output Exists: ",
  file.exists(
    previous_imputed_output_file
  )
)

message(
  "Previous CDS Traffic: ",
  previous_cds_traffic_file
)

message(
  "Previous CDS Traffic Exists: ",
  file.exists(
    previous_cds_traffic_file
  )
)

message(
  "Previous Timestamp: ",
  previous_timestamp_file
)

message(
  "Previous Timestamp Exists: ",
  file.exists(
    previous_timestamp_file
  )
)


# =============================================================================
# LIST MOUNTED INPUT FILES
# =============================================================================

message("---------------------------------------")
message("MOUNTED INPUT FILES")
message("---------------------------------------")

message("Reference files:")

print(
  list.files(
    reference_dir,
    recursive = TRUE,
    full.names = FALSE
  )
)

message("Stage 2 production artifacts:")

print(
  list.files(
    stage2_dir,
    recursive = TRUE,
    full.names = FALSE
  )
)

message("Stage 3 files:")

print(
  list.files(
    stage3_dir,
    recursive = TRUE,
    full.names = FALSE
  )
)

message("Previous production files:")

print(
  list.files(
    previous_output_dir,
    recursive = TRUE,
    full.names = FALSE
  )
)


# =============================================================================
# FINAL CONFIGURATION VALIDATION
# =============================================================================

message("---------------------------------------")
message("STAGE 4 INPUT VALIDATION PASSED")
message("---------------------------------------")

message(
  "Selected Model 2 JSON validated: ",
  imputed_model_json
)

message(
  "Transaction converter validated: ",
  transaction_converter_file
)

message(
  "Stage 3 final CSV validated: ",
  missing_days_input_file
)

message(
  "Previous production inputs validated."
)

if (!nzchar(imputed_model_rds)) {
  message(
    "WARNING: Module 03 still requires a prepared recipe RDS. ",
    "Set STAGE4_RECIPE_RDS before running the current Module 03."
  )
} else {
  message(
    "Prepared recipe RDS path configured. Confirm it is compatible with the selected JSON model."
  )
}

message(
  "Module 00 configuration checks completed."
)
