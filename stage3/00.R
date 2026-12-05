# =============================================================================
# STAGE 3: DAILY MISSING-DAYS IMPUTATION
# MODULE 00: PACKAGES AND CONFIGURATION
# AWS SAGEMAKER
#
# MODEL CONTRACT
# Stage 3 loads the complete Stage 1 parsnip model_fit RDS.
# Stage 3 uses the Stage 1 prepared recipe RDS.
# Stage 3 uses the Stage 1 transaction converter RDS.
# Stage 3 does not require or load a UBJ model.
# =============================================================================

message("========================================")
message("STAGE 3 CONFIGURATION STARTED")
message("========================================")


# =============================================================================
# PIPELINE NODE INFORMATION
# =============================================================================

pipeline_module_name <- toupper(
  trimws(
    Sys.getenv(
      "PIPELINE_MODULE_NAME",
      unset = "MODULE_00"
    )
  )
)

pipeline_execution_id <- trimws(
  Sys.getenv(
    "PIPELINE_EXECUTION_ID",
    unset = "LOCAL_OR_UNSPECIFIED"
  )
)

# Capture the actual execution date independently from the input data date.
pipeline_run_timestamp <- Sys.time()
pipeline_run_date <- as.Date(pipeline_run_timestamp)

# SageMaker pipeline parameter: BusinessDate (String).
# The ProcessingStep should pass it into the container as an environment
# variable. Keep fallback names for compatibility with existing deployments.
stage3_business_date <- trimws(
  Sys.getenv(
    "BusinessDate",
    unset = Sys.getenv(
      "BUSINESS_DATE",
      unset = Sys.getenv(
        "STAGE3_BUSINESS_DATE",
        unset = "AUTO"
      )
    )
  )
)

if (!nzchar(stage3_business_date)) {
  stage3_business_date <- "AUTO"
}

stage3_business_date_is_auto <- (
  toupper(stage3_business_date) == "AUTO"
)

# Validate an explicitly supplied date. AUTO is resolved against the
# imported input data in a later module; it is NOT replaced with Sys.Date().
if (!stage3_business_date_is_auto) {

  parsed_business_date <- suppressWarnings(
    as.Date(
      stage3_business_date,
      format = "%Y-%m-%d"
    )
  )

  if (
    is.na(parsed_business_date) ||
    format(parsed_business_date, "%Y-%m-%d") != stage3_business_date
  ) {
    stop(
      paste0(
        "BusinessDate must be AUTO or YYYY-MM-DD. Received: ",
        stage3_business_date
      ),
      call. = FALSE
    )
  }
}

message("Pipeline module: ", pipeline_module_name)
message("Pipeline execution ID: ", pipeline_execution_id)
message("Pipeline run timestamp: ", pipeline_run_timestamp)
message("Pipeline run date: ", pipeline_run_date)
message("BusinessDate parameter: ", stage3_business_date)
message("BusinessDate is AUTO: ", stage3_business_date_is_auto)


# =============================================================================
# REQUIRED R PACKAGES
# =============================================================================

required_stage3_packages <- c(
  "tidyverse",
  "lubridate",
  "parsnip",
  "janitor",
  "recipes",
  "xgboost",
  "tis",
  "data.table",
  "jsonlite",
  "openxlsx"
)

installed_package_status <- vapply(
  required_stage3_packages,
  requireNamespace,
  logical(1),
  quietly = TRUE
)

missing_stage3_packages <- required_stage3_packages[
  !installed_package_status
]

if (length(missing_stage3_packages) > 0L) {
  stop(
    paste0(
      "Required Stage 3 R package(s) are not installed:\n",
      paste(
        missing_stage3_packages,
        collapse = "\n"
      ),
      "\n\nUpdate the Stage 3 container image before running the pipeline."
    ),
    call. = FALSE
  )
}

message(
  "Required R packages are installed: ",
  paste(
    required_stage3_packages,
    collapse = ", "
  )
)


# =============================================================================
# LOAD COMMON PACKAGES
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(parsnip)
  library(janitor)
  library(recipes)
  library(xgboost)
  library(tis)
  library(data.table)
  library(jsonlite)
  library(openxlsx)
})

message("Common Stage 3 packages loaded successfully")


# =============================================================================
# COMMON HELPERS
# =============================================================================

read_boolean_environment <- function(
  variable_name,
  default_value = FALSE
) {

  default_text <- if (
    isTRUE(default_value)
  ) {
    "true"
  } else {
    "false"
  }

  raw_value <- tolower(
    trimws(
      Sys.getenv(
        variable_name,
        unset = default_text
      )
    )
  )

  if (
    raw_value %in%
      c(
        "true",
        "1",
        "yes",
        "y"
      )
  ) {
    return(TRUE)
  }

  if (
    raw_value %in%
      c(
        "false",
        "0",
        "no",
        "n",
        ""
      )
  ) {
    return(FALSE)
  }

  stop(
    paste0(
      variable_name,
      " must be one of true, false, 1, 0, yes, no, y, or n. ",
      "Received: ",
      raw_value
    ),
    call. = FALSE
  )
}


validate_scalar_path <- function(
  path_value,
  path_name
) {

  if (
    !is.character(path_value) ||
    length(path_value) != 1L ||
    is.na(path_value) ||
    !nzchar(path_value)
  ) {
    stop(
      paste0(
        path_name,
        " must be one non-empty character path."
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


validate_required_columns <- function(
  data,
  required_columns,
  object_name
) {

  missing_columns <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      paste0(
        object_name,
        " is missing required column(s): ",
        paste(
          missing_columns,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


standardize_stage3_date <- function(values) {

  data.table::as.IDate(
    substr(
      as.character(values),
      1L,
      10L
    )
  )
}


write_rds_safely <- function(
  object,
  output_path
) {

  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  saveRDS(
    object,
    temporary_path,
    compress = TRUE
  )

  temporary_information <- file.info(
    temporary_path
  )

  if (
    !file.exists(temporary_path) ||
    is.na(temporary_information$size) ||
    temporary_information$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary RDS output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (!file.rename(
    temporary_path,
    output_path
  )) {
    unlink(
      temporary_path,
      force = TRUE
    )

    stop(
      paste0(
        "Failed to create RDS output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  invisible(output_path)
}


write_json_safely <- function(
  object,
  output_path
) {

  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  jsonlite::write_json(
    object,
    path = temporary_path,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null"
  )

  temporary_information <- file.info(
    temporary_path
  )

  if (
    !file.exists(temporary_path) ||
    is.na(temporary_information$size) ||
    temporary_information$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary JSON output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (!file.rename(
    temporary_path,
    output_path
  )) {
    unlink(
      temporary_path,
      force = TRUE
    )

    stop(
      paste0(
        "Failed to create JSON output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  invisible(output_path)
}


# =============================================================================
# FORCE REPORT PARAMETERS
# =============================================================================

force_weekly_validation <- read_boolean_environment(
  "FORCE_WEEKLY_VALIDATION",
  FALSE
)

force_monthly_validation <- read_boolean_environment(
  "FORCE_MONTHLY_VALIDATION",
  FALSE
)

message(
  "Force weekly validation: ",
  force_weekly_validation
)

message(
  "Force monthly validation: ",
  force_monthly_validation
)


# =============================================================================
# SAGEMAKER ROOT PATHS
# =============================================================================

project_root <- Sys.getenv(
  "PROJECT_ROOT",
  unset = "/opt/ml/processing/input/runtime-code"
)

data_dir <- Sys.getenv(
  "DATA_DIR",
  unset = "/opt/ml/processing/input/reference_data"
)

stage1_dir <- Sys.getenv(
  "STAGE1_DIR",
  unset = "/opt/ml/processing/input/stage1_output"
)

prior_rds_dir <- Sys.getenv(
  "PRIOR_RDS_DIR",
  unset = "/opt/ml/processing/input/prior-rds"
)

configuration_input_dir <- Sys.getenv(
  "CONFIGURATION_INPUT_DIR",
  unset = "/opt/ml/processing/input/configuration"
)

stage3_final_input_dir <- Sys.getenv(
  "STAGE3_FINAL_INPUT_DIR",
  unset = "/opt/ml/processing/input/stage3-final"
)

validation_input_dir <- Sys.getenv(
  "VALIDATION_INPUT_DIR",
  unset = "/opt/ml/processing/input/validation"
)

output_dir <- Sys.getenv(
  "OUTPUT_DIR",
  unset = "/opt/ml/processing/output"
)


# =============================================================================
# VALIDATE ROOT PATHS
# =============================================================================

configured_root_paths <- list(
  project_root = project_root,
  data_dir = data_dir,
  stage1_dir = stage1_dir,
  prior_rds_dir = prior_rds_dir,
  configuration_input_dir = configuration_input_dir,
  stage3_final_input_dir = stage3_final_input_dir,
  validation_input_dir = validation_input_dir,
  output_dir = output_dir
)

invisible(
  lapply(
    names(configured_root_paths),
    function(path_name) {
      validate_scalar_path(
        configured_root_paths[[path_name]],
        path_name
      )
    }
  )
)


# =============================================================================
# REFERENCE DATASET PATHS
# =============================================================================

traffic_history_file <- Sys.getenv(
  "TRAFFIC_HISTORY_FILE",
  unset = file.path(
    data_dir,
    "full_traffic_history_storehours.csv"
  )
)

location_file <- Sys.getenv(
  "LOCATION_FILE",
  unset = file.path(
    data_dir,
    "location_tbl.csv"
  )
)

calendar_file <- Sys.getenv(
  "CALENDAR_FILE",
  unset = file.path(
    data_dir,
    "time_dimension_tbl.csv"
  )
)

merch_positive_file <- Sys.getenv(
  "MERCH_POSITIVE_FILE",
  unset = file.path(
    data_dir,
    "full_sales_and_transactions_merch_positive.csv"
  )
)


# =============================================================================
# STAGE 1 ARTIFACT DIRECTORIES
# =============================================================================

stage1_model_dir <- Sys.getenv(
  "STAGE1_MODEL_DIR",
  unset = file.path(
    stage1_dir,
    "model"
  )
)

stage1_rds_dir <- Sys.getenv(
  "STAGE1_RDS_DIR",
  unset = file.path(
    stage1_dir,
    "rds"
  )
)


# =============================================================================
# STAGE 1 OFFICIAL ARTIFACT PATHS
#
# Stage 3 uses:
# 1. Complete parsnip model_fit RDS
# 2. Prepared training recipe RDS
# 3. Transaction converter RDS
#
# UBJ is not required.
# =============================================================================

stage1_model_rds <- Sys.getenv(
  "STAGE1_MODEL_RDS",
  unset = file.path(
    stage1_model_dir,
    "official_missing_days_model_merch_Q4_2026.rds"
  )
)

stage1_recipe_rds <- Sys.getenv(
  "STAGE1_RECIPE_RDS",
  unset = file.path(
    stage1_model_dir,
    "missing_days_recipe_prep.rds"
  )
)


# =============================================================================
# DOWNLOAD THE MATCHED STAGE 1 MODEL AND RECIPE FROM S3
#
# Both artifacts must come from the same Stage 1 execution:
# nw9xdmgnb0fz / module07model-tuning / model
#
# The SageMaker Processing execution role must have s3:GetObject access.
# AWS CLI must be available in the Stage 3 container.
# =============================================================================

stage1_artifact_s3_prefix <- Sys.getenv(
  "STAGE1_ARTIFACT_S3_PREFIX",
  unset = paste0(
    "s3://analytics-ea-ds-dev/",
    "ELASTICITY/Traffic_Model_Backfill/",
    "yearly-runs/nw9xdmgnb0fz/",
    "module07model-tuning/model/"
  )
)

stage1_model_s3_uri <- paste0(
  sub("/+$", "", stage1_artifact_s3_prefix),
  "/official_missing_days_model_merch_Q4_2026.rds"
)

stage1_recipe_s3_uri <- paste0(
  sub("/+$", "", stage1_artifact_s3_prefix),
  "/missing_days_recipe_prep.rds"
)

download_stage1_artifacts <- read_boolean_environment(
  "DOWNLOAD_STAGE1_ARTIFACTS",
  default_value = TRUE
)

if (isTRUE(download_stage1_artifacts)) {

  dir.create(
    stage1_model_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!nzchar(Sys.which("aws"))) {
    stop(
      paste0(
        "AWS CLI was not found in the Stage 3 Processing container. ",
        "Cannot download Stage 1 artifacts. Install AWS CLI in the image ",
        "or configure the pipeline to mount the S3 artifacts as ProcessingInput."
      ),
      call. = FALSE
    )
  }

  download_one_stage1_artifact <- function(
    source_uri,
    destination_path,
    artifact_label
  ) {

    message(
      "Downloading ",
      artifact_label,
      " from: ",
      source_uri
    )

    download_status <- system2(
      "aws",
      args = c(
        "s3",
        "cp",
        source_uri,
        destination_path
      ),
      stdout = "",
      stderr = ""
    )

    if (!identical(download_status, 0L)) {
      stop(
        paste0(
          "Failed to download ",
          artifact_label,
          ". AWS CLI exit status: ",
          download_status,
          "\nSource: ",
          source_uri,
          "\nDestination: ",
          destination_path
        ),
        call. = FALSE
      )
    }

    if (
      !file.exists(destination_path) ||
      is.na(file.info(destination_path)$size) ||
      file.info(destination_path)$size <= 0
    ) {
      stop(
        paste0(
          artifact_label,
          " download completed but the local file is missing or empty: ",
          destination_path
        ),
        call. = FALSE
      )
    }

    message(
      artifact_label,
      " downloaded. Bytes: ",
      format(file.info(destination_path)$size, big.mark = ",")
    )

    invisible(destination_path)
  }

  download_one_stage1_artifact(
    stage1_model_s3_uri,
    stage1_model_rds,
    "Stage 1 model RDS"
  )

  download_one_stage1_artifact(
    stage1_recipe_s3_uri,
    stage1_recipe_rds,
    "Stage 1 prepared recipe RDS"
  )
}


stage1_transaction_converter <- Sys.getenv(
  "STAGE1_TRANSACTION_CONVERTER",
  unset = file.path(
    stage1_rds_dir,
    "transaction_converter_2.2.26.rds"
  )
)


# =============================================================================
# MODEL CONTRACT ALIASES
#
# These names provide a consistent RDS model contract for downstream modules.
# No UBJ path is defined or required.
# =============================================================================

missing_days_model_rds <- stage1_model_rds
missing_days_recipe_prep_rds <- stage1_recipe_rds
transaction_converter_rds <- stage1_transaction_converter

model_file <- stage1_model_rds
model_rds_file <- stage1_model_rds

recipe_file <- stage1_recipe_rds
recipe_rds_file <- stage1_recipe_rds

transaction_converter_file <- stage1_transaction_converter


# =============================================================================
# STAGE 3 OUTPUT DIRECTORIES
# =============================================================================

rds_dir <- Sys.getenv(
  "RDS_DIR",
  unset = file.path(
    output_dir,
    "rds"
  )
)

validation_dir <- Sys.getenv(
  "VALIDATION_DIR",
  unset = file.path(
    output_dir,
    "validation"
  )
)

final_output_dir <- Sys.getenv(
  "FINAL_OUTPUT_DIR",
  unset = file.path(
    output_dir,
    "final"
  )
)

reports_dir <- Sys.getenv(
  "REPORTS_DIR",
  unset = file.path(
    output_dir,
    "reports"
  )
)

daily_report_dir <- Sys.getenv(
  "DAILY_REPORT_DIR",
  unset = file.path(
    reports_dir,
    "daily"
  )
)

weekly_report_dir <- Sys.getenv(
  "WEEKLY_REPORT_DIR",
  unset = file.path(
    reports_dir,
    "weekly"
  )
)

monthly_report_dir <- Sys.getenv(
  "MONTHLY_REPORT_DIR",
  unset = file.path(
    reports_dir,
    "monthly"
  )
)

module_00_output_dir <- Sys.getenv(
  "MODULE_00_OUTPUT_DIR",
  unset = file.path(
    output_dir,
    "packages-and-configuration"
  )
)


# =============================================================================
# STAGE 3 FINAL OUTPUT PATHS
# =============================================================================

stage3_output_file <- Sys.getenv(
  "STAGE3_OUTPUT_FILE",
  unset = file.path(
    final_output_dir,
    "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
  )
)

stage3_output_rds <- Sys.getenv(
  "STAGE3_OUTPUT_RDS",
  unset = file.path(
    rds_dir,
    "traff_tbl_all_w_missing.rds"
  )
)


# =============================================================================
# COMMON INTERMEDIATE RDS PATHS
# =============================================================================

full_traffic_history_rds <- Sys.getenv(
  "FULL_TRAFFIC_HISTORY_RDS",
  unset = file.path(
    rds_dir,
    "full_traffic_history.rds"
  )
)

traffic_locations_rds <- Sys.getenv(
  "TRAFFIC_LOCATIONS_RDS",
  unset = file.path(
    rds_dir,
    "traff_locs_tbl.rds"
  )
)

time_dimension_rds <- Sys.getenv(
  "TIME_DIMENSION_RDS",
  unset = file.path(
    rds_dir,
    "time_dimension_tbl.rds"
  )
)

sales_rds <- Sys.getenv(
  "SALES_RDS",
  unset = file.path(
    rds_dir,
    "sales.rds"
  )
)

transactions_rds <- Sys.getenv(
  "TRANSACTIONS_RDS",
  unset = file.path(
    rds_dir,
    "transactions.rds"
  )
)

prepared_scoring_data_rds <- Sys.getenv(
  "PREPARED_SCORING_DATA_RDS",
  unset = file.path(
    rds_dir,
    "prepared_scoring_data.rds"
  )
)

model_prediction_rds <- Sys.getenv(
  "MODEL_PREDICTION_RDS",
  unset = file.path(
    rds_dir,
    "model_prediction.rds"
  )
)


# =============================================================================
# VALIDATION OUTPUT PATHS
# =============================================================================

daily_validation_result_file <- Sys.getenv(
  "DAILY_VALIDATION_RESULT_FILE",
  unset = file.path(
    validation_dir,
    "daily_validation_result.rds"
  )
)

daily_validation_status_file <- Sys.getenv(
  "DAILY_VALIDATION_STATUS_FILE",
  unset = file.path(
    validation_dir,
    "daily_validation_status.json"
  )
)

reporting_readiness_file <- Sys.getenv(
  "REPORTING_READINESS_FILE",
  unset = file.path(
    validation_dir,
    "reporting_readiness.json"
  )
)

reporting_readiness_rds_file <- Sys.getenv(
  "REPORTING_READINESS_RDS_FILE",
  unset = file.path(
    validation_dir,
    "reporting_readiness.rds"
  )
)

weekly_validation_result_file <- Sys.getenv(
  "WEEKLY_VALIDATION_RESULT_FILE",
  unset = file.path(
    validation_dir,
    "weekly_validation_result.rds"
  )
)

weekly_validation_status_file <- Sys.getenv(
  "WEEKLY_VALIDATION_STATUS_FILE",
  unset = file.path(
    validation_dir,
    "weekly_validation_status.json"
  )
)

monthly_validation_result_file <- Sys.getenv(
  "MONTHLY_VALIDATION_RESULT_FILE",
  unset = file.path(
    validation_dir,
    "monthly_validation_result.rds"
  )
)

monthly_validation_status_file <- Sys.getenv(
  "MONTHLY_VALIDATION_STATUS_FILE",
  unset = file.path(
    validation_dir,
    "monthly_validation_status.json"
  )
)


# =============================================================================
# REPORT OUTPUT PATHS
# =============================================================================

daily_report_latest_file <- Sys.getenv(
  "DAILY_REPORT_LATEST_FILE",
  unset = file.path(
    daily_report_dir,
    "stage3_daily_validation_latest.xlsx"
  )
)

weekly_report_latest_file <- Sys.getenv(
  "WEEKLY_REPORT_LATEST_FILE",
  unset = file.path(
    weekly_report_dir,
    "stage3_weekly_latest.xlsx"
  )
)

monthly_report_latest_file <- Sys.getenv(
  "MONTHLY_REPORT_LATEST_FILE",
  unset = file.path(
    monthly_report_dir,
    "stage3_monthly_latest.xlsx"
  )
)


# =============================================================================
# CREATE OUTPUT DIRECTORIES
# =============================================================================

required_output_directories <- unique(
  c(
    output_dir,
    rds_dir,
    validation_dir,
    final_output_dir,
    reports_dir,
    daily_report_dir,
    weekly_report_dir,
    monthly_report_dir,
    module_00_output_dir
  )
)

for (
  required_directory in
  required_output_directories
) {

  validate_scalar_path(
    required_directory,
    "required_directory"
  )

  dir.create(
    required_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(required_directory)) {
    stop(
      paste0(
        "Unable to create or access output directory:\n",
        required_directory
      ),
      call. = FALSE
    )
  }
}

message("Stage 3 output directories check complete")


# =============================================================================
# MODULE 00 CONFIGURATION OUTPUTS
# =============================================================================

module_00_configuration_rds <- file.path(
  module_00_output_dir,
  "stage3_configuration.rds"
)

module_00_configuration_json <- file.path(
  module_00_output_dir,
  "stage3_configuration.json"
)

module_00_success_file <- file.path(
  module_00_output_dir,
  "_SUCCESS"
)


# =============================================================================
# CONFIGURATION MANIFEST
# =============================================================================

stage3_configuration_manifest <- list(
  stage =
    "STAGE3",

  module =
    "MODULE_00",

  model_contract =
    "PARSNIP_MODEL_FIT_RDS_WITH_PREPARED_RECIPE_RDS",

  ubj_required =
    FALSE,

  pipeline_module_name =
    pipeline_module_name,

  pipeline_execution_id =
    pipeline_execution_id,

  stage3_business_date =
    stage3_business_date,

  stage3_business_date_is_auto =
    stage3_business_date_is_auto,

  pipeline_run_timestamp =
    as.character(pipeline_run_timestamp),

  pipeline_run_date =
    as.character(pipeline_run_date),

  # The actual maximum input date is determined after data import in Module 01.
  latest_input_date =
    NA_character_,

  latest_input_date_status =
    "TO_BE_RESOLVED_IN_MODULE_01",

  force_weekly_validation =
    force_weekly_validation,

  force_monthly_validation =
    force_monthly_validation,

  project_root =
    project_root,

  data_dir =
    data_dir,

  stage1_dir =
    stage1_dir,

  prior_rds_dir =
    prior_rds_dir,

  output_dir =
    output_dir,

  rds_dir =
    rds_dir,

  validation_dir =
    validation_dir,

  final_output_dir =
    final_output_dir,

  reports_dir =
    reports_dir,

  daily_report_dir =
    daily_report_dir,

  weekly_report_dir =
    weekly_report_dir,

  monthly_report_dir =
    monthly_report_dir,

  traffic_history_file =
    traffic_history_file,

  location_file =
    location_file,

  calendar_file =
    calendar_file,

  merch_positive_file =
    merch_positive_file,

  stage1_model_rds =
    stage1_model_rds,

  stage1_recipe_rds =
    stage1_recipe_rds,

  stage1_transaction_converter =
    stage1_transaction_converter,

  stage3_output_file =
    stage3_output_file,

  stage3_output_rds =
    stage3_output_rds,

  created_at =
    as.character(
      Sys.time()
    )
)


# =============================================================================
# SAVE MODULE 00 CONFIGURATION OUTPUTS
# =============================================================================

write_rds_safely(
  stage3_configuration_manifest,
  module_00_configuration_rds
)

write_json_safely(
  stage3_configuration_manifest,
  module_00_configuration_json
)

if (file.exists(module_00_success_file)) {
  unlink(
    module_00_success_file,
    force = TRUE
  )
}

writeLines(
  c(
    "STAGE3 MODULE 00 COMPLETE",
    paste0(
      "PIPELINE_EXECUTION_ID=",
      pipeline_execution_id
    ),
    paste0(
      "PIPELINE_MODULE_NAME=",
      pipeline_module_name
    ),
    paste0(
      "MODEL_CONTRACT=PARSNIP_MODEL_FIT_RDS_WITH_PREPARED_RECIPE_RDS"
    ),
    paste0(
      "UBJ_REQUIRED=FALSE"
    ),
    paste0(
      "PIPELINE_RUN_DATE=",
      pipeline_run_date
    ),
    paste0(
      "BUSINESS_DATE_PARAMETER=",
      stage3_business_date
    ),
    paste0(
      "BUSINESS_DATE_IS_AUTO=",
      stage3_business_date_is_auto
    ),
    "LATEST_INPUT_DATE=TO_BE_RESOLVED_IN_MODULE_01",
    paste0(
      "CREATED_AT=",
      Sys.time()
    )
  ),
  con = module_00_success_file
)

required_module_00_outputs <- c(
  module_00_configuration_rds,
  module_00_configuration_json,
  module_00_success_file
)

missing_module_00_outputs <- required_module_00_outputs[
  !file.exists(required_module_00_outputs)
]

if (length(missing_module_00_outputs) > 0L) {
  stop(
    paste0(
      "Module 00 output file(s) were not created:\n",
      paste(
        missing_module_00_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

module_00_output_information <- file.info(
  required_module_00_outputs
)

empty_module_00_outputs <- required_module_00_outputs[
  is.na(module_00_output_information$size) |
    module_00_output_information$size <= 0
]

if (length(empty_module_00_outputs) > 0L) {
  stop(
    paste0(
      "Module 00 output file(s) are empty:\n",
      paste(
        empty_module_00_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# FINAL CONFIGURATION SUMMARY
# =============================================================================

message("")
message("========================================")
message("STAGE 3 CONFIGURATION COMPLETE")
message("========================================")

message(
  "Model contract: PARSNIP MODEL_FIT RDS"
)

message(
  "UBJ required: FALSE"
)

message(
  "Prepared recipe required: TRUE"
)

message(
  "Transaction converter required: TRUE"
)

message(
  "Project root: ",
  project_root
)

message(
  "Reference data directory: ",
  data_dir
)

message(
  "Stage 1 directory: ",
  stage1_dir
)

message(
  "Stage 1 model RDS: ",
  stage1_model_rds
)

message(
  "Stage 1 prepared recipe RDS: ",
  stage1_recipe_rds
)

message(
  "Stage 1 transaction converter RDS: ",
  stage1_transaction_converter
)

message(
  "Output directory: ",
  output_dir
)

message(
  "Pipeline run date: ",
  pipeline_run_date
)

message(
  "BusinessDate parameter: ",
  stage3_business_date
)

message(
  "BusinessDate automatic mode: ",
  stage3_business_date_is_auto
)

message(
  "Latest input date: Resolved in Module 01 after data import"
)

message(
  "RDS directory: ",
  rds_dir
)

message(
  "Validation directory: ",
  validation_dir
)

message(
  "Final output directory: ",
  final_output_dir
)

message(
  "Reports directory: ",
  reports_dir
)

message(
  "Configuration RDS: ",
  module_00_configuration_rds
)

message(
  "Configuration JSON: ",
  module_00_configuration_json
)

message(
  "Success marker: ",
  module_00_success_file
)

message("MODULE 00 COMPLETE")
