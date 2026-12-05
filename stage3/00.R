# =============================================================================
# STAGE 3: DAILY MISSING-DAYS IMPUTATION
# MODULE 00: PACKAGES AND CONFIGURATION
# AWS S3 / SAGEMAKER PROCESSING ENVIRONMENT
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
# CREATE OUTPUT DIRECTORIES
# =============================================================================

required_output_directories <- unique(
  c(
    output_dir,
    rds_dir,
    final_output_dir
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
# FINAL CONFIGURATION SUMMARY
# =============================================================================

message("")
message("========================================")
message("STAGE 3 MODULE 00 CONFIGURATION COMPLETE")
message("========================================")
message("Model contract: PARSNIP MODEL_FIT RDS")
message("Prepared recipe required: TRUE")
message("Transaction converter required: TRUE")
message("UBJ required: FALSE")
message("Reference data directory: ", data_dir)
message("Stage 1 model RDS: ", stage1_model_rds)
message("Stage 1 prepared recipe RDS: ", stage1_recipe_rds)
message("Stage 1 transaction converter RDS: ", stage1_transaction_converter)
message("Output directory: ", output_dir)
message("RDS directory: ", rds_dir)
message("Final output directory: ", final_output_dir)
message("MODULE 00 COMPLETE")
