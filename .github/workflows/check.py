# =============================================================================
# STAGE 4: FINAL TRAFFIC PIPELINE
# PACKAGES AND CONFIGURATION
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

  rss <- sum(
    (x - y)^2
  )

  tss <- sum(
    (y - mean(y))^2
  )

  if (
    !is.finite(tss) ||
    tss == 0
  ) {
    return(NA_real_)
  }

  1 - rss / tss
}


# =============================================================================
# PATH CONFIGURATION
# =============================================================================

project_root <- getwd()


# =============================================================================
# SAGEMAKER INPUT PATHS
# =============================================================================


# -----------------------------------------------------------------------------
# REFERENCE DATA
# -----------------------------------------------------------------------------

reference_dir <-
  "/opt/ml/processing/input/reference_data"

data_dir <- reference_dir


# -----------------------------------------------------------------------------
# STAGE 2 APPROVED ARTIFACTS
# -----------------------------------------------------------------------------
#
# SageMaker mounts this Stage 2 S3 prefix:
#
# s3://analytics-ea-ds-dev/
# ELASTICITY/Imputed_Traffic_Model/
# runs/0usp5hhs61am/output/
#
# Local container destination:
#
# /opt/ml/processing/input/stage2_output
#
# The mounted prefix preserves the following subdirectories:
#
# stage2_output/model/  (prepared recipe)
# stage2_output/rds/    (transaction converter)
#
# The canonical model RDS is mounted separately from:
# s3://analytics-ea-ds-dev/ELASTICITY/Imputed_Traffic_Model/rds/
# -----------------------------------------------------------------------------

stage2_dir <-
  "/opt/ml/processing/input/stage2_output"

stage2_model_dir <- file.path(
  stage2_dir,
  "model"
)

stage2_rds_dir <- file.path(
  stage2_dir,
  "rds"
)

# Shared, canonical Stage 2 model artifact.
# The SageMaker Pipeline must mount this S3 prefix at this local path:
# s3://analytics-ea-ds-dev/ELASTICITY/Imputed_Traffic_Model/rds/
# Local ProcessingInput destination:
# /opt/ml/processing/input/stage2_shared_model/
stage2_shared_model_dir <-
  "/opt/ml/processing/input/stage2_shared_model"


# -----------------------------------------------------------------------------
# STAGE 3 APPROVED OUTPUT
# -----------------------------------------------------------------------------
#
# SageMaker mounts this exact S3 object:
#
# s3://analytics-ea-ds-dev/
# ELASTICITY/Missing_Days_Imputation/output/output/
# traff_tbl_all_w_missing_merch_3.21_w_FY25.csv
#
# Local container destination:
#
# /opt/ml/processing/input/stage3_output
# -----------------------------------------------------------------------------

stage3_dir <-
  "/opt/ml/processing/input/stage3_output"


# -----------------------------------------------------------------------------
# PREVIOUS PRODUCTION OUTPUT
# -----------------------------------------------------------------------------

previous_output_dir <-
  "/opt/ml/processing/input/previous_output"


# =============================================================================
# STAGE 2 ARTIFACTS
# =============================================================================


# -----------------------------------------------------------------------------
# IMPUTED TRAFFIC MODEL RDS WRAPPER
# -----------------------------------------------------------------------------

imputed_model_rds <- file.path(
  stage2_shared_model_dir,
  "official_imputed_model_Q4_2025_update_1.2.26.rds"
)


# -----------------------------------------------------------------------------
# PREPARED RECIPE
# -----------------------------------------------------------------------------

imputed_recipe_rds <- file.path(
  stage2_model_dir,
  "imputed_traffic_recipe_prep.rds"
)


# -----------------------------------------------------------------------------
# TRANSACTION CONVERTER
# -----------------------------------------------------------------------------

transaction_converter_file <- file.path(
  stage2_rds_dir,
  "transaction_converter.rds"
)


# =============================================================================
# STAGE 3 INPUT
# =============================================================================
#
# Do not place an s3:// URI here.
#
# SageMaker downloads the exact Stage 3 S3 object into stage3_dir.
# The R modules read the downloaded local file.
# =============================================================================

missing_days_input_file <- file.path(
  stage3_dir,
  "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
)


# =============================================================================
# REFERENCE DATASET PATHS
# =============================================================================


# -----------------------------------------------------------------------------
# TRAFFIC HISTORY
# -----------------------------------------------------------------------------

full_traffic_history_file <- file.path(
  reference_dir,
  "full_traffic_history_storehours.csv"
)


# -----------------------------------------------------------------------------
# LOCATION DATA
# -----------------------------------------------------------------------------

location_file <- file.path(
  reference_dir,
  "location_tbl.csv"
)


# -----------------------------------------------------------------------------
# FISCAL CALENDAR
# -----------------------------------------------------------------------------

calendar_file <- file.path(
  reference_dir,
  "time_dimension_tbl.csv"
)


# -----------------------------------------------------------------------------
# POSITIVE MERCHANDISE SALES AND TRANSACTIONS
# -----------------------------------------------------------------------------

merch_positive_file <- file.path(
  reference_dir,
  "full_sales_and_transactions_merch_positive.csv"
)


# -----------------------------------------------------------------------------
# MERCHANDISE NET SALES AND TRANSACTIONS
# -----------------------------------------------------------------------------

merch_net_file <- file.path(
  reference_dir,
  "full_sales_and_transactions_merch_net.csv"
)


# -----------------------------------------------------------------------------
# TRANSACTIONS MASTER
# -----------------------------------------------------------------------------

transactions_master_file <- file.path(
  reference_dir,
  "transactions_master.csv"
)


# =============================================================================
# PREVIOUS PRODUCTION FILES
# =============================================================================


# -----------------------------------------------------------------------------
# PREVIOUS IMPUTED TRAFFIC OUTPUT
# -----------------------------------------------------------------------------

previous_imputed_output_file <- file.path(
  previous_output_dir,
  "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"
)


# -----------------------------------------------------------------------------
# PREVIOUS OFFICIAL CDS TRAFFIC
# -----------------------------------------------------------------------------

previous_cds_traffic_file <- file.path(
  previous_output_dir,
  "cds_traffic.csv"
)


# -----------------------------------------------------------------------------
# PREVIOUS EXECUTION TIMESTAMP
# -----------------------------------------------------------------------------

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


# -----------------------------------------------------------------------------
# COMPLETE IMPUTED TRAFFIC OUTPUT
# -----------------------------------------------------------------------------

imputed_output_file <- file.path(
  output_dir,
  "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"
)


# -----------------------------------------------------------------------------
# COMPLETE IMPUTED TRAFFIC RDS
# -----------------------------------------------------------------------------

imputed_output_rds <- file.path(
  rds_dir,
  "traff_tbl_complete_missing_imputed.rds"
)


# -----------------------------------------------------------------------------
# FINAL CDS TRAFFIC OUTPUT
# -----------------------------------------------------------------------------

cds_traffic_output_file <- file.path(
  output_dir,
  "cds_traffic.csv"
)


# -----------------------------------------------------------------------------
# SANDBOX UPDATE OUTPUT
# -----------------------------------------------------------------------------

sandbox_update_file <- file.path(
  output_dir,
  "sandbox_traffic_update.csv"
)


# -----------------------------------------------------------------------------
# EXECUTION TIMESTAMP OUTPUT
# -----------------------------------------------------------------------------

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
  stage2_model_dir,
  stage2_rds_dir,
  stage2_shared_model_dir,
  stage3_dir,
  previous_output_dir
)

missing_input_directories <-
  required_input_directories[
    !dir.exists(
      required_input_directories
    )
  ]

if (length(missing_input_directories) > 0L) {

  stage2_listing <- if (dir.exists(stage2_dir)) {
    list.files(
      stage2_dir,
      recursive = TRUE,
      full.names = TRUE
    )
  } else {
    character(0)
  }

  stop(
    paste0(
      "Required Stage 4 input directories are missing:\n",
      paste(
        missing_input_directories,
        collapse = "\n"
      ),
      "\n\nFiles found under the Stage 2 mount:\n",
      if (length(stage2_listing) > 0L) {
        paste(
          stage2_listing,
          collapse = "\n"
        )
      } else {
        "<no Stage 2 files found>"
      }
    ),
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE REQUIRED INPUT FILES
# =============================================================================


# -----------------------------------------------------------------------------
# REFERENCE DATA FILES
# -----------------------------------------------------------------------------

required_reference_files <- c(
  full_traffic_history_file,
  location_file,
  calendar_file,
  merch_positive_file,
  merch_net_file,
  transactions_master_file
)


# -----------------------------------------------------------------------------
# STAGE 2 FILES
# -----------------------------------------------------------------------------

required_stage2_files <- c(
  imputed_model_rds,
  imputed_recipe_rds,
  transaction_converter_file
)


# -----------------------------------------------------------------------------
# STAGE 3 FILES
# -----------------------------------------------------------------------------

required_stage3_files <- c(
  missing_days_input_file
)


# -----------------------------------------------------------------------------
# PREVIOUS PRODUCTION FILES
# -----------------------------------------------------------------------------

required_previous_output_files <- c(
  previous_imputed_output_file,
  previous_cds_traffic_file,
  previous_timestamp_file
)


# -----------------------------------------------------------------------------
# COMBINED REQUIRED INPUTS
# -----------------------------------------------------------------------------

required_input_files <- c(
  required_reference_files,
  required_stage2_files,
  required_stage3_files,
  required_previous_output_files
)

missing_input_files <- required_input_files[
  !file.exists(
    required_input_files
  )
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

invalid_input_files <- rownames(
  input_file_information
)[
  is.na(
    input_file_information$size
  ) |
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
# VALIDATE STAGE 2 ARTIFACT SIZES
# =============================================================================

stage2_artifact_information <- file.info(
  required_stage2_files
)

stage2_artifact_sizes <- setNames(
  stage2_artifact_information$size,
  normalizePath(
    rownames(stage2_artifact_information),
    winslash = "/",
    mustWork = FALSE
  )
)

if (
  is.na(stage2_artifact_information$size[1]) ||
    stage2_artifact_information$size[1] <= 0
) {
  stop(
    "The shared Stage 2 model RDS is missing or empty.",
    call. = FALSE
  )
}

if (
  is.na(file.info(imputed_recipe_rds)$size) ||
    file.info(imputed_recipe_rds)$size <= 0
) {
  stop(
    "The Stage 2 prepared recipe RDS is missing or empty.",
    call. = FALSE
  )
}

if (
  is.na(file.info(transaction_converter_file)$size) ||
    file.info(transaction_converter_file)$size <= 0
) {
  stop(
    "The Stage 2 transaction converter RDS is missing or empty.",
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE OUTPUT DIRECTORIES
# =============================================================================

missing_output_directories <- output_directories[
  !dir.exists(
    output_directories
  )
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
  "Stage 2 Root Directory: ",
  stage2_dir
)

message(
  "Stage 2 Model/Recipe Directory: ",
  stage2_model_dir
)

message(
  "Stage 2 Shared Model RDS Directory: ",
  stage2_shared_model_dir
)

message(
  "Stage 2 RDS Directory: ",
  stage2_rds_dir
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
message("STAGE 2 APPROVED ARTIFACTS")
message("---------------------------------------")

message(
  "Stage 2 Shared Model S3 Prefix: ",
  "s3://analytics-ea-ds-dev/ELASTICITY/Imputed_Traffic_Model/rds/"
)

message(
  "Stage 2 Model RDS: ",
  imputed_model_rds
)

message(
  "Stage 2 Model RDS Exists: ",
  file.exists(
    imputed_model_rds
  )
)

message(
  "Stage 2 Model RDS Size: ",
  format(
    file.info(
      imputed_model_rds
    )$size,
    big.mark = ",",
    scientific = FALSE
  ),
  " bytes"
)

message(
  "Stage 2 Prepared Recipe: ",
  imputed_recipe_rds
)

message(
  "Stage 2 Prepared Recipe Exists: ",
  file.exists(
    imputed_recipe_rds
  )
)

message(
  "Stage 2 Prepared Recipe Size: ",
  format(
    file.info(
      imputed_recipe_rds
    )$size,
    big.mark = ",",
    scientific = FALSE
  ),
  " bytes"
)

message(
  "Stage 2 Transaction Converter: ",
  transaction_converter_file
)

message(
  "Stage 2 Transaction Converter Exists: ",
  file.exists(
    transaction_converter_file
  )
)

message(
  "Stage 2 Transaction Converter Size: ",
  format(
    file.info(
      transaction_converter_file
    )$size,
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
# PREVIOUS OUTPUT SUMMARY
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

message("Stage 2 run artifacts (recipe and transaction converter):")

print(
  list.files(
    stage2_dir,
    recursive = TRUE,
    full.names = FALSE
  )
)

message("Shared Stage 2 model RDS mount:")

print(
  list.files(
    stage2_shared_model_dir,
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
  "Stage 2 model RDS validated: ",
  imputed_model_rds
)

message(
  "Stage 2 prepared recipe validated: ",
  imputed_recipe_rds
)

message(
  "Stage 2 transaction converter validated: ",
  transaction_converter_file
)

message(
  "Stage 3 final CSV validated: ",
  missing_days_input_file
)

message(
  "Previous production inputs were validated."
)

message(
  "Stage 4 configuration is ready."
)
