
# =============================================================================
# STAGE 2: NON-COUNTER / IMPUTED TRAFFIC MODEL
# MODULE 00: PACKAGES AND CONFIGURATION
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 MODULE 00 STARTED")
message("============================================================")


# =============================================================================
# 1. PACKAGES
# =============================================================================

# Workhorse packages
library(dplyr)
library(future)
library(doFuture)
library(ggplot2)
library(readr)
library(tidyr)
library(tibble)
library(purrr)
library(stringr)
library(forcats)
library(lubridate)

# Excel files
library(readxl)
library(writexl)

# Data cleaning
library(janitor)
library(broom)
library(skimr)

# Modeling
library(tidymodels)
library(recipes)
library(randomForest)
library(xgboost)
library(earth)

# Visualization
library(lattice)
library(plotly)
library(cowplot)

# Utilities
library(fs)
library(glue)

# Explainability
library(modelStudio)
library(DALEX)

# Holidays
library(tis)


# =============================================================================
# 2. ENVIRONMENT HELPERS
# =============================================================================

get_required_env <- function(variable_name) {

  variable_value <- trimws(
    Sys.getenv(variable_name, unset = "")
  )

  if (!nzchar(variable_value)) {
    stop(
      paste0(
        variable_name,
        " must be supplied by the Stage 2 Pipeline."
      ),
      call. = FALSE
    )
  }

  variable_value
}


validate_file <- function(file_path, file_description) {

  if (
    !is.character(file_path) ||
    length(file_path) != 1L ||
    is.na(file_path) ||
    !nzchar(file_path)
  ) {
    stop(
      paste0(file_description, " path is invalid."),
      call. = FALSE
    )
  }

  if (!file.exists(file_path)) {
    stop(
      paste0(
        file_description,
        " was not found:\n",
        file_path
      ),
      call. = FALSE
    )
  }

  file_information <- file.info(file_path)

  if (
    is.na(file_information$size) ||
    file_information$size <= 0
  ) {
    stop(
      paste0(
        file_description,
        " is empty:\n",
        file_path
      ),
      call. = FALSE
    )
  }

  invisible(file_path)
}


validate_directory <- function(
    directory_path,
    directory_description,
    create_if_missing = FALSE
) {

  if (
    !is.character(directory_path) ||
    length(directory_path) != 1L ||
    is.na(directory_path) ||
    !nzchar(directory_path)
  ) {
    stop(
      paste0(directory_description, " path is invalid."),
      call. = FALSE
    )
  }

  if (
    !dir.exists(directory_path) &&
    isTRUE(create_if_missing)
  ) {
    dir.create(
      directory_path,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  if (!dir.exists(directory_path)) {
    stop(
      paste0(
        directory_description,
        " was not found:\n",
        directory_path
      ),
      call. = FALSE
    )
  }

  invisible(directory_path)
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
        " is missing required columns: ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


write_rds_atomic <- function(
    object,
    output_file,
    object_description
) {

  dir.create(
    dirname(output_file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  temporary_file <- paste0(output_file, ".tmp")

  if (file.exists(temporary_file)) {
    unlink(temporary_file, force = TRUE)
  }

  saveRDS(
    object,
    temporary_file,
    compress = TRUE
  )

  validate_file(
    temporary_file,
    paste0(object_description, " temporary file")
  )

  if (file.exists(output_file)) {
    unlink(output_file, force = TRUE)
  }

  rename_successful <- file.rename(
    temporary_file,
    output_file
  )

  if (!rename_successful) {
    stop(
      paste0(
        "Could not finalize ",
        object_description,
        ":\n",
        output_file
      ),
      call. = FALSE
    )
  }

  validate_file(
    output_file,
    object_description
  )

  invisible(output_file)
}


# =============================================================================
# 3. PIPELINE METADATA
# =============================================================================

pipeline_environment <- Sys.getenv(
  "PIPELINE_ENVIRONMENT",
  unset = "prod"
)

pipeline_execution_id <- Sys.getenv(
  "PIPELINE_EXECUTION_ID",
  unset = "LOCAL_OR_UNSPECIFIED"
)

run_mode <- Sys.getenv(
  "RUN_MODE",
  unset = "sample"
)

model_version <- Sys.getenv(
  "MODEL_VERSION",
  unset = "Q4_2026"
)

message("Pipeline environment: ", pipeline_environment)
message("Pipeline execution ID: ", pipeline_execution_id)
message("Run mode: ", run_mode)
message("Model version: ", model_version)


# =============================================================================
# 4. PIPELINE-CONTROLLED ROOT PATHS
# =============================================================================

code_dir <- get_required_env("CODE_DIR")

input_data_dir <- get_required_env("INPUT_DATA_DIR")

stage1_input_dir <- get_required_env("STAGE1_INPUT_DIR")

upstream_artifacts_dir <- get_required_env(
  "UPSTREAM_ARTIFACTS_DIR"
)

output_dir <- get_required_env("OUTPUT_DIR")

rds_output_dir <- get_required_env("RDS_OUTPUT_DIR")

model_output_dir <- get_required_env("MODEL_OUTPUT_DIR")

data_output_dir <- get_required_env("DATA_OUTPUT_DIR")

validation_output_dir <- get_required_env(
  "VALIDATION_OUTPUT_DIR"
)

evaluation_output_dir <- get_required_env(
  "EVALUATION_OUTPUT_DIR"
)

reports_output_dir <- get_required_env(
  "REPORTS_OUTPUT_DIR"
)

logs_output_dir <- get_required_env("LOGS_OUTPUT_DIR")

manifests_output_dir <- get_required_env(
  "MANIFESTS_OUTPUT_DIR"
)


# =============================================================================
# 5. MODEL OUTPUT SUBDIRECTORIES
# =============================================================================

model_rds_output_dir <- file.path(
  model_output_dir,
  "rds"
)

model_json_output_dir <- file.path(
  model_output_dir,
  "json"
)

model_ubj_output_dir <- file.path(
  model_output_dir,
  "ubj"
)


# =============================================================================
# 6. CREATE OUTPUT DIRECTORIES
# =============================================================================

required_output_directories <- c(
  output_dir,
  rds_output_dir,
  model_output_dir,
  model_rds_output_dir,
  model_json_output_dir,
  model_ubj_output_dir,
  data_output_dir,
  validation_output_dir,
  evaluation_output_dir,
  reports_output_dir,
  logs_output_dir,
  manifests_output_dir
)

for (required_directory in required_output_directories) {

  validate_directory(
    required_directory,
    "Stage 2 output directory",
    create_if_missing = TRUE
  )

}


# =============================================================================
# 7. VALIDATE EXTERNAL INPUT DIRECTORIES
# =============================================================================

required_input_directories <- c(
  code_dir,
  input_data_dir,
  stage1_input_dir,
  upstream_artifacts_dir
)

input_directory_names <- c(
  "Stage 2 code directory",
  "Production reference data directory",
  "Stage 1 input directory",
  "Upstream artifacts directory"
)

for (i in seq_along(required_input_directories)) {

  validate_directory(
    required_input_directories[[i]],
    input_directory_names[[i]],
    create_if_missing = FALSE
  )

}


# =============================================================================
# 8. PRODUCTION REFERENCE-DATA FILES
# =============================================================================

full_traffic_history_file <- file.path(
  input_data_dir,
  "full_traffic_history_storehours.csv"
)

location_file <- file.path(
  input_data_dir,
  "location_tbl.csv"
)

time_dimension_file <- file.path(
  input_data_dir,
  "time_dimension_tbl.csv"
)

sales_transactions_positive_file <- file.path(
  input_data_dir,
  "full_sales_and_transactions_merch_positive.csv"
)

sales_transactions_net_file <- file.path(
  input_data_dir,
  "full_sales_and_transactions_merch_net.csv"
)

transactions_master_file <- file.path(
  input_data_dir,
  "transactions_master.csv"
)


# =============================================================================
# 9. STAGE 1 INPUT ARTIFACTS
# =============================================================================

stage1_models_root <- file.path(
  stage1_input_dir,
  "models"
)

stage1_model_rds_dir <- file.path(
  stage1_models_root,
  "rds"
)

stage1_data_dir <- file.path(
  stage1_input_dir,
  "data"
)

stage1_validation_dir <- file.path(
  stage1_input_dir,
  "validation"
)


# =============================================================================
# 10. STAGE 1 FILES USED BY STAGE 2
# =============================================================================

stage1_missing_days_model_file <- file.path(
  stage1_model_rds_dir,
  paste0(
    "official_missing_days_model_merch_",
    model_version,
    ".rds"
  )
)

stage1_missing_days_recipe_file <- file.path(
  stage1_model_rds_dir,
  paste0(
    "missing_days_recipe_prep_",
    model_version,
    ".rds"
  )
)

stage1_transaction_converter_file <- file.path(
  stage1_model_rds_dir,
  paste0(
    "transaction_converter_",
    model_version,
    ".rds"
  )
)

stage1_training_baseline_file <- file.path(
  stage1_model_rds_dir,
  paste0(
    "traffic_recipe_train_",
    model_version,
    ".rds"
  )
)

# Preserve the actual Stage 1 filename from the uploaded configuration.
# The pipeline can override this variable if the promoted filename changes.

stage1_traffic_filename <- Sys.getenv(
  "STAGE1_TRAFFIC_FILENAME",
  unset = "traff_tbl_all_w_missing_merch_2.1.26_w_FY26.csv"
)

stage1_final_traffic_file <- file.path(
  stage1_data_dir,
  stage1_traffic_filename
)


# =============================================================================
# 11. VALIDATE REQUIRED STAGE 1 INPUT
# =============================================================================

validate_file(
  stage1_final_traffic_file,
  "Stage 1 final traffic dataset"
)


# =============================================================================
# 12. LOGGING AND MANIFEST PATHS
# =============================================================================

stage2_configuration_rds <- file.path(
  manifests_output_dir,
  "stage2_configuration.rds"
)

stage2_configuration_json <- file.path(
  manifests_output_dir,
  "stage2_configuration.json"
)

stage2_success_file <- file.path(
  manifests_output_dir,
  "_SUCCESS"
)


# =============================================================================
# 13. CONFIGURATION SUMMARY
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 CONFIGURATION LOADED SUCCESSFULLY")
message("============================================================")

message("Environment: ", pipeline_environment)
message("Execution ID: ", pipeline_execution_id)
message("Run mode: ", run_mode)
message("Model version: ", model_version)

message("")
message("INPUT DIRECTORIES")

message("Code directory: ", code_dir)
message("Reference data: ", input_data_dir)
message("Stage 1 input: ", stage1_input_dir)
message("Upstream artifacts: ", upstream_artifacts_dir)

message("")
message("OUTPUT DIRECTORIES")

message("Output root: ", output_dir)
message("RDS output: ", rds_output_dir)
message("Model output: ", model_output_dir)
message("Data output: ", data_output_dir)
message("Validation output: ", validation_output_dir)
message("Evaluation output: ", evaluation_output_dir)
message("Reports output: ", reports_output_dir)
message("Logs output: ", logs_output_dir)
message("Manifests output: ", manifests_output_dir)

message("")
message("STAGE 1 TRAFFIC INPUT")

message(stage1_final_traffic_file)

message("")
message("============================================================")
message("STAGE 2 MODULE 00 COMPLETED")
message("============================================================")
