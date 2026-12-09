# ==================================================
# MODEL 2 VALIDATION AND RAG MONITORING
# ==================================================

message("MODEL_2_VALIDATION_STARTED")

library(dplyr)
library(tibble)
library(writexl)
library(xgboost)
library(yardstick)
library(jsonlite)


# PATHS --------------------------------------------------------------------

module_00_file <- file.path(
  Sys.getenv("CODE_DIR", unset = "/opt/ml/processing/code"),
  "00_packages_and_configuration.R"
)
if (!file.exists(module_00_file)) {
  stop(paste0("Module 00 was not found: ", module_00_file), call. = FALSE)
}
source(module_00_file, local = FALSE)

module_06_dir <- file.path(rds_output_dir, "module06")
module_07_dir <- file.path(rds_output_dir, "module07")
module_08_dir <- file.path(rds_output_dir, "module08")
module_09_dir <- file.path(rds_output_dir, "module09")

validation_input_dir <- file.path(module_08_dir, "validation_inputs")
validation_dir <- validation_output_dir

dir.create(module_09_dir, recursive = TRUE, showWarnings = FALSE)
validate_directory(module_08_dir, "Module 08 input directory")
validate_directory(module_09_dir, "Module 09 output directory")
validate_directory(validation_dir, "Stage 2 validation output directory")

# INPUT FILES ---------------------------------------------------------------

required_inputs <- c(
  train_prediction =
    "train_prediction.rds",
  train_prediction_valid =
    "train_prediction_valid.rds",
  traffic_recipe_train =
    "traffic_recipe_train.rds",
  traffic_recipe_valid =
    "traffic_recipe_valid.rds",
  traff_tbl_complete_missing_imputed =
    "traff_tbl_complete_missing_imputed.rds"
)

optional_inputs <- c(
  traffic_training =
    "traffic_training.rds",
  traffic_valid =
    "traffic_valid.rds",
  xgboost_best_params =
    "xgboost_best_params.rds",
  xgboost_tuned =
    "xgboost_tuned.rds"
)


# REQUIRED INPUT PATHS ----

required_paths <- file.path(
  validation_input_dir,
  unname(required_inputs)
)

names(required_paths) <- names(
  required_inputs
)

missing_required_paths <- required_paths[
  !file.exists(required_paths)
]

if (length(missing_required_paths) > 0) {
  stop(
    paste0(
      "Required Model 2 validation files are missing:\n",
      paste(
        missing_required_paths,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

required_objects <- lapply(
  required_paths,
  readRDS
)

names(required_objects) <- names(
  required_inputs
)

invisible(
  list2env(
    required_objects,
    envir = environment()
  )
)


# OPTIONAL INPUT PATHS ----

optional_paths <- file.path(
  validation_input_dir,
  unname(optional_inputs)
)

names(optional_paths) <- names(
  optional_inputs
)

for (object_name in names(optional_inputs)) {
  file_path <- optional_paths[
    object_name
  ]

  if (
    length(file_path) == 1 &&
      !is.na(file_path) &&
      file.exists(file_path)
  ) {
    assign(
      object_name,
      readRDS(file_path),
      envir = environment()
    )

    message(
      "Loaded optional validation input: ",
      object_name
    )
  } else {
    message(
      "Optional validation input not available: ",
      object_name
    )
  }
}

message("MODEL_2_VALIDATION_INPUTS_LOADED")


# ARTIFACT PATHS ------------------------------------------------------------

model_file <- file.path(
  model_rds_output_dir,
  paste0("official_imputed_traffic_model_", model_version, ".rds")
)

model_ubj_file <- file.path(
  model_ubj_output_dir,
  paste0("official_imputed_traffic_model_", model_version, ".ubj")
)

recipe_file <- file.path(
  model_rds_output_dir,
  paste0("imputed_traffic_recipe_prep_", model_version, ".rds")
)

converter_file <- file.path(
  model_rds_output_dir,
  paste0("transaction_converter_", model_version, ".rds")
)

model_package_file <- file.path(
  evaluation_output_dir,
  "stage2_model_package.tar.gz"
)

prediction_output_file <- file.path(
  data_output_dir,
  paste0("official_imputed_traffic_", model_version, ".csv")
)


# Validate the promoted model artifacts before running RAG checks.
for (artifact_path in c(model_file, model_ubj_file, recipe_file, converter_file,
                        model_package_file, prediction_output_file)) {
  validate_file(artifact_path, paste("Module 09 artifact", basename(artifact_path)))
}


# OUTPUT FILES --------------------------------------------------------------

validation_csv_file <- file.path(
  validation_dir,
  paste0("stage2_validation_", model_version, ".csv")
)

executive_summary_file <- file.path(
  validation_dir,
  "model2_executive_summary.csv"
)

status_counts_file <- file.path(
  validation_dir,
  "model2_status_counts.csv"
)

best_parameters_file <- file.path(
  validation_dir,
  "model2_best_parameters.csv"
)

validation_excel_file <- file.path(
  validation_dir,
  paste0("stage2_validation_", model_version, ".xlsx")
)

model_performance_file <- file.path(
  validation_dir,
  "model_performance.json"
)


# HELPER FUNCTIONS ----------------------------------------------------------

valid_number <- function(value) {
  length(value) > 0 &&
    !is.na(value) &&
    is.finite(value)
}

rag_performance <- function(value) {
  if (!valid_number(value)) {
    return("RED")
  }

  if (value < 10) {
    return("GREEN")
  }

  if (value <= 20) {
    return("AMBER")
  }

  "RED"
}

rag_mse_performance <- function(value) {
  if (!valid_number(value)) {
    return("RED")
  }

  if (value < 21) {
    return("GREEN")
  }

  if (value <= 44) {
    return("AMBER")
  }

  "RED"
}

rag_zero <- function(value) {
  if (!valid_number(value)) {
    return("RED")
  }

  if (value == 0) {
    "GREEN"
  } else {
    "RED"
  }
}

rag_informational_metric <- function(value) {
  if (valid_number(value)) {
    "GREEN"
  } else {
    "RED"
  }
}

format_number <- function(
  value,
  digits = 6
) {
  if (!valid_number(value)) {
    return("Not Available")
  }

  format(
    round(
      value,
      digits
    ),
    scientific = FALSE,
    trim = TRUE
  )
}

format_count <- function(value) {
  if (!valid_number(value)) {
    return("Not Available")
  }

  format(
    value,
    big.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
}

format_percentage <- function(
  value,
  digits = 2
) {
  if (!valid_number(value)) {
    return("Not Available")
  }

  paste0(
    round(
      value,
      digits
    ),
    "%"
  )
}

get_metric_value <- function(
  data,
  metric_name
) {
  value <- data %>%
    filter(
      .metric == metric_name
    ) %>%
    pull(
      .estimate
    )

  if (length(value) == 0) {
    NA_real_
  } else {
    as.numeric(
      value[[1]]
    )
  }
}

safe_count <- function(condition) {
  tryCatch(
    sum(
      condition,
      na.rm = TRUE
    ),
    error = function(e) {
      NA_real_
    }
  )
}

safe_nrow <- function(data) {
  if (is.null(data)) {
    return(
      NA_real_
    )
  }

  tryCatch(
    nrow(data),
    error = function(e) {
      NA_real_
    }
  )
}

calculate_percentage <- function(
  numerator,
  denominator
) {
  if (
    !valid_number(numerator) ||
      !valid_number(denominator) ||
      denominator <= 0
  ) {
    return(
      NA_real_
    )
  }

  numerator /
    denominator *
    100
}

calculate_degradation <- function(
  training,
  validation
) {
  if (
    !valid_number(training) ||
      !valid_number(validation) ||
      training == 0
  ) {
    return(
      NA_real_
    )
  }

  (
    validation -
      training
  ) /
    training *
    100
}

calculate_rsq_reduction <- function(
  training,
  validation
) {
  if (
    !valid_number(training) ||
      !valid_number(validation) ||
      training == 0
  ) {
    return(
      NA_real_
    )
  }

  (
    training -
      validation
  ) /
    training *
    100
}

load_optional_rds <- function(file_name) {
  file_path <- file.path(
    validation_input_dir,
    file_name
  )

  if (!file.exists(file_path)) {
    return(
      NULL
    )
  }

  tryCatch(
    readRDS(file_path),
    error = function(e) {
      NULL
    }
  )
}


# PERFORMANCE METRICS -------------------------------------------------------

train_metrics <- train_prediction %>%
  yardstick::metrics(
    truth = traffic_out,
    estimate = .pred
  )

valid_metrics <- train_prediction_valid %>%
  yardstick::metrics(
    truth = traffic_out,
    estimate = .pred
  )

training_rmse <- get_metric_value(
  train_metrics,
  "rmse"
)

validation_rmse <- get_metric_value(
  valid_metrics,
  "rmse"
)

training_mae <- get_metric_value(
  train_metrics,
  "mae"
)

validation_mae <- get_metric_value(
  valid_metrics,
  "mae"
)

training_rsq <- get_metric_value(
  train_metrics,
  "rsq"
)

validation_rsq <- get_metric_value(
  valid_metrics,
  "rsq"
)

training_mse <- training_rmse^2

validation_mse <- validation_rmse^2

mse_degradation <- calculate_degradation(
  training_mse,
  validation_mse
)

rmse_degradation <- calculate_degradation(
  training_rmse,
  validation_rmse
)

mae_degradation <- calculate_degradation(
  training_mae,
  validation_mae
)

rsq_reduction <- calculate_rsq_reduction(
  training_rsq,
  validation_rsq
)


# MODEL ARTIFACT CHECKS -----------------------------------------------------

model_artifact_exists <- file.exists(
  model_file
)

model_ubj_exists <- file.exists(
  model_ubj_file
)

recipe_artifact_exists <- file.exists(
  recipe_file
)

model_package_exists <- file.exists(
  model_package_file
)

portable_model_prediction_passed <- FALSE

# The Stage 2 RDS must be independently loadable and usable.
# UBJ is not a prerequisite for this test.

if (
  model_artifact_exists &&
    recipe_artifact_exists
) {
  portable_model_prediction_passed <- tryCatch(
    {
      restored_model <- readRDS(model_file)
      restored_recipe <- readRDS(recipe_file)

      if (
        !inherits(restored_model, "model_fit") ||
          !inherits(restored_recipe, "recipe")
      ) {
        stop("Invalid model_fit RDS or prepared recipe RDS.")
      }

      if (
        !any(
          class(restored_model$fit) %in%
            c("xgb.Booster", "_xgb.Booster")
        )
      ) {
        stop("RDS does not contain a fitted XGBoost booster.")
      }

      test_rows <- min(
        5L,
        nrow(traffic_recipe_valid)
      )

      restored_predictions <- predict(
        restored_model,
        new_data = traffic_recipe_valid[
          seq_len(test_rows),
          ,
          drop = FALSE
        ]
      )

      ".pred" %in% names(restored_predictions) &&
        nrow(restored_predictions) == test_rows &&
        all(is.finite(restored_predictions$.pred))
    },
    error = function(e) {
      message(
        "STANDALONE RDS MODEL TEST FAILED: ",
        conditionMessage(e)
      )
      FALSE
    }
  )
}

tuning_artifact_exists <- exists(
  "xgboost_tuned",
  inherits = TRUE
)

best_parameters_exist <- exists(
  "xgboost_best_params",
  inherits = TRUE
)


# DATASET COUNTS ------------------------------------------------------------

training_row_count <- nrow(
  traffic_recipe_train
)

validation_row_count <- nrow(
  traffic_recipe_valid
)

final_output_row_count <- nrow(
  traff_tbl_complete_missing_imputed
)

prediction_output_exists <- file.exists(
  prediction_output_file
)


# DATA QUALITY --------------------------------------------------------------

duplicate_rows <-
  traff_tbl_complete_missing_imputed %>%
  filter(
    !is.na(
      ssc_store_number
    ),
    !is.na(
      trans_date
    )
  ) %>%
  count(
    ssc_store_number,
    trans_date,
    name = "record_count"
  ) %>%
  summarise(
    duplicate_count = sum(
      pmax(
        record_count - 1,
        0
      )
    ),
    .groups = "drop"
  ) %>%
  pull(
    duplicate_count
  )

missing_business_keys <- safe_count(
  is.na(
    traff_tbl_complete_missing_imputed$ssc_store_number
  ) |
    trimws(
      as.character(
        traff_tbl_complete_missing_imputed$ssc_store_number
      )
    ) == "" |
    is.na(
      traff_tbl_complete_missing_imputed$trans_date
    )
)

negative_traffic <- safe_count(
  traff_tbl_complete_missing_imputed$traffic_out < 0
)

negative_transactions <- if (
  "transactions_cnt" %in%
    names(
      traff_tbl_complete_missing_imputed
    )
) {
  safe_count(
    traff_tbl_complete_missing_imputed$transactions_cnt < 0
  )
} else {
  NA_real_
}

missing_traffic_values <- safe_count(
  is.na(
    traff_tbl_complete_missing_imputed$traffic_out
  )
)

infinite_traffic_values <- safe_count(
  is.infinite(
    traff_tbl_complete_missing_imputed$traffic_out
  )
)


# PIPELINE 1 POPULATIONS ----------------------------------------------------

traff_tbl_missing_validation <- load_optional_rds(
  "traff_tbl_missing.rds"
)

traff_tbl_zero_trans_validation <- load_optional_rds(
  "traff_tbl_zero_trans.rds"
)

missing_day_count <- safe_nrow(
  traff_tbl_missing_validation
)

zero_transaction_count <- safe_nrow(
  traff_tbl_zero_trans_validation
)

missing_day_rate <- calculate_percentage(
  missing_day_count,
  final_output_row_count
)

zero_transaction_rate <- calculate_percentage(
  zero_transaction_count,
  final_output_row_count
)

message(
  "Stage 1 missing-day validation population: ",
  if (is.null(traff_tbl_missing_validation)) "NOT SUPPLIED" else "LOADED"
)
message(
  "Stage 1 zero-transaction validation population: ",
  if (is.null(traff_tbl_zero_trans_validation)) "NOT SUPPLIED" else "LOADED"
)


# ZERO TRANSACTIONS IN TRAINING ---------------------------------------------

training_source <- if (
  exists(
    "traffic_training",
    inherits = TRUE
  )
) {
  traffic_training
} else {
  traffic_recipe_train
}

zero_transactions_in_training <- if (
  "transactions_cnt" %in%
    names(
      training_source
    )
) {
  safe_count(
    training_source$transactions_cnt == 0
  )
} else {
  NA_real_
}


# TRAIN-VALIDATION OVERLAP --------------------------------------------------

train_validation_overlap <- NA_real_

if (
  exists(
    "traffic_training",
    inherits = TRUE
  ) &&
    exists(
      "traffic_valid",
      inherits = TRUE
    ) &&
    all(
      c(
        "ssc_store_number",
        "trans_date"
      ) %in%
        names(
          traffic_training
        )
    ) &&
    all(
      c(
        "ssc_store_number",
        "trans_date"
      ) %in%
        names(
          traffic_valid
        )
    )
) {
  training_keys <- traffic_training %>%
    select(
      ssc_store_number,
      trans_date
    ) %>%
    distinct()

  validation_keys <- traffic_valid %>%
    select(
      ssc_store_number,
      trans_date
    ) %>%
    distinct()

  train_validation_overlap <- nrow(
    inner_join(
      training_keys,
      validation_keys,
      by = c(
        "ssc_store_number",
        "trans_date"
      )
    )
  )
}

train_validation_overlap_rag <- if (
  is.na(
    train_validation_overlap
  )
) {
  "NOT RUN"
} else {
  rag_zero(
    train_validation_overlap
  )
}


# STATUS AND RECONCILIATION -------------------------------------------------

allowed_statuses <- c(
  "complete",
  "complete_zero",
  "missing",
  "imputed"
)

status_value <- trimws(
  as.character(
    traff_tbl_complete_missing_imputed$complete_day_status
  )
)

invalid_status_values <- safe_count(
  is.na(
    status_value
  ) |
    status_value == "" |
    !status_value %in%
      allowed_statuses
)

status_counts <-
  traff_tbl_complete_missing_imputed %>%
  count(
    complete_day_status,
    name = "Row_Count"
  )

allowed_status_total <- safe_count(
  status_value %in%
    allowed_statuses
)

output_reconciliation <-
  final_output_row_count -
  allowed_status_total


# PREVIOUS RUN --------------------------------------------------------------

previous_run_available <- FALSE

previous_run_result <- if (
  previous_run_available
) {
  "Available"
} else {
  "Previous production output not supplied"
}

previous_run_rag <- if (
  previous_run_available
) {
  "GREEN"
} else {
  "NOT RUN"
}


# BUILD VALIDATION REPORT ---------------------------------------------------

validation_report_tbl <- tibble()

add <- function(
  validation_check,
  feature_dataset,
  result,
  threshold,
  rag,
  business_meaning,
  action_required
) {
  validation_report_tbl <<- bind_rows(
    validation_report_tbl,
    tibble(
      `Validation Check` =
        validation_check,
      `Feature / Dataset` =
        feature_dataset,
      Result =
        result,
      Threshold =
        threshold,
      RAG =
        rag,
      `Business Meaning` =
        business_meaning,
      `Action Required` =
        action_required
    )
  )
}

add(
  "Training MSE",
  "traffic_out",
  format_number(
    training_mse
  ),
  "Informational",
  rag_informational_metric(
    training_mse
  ),
  "Training model error.",
  "No action required when available."
)

add(
  "Validation MSE",
  "traffic_out",
  format_number(
    validation_mse
  ),
  "Informational",
  rag_informational_metric(
    validation_mse
  ),
  "Validation model error.",
  "No action required when available."
)

add(
  "Training RMSE",
  "traffic_out",
  format_number(
    training_rmse
  ),
  "Informational",
  rag_informational_metric(
    training_rmse
  ),
  "Training prediction error.",
  "No action required when available."
)

add(
  "Validation RMSE",
  "traffic_out",
  format_number(
    validation_rmse
  ),
  "Informational",
  rag_informational_metric(
    validation_rmse
  ),
  "Validation prediction error.",
  "No action required when available."
)

add(
  "Training MAE",
  "traffic_out",
  format_number(
    training_mae
  ),
  "Informational",
  rag_informational_metric(
    training_mae
  ),
  "Training average error.",
  "No action required when available."
)

add(
  "Validation MAE",
  "traffic_out",
  format_number(
    validation_mae
  ),
  "Informational",
  rag_informational_metric(
    validation_mae
  ),
  "Validation average error.",
  "No action required when available."
)

add(
  "Training R-Squared",
  "traffic_out",
  format_number(
    training_rsq
  ),
  "Informational",
  rag_informational_metric(
    training_rsq
  ),
  "Training explained variance.",
  "No action required when available."
)

add(
  "Validation R-Squared",
  "traffic_out",
  format_number(
    validation_rsq
  ),
  "Informational",
  rag_informational_metric(
    validation_rsq
  ),
  "Validation explained variance.",
  "No action required when available."
)

add(
  "MSE Degradation",
  "traffic_out",
  format_percentage(
    mse_degradation
  ),
  "<21 Green | 21-44 Amber | >44 Red",
  rag_mse_performance(
    mse_degradation
  ),
  "Validation MSE compared with training MSE.",
  "Review if AMBER or RED."
)

add(
  "RMSE Degradation",
  "traffic_out",
  format_percentage(
    rmse_degradation
  ),
  "<10 Green | 10-20 Amber | >20 Red",
  rag_performance(
    rmse_degradation
  ),
  "Validation RMSE compared with training RMSE.",
  "Review if AMBER or RED."
)

add(
  "MAE Degradation",
  "traffic_out",
  format_percentage(
    mae_degradation
  ),
  "<10 Green | 10-20 Amber | >20 Red",
  rag_performance(
    mae_degradation
  ),
  "Validation MAE compared with training MAE.",
  "Review if AMBER or RED."
)

add(
  "R-Squared Reduction",
  "traffic_out",
  format_percentage(
    rsq_reduction
  ),
  "<10 Green | 10-20 Amber | >20 Red",
  rag_performance(
    rsq_reduction
  ),
  "Validation R-Squared compared with training R-Squared.",
  "Review if AMBER or RED."
)

add(
  "Classification Metrics Applicability",
  "F1 Score / Accuracy",
  "Not Applicable",
  "Regression Models Only",
  "GREEN",
  paste(
    "Code 2 is a regression model and does not",
    "use classification metrics."
  ),
  "No action required."
)

artifact_rows <- list(
  c(
    "Final Model Artifact",
    basename(
      model_file
    ),
    model_artifact_exists,
    paste(
      "Confirms that the final Code 2 imputation",
      "model was generated and saved."
    ),
    "Regenerate the Code 2 model artifact if missing."
  ),
  c(
    "Portable XGBoost Artifact",
    basename(
      model_ubj_file
    ),
    model_ubj_exists,
    paste(
      "Confirms the portable XGBoost prediction",
      "engine was saved."
    ),
    "Regenerate the Stage 2 UBJ artifact if missing."
  ),
  c(
    "Prepared Recipe Artifact",
    basename(
      recipe_file
    ),
    recipe_artifact_exists,
    paste(
      "Confirms the exact Stage 2 training recipe",
      "was saved."
    ),
    "Regenerate the prepared recipe if missing."
  ),
  c(
    "SageMaker Model Package",
    basename(
      model_package_file
    ),
    model_package_exists,
    paste(
      "Confirms the complete SageMaker model",
      "package was created."
    ),
    "Recreate model.tar.gz if missing."
  )
)

for (item in artifact_rows) {
  exists_value <- as.logical(
    item[[3]]
  )

  add(
    item[[1]],
    item[[2]],
    ifelse(
      exists_value,
      "Exists",
      "Missing"
    ),
    "Must Exist",
    ifelse(
      exists_value,
      "GREEN",
      "RED"
    ),
    item[[4]],
    item[[5]]
  )
}

add(
  "Portable Model Prediction Test",
  "Standalone RDS model_fit + prepared recipe",
  ifelse(
    portable_model_prediction_passed,
    "Prediction Passed",
    "Prediction Failed"
  ),
  "Must Pass",
  ifelse(
    portable_model_prediction_passed,
    "GREEN",
    "RED"
  ),
  paste(
    "Confirms Stage 4 can load the saved RDS directly",
    "and predict without loading the UBJ artifact."
  ),
  paste(
    "Review saved artifacts and XGBoost",
    "compatibility if failed."
  )
)

add(
  "Tuning Artifact",
  "xgboost_tuned",
  ifelse(
    tuning_artifact_exists,
    "Exists",
    "Missing"
  ),
  "Must Exist",
  ifelse(
    tuning_artifact_exists,
    "GREEN",
    "RED"
  ),
  "Confirms tuning results are available.",
  "Rerun tuning if the artifact is missing."
)

add(
  "Best Parameters Artifact",
  "xgboost_best_params",
  ifelse(
    best_parameters_exist,
    "Exists",
    "Missing"
  ),
  "Must Exist",
  ifelse(
    best_parameters_exist,
    "GREEN",
    "RED"
  ),
  "Confirms best model parameters were saved.",
  "Regenerate the parameter artifact if missing."
)

add(
  "Training Dataset Row Count",
  "traffic_recipe_train",
  format_count(
    training_row_count
  ),
  "Row Count > 0",
  ifelse(
    training_row_count > 0,
    "GREEN",
    "RED"
  ),
  "Code 2 training dataset contains records.",
  "Review Code 2 training dataset preparation."
)

add(
  "Validation Dataset Row Count",
  "traffic_recipe_valid",
  format_count(
    validation_row_count
  ),
  "Row Count > 0",
  ifelse(
    validation_row_count > 0,
    "GREEN",
    "RED"
  ),
  "Code 2 validation dataset contains records.",
  "Review Code 2 validation dataset preparation."
)

add(
  "Prediction Output File",
  basename(
    prediction_output_file
  ),
  ifelse(
    prediction_output_exists,
    "Exists and Readable",
    "Missing"
  ),
  "Must Exist",
  ifelse(
    prediction_output_exists,
    "GREEN",
    "RED"
  ),
  "Code 2 output file was generated successfully.",
  "Regenerate the Code 2 output if missing."
)

add(
  "Final Output Row Count",
  basename(
    prediction_output_file
  ),
  format_count(
    final_output_row_count
  ),
  "Row Count > 0",
  ifelse(
    final_output_row_count > 0,
    "GREEN",
    "RED"
  ),
  "Code 2 output file contains records.",
  "Investigate Code 2 output generation."
)

add(
  "Duplicate Store-Date Records",
  "ssc_store_number + trans_date",
  format_count(
    duplicate_rows
  ),
  "Must Be 0",
  rag_zero(
    duplicate_rows
  ),
  "Business key must be unique.",
  "Remove duplicate records."
)

add(
  "Missing Business Keys",
  "ssc_store_number + trans_date",
  format_count(
    missing_business_keys
  ),
  "Must Be 0",
  rag_zero(
    missing_business_keys
  ),
  "Store and date must be populated.",
  "Correct missing business keys."
)

add(
  "Negative Traffic Values",
  "traffic_out",
  format_count(
    negative_traffic
  ),
  "Must Be 0",
  rag_zero(
    negative_traffic
  ),
  "Traffic values cannot be negative.",
  "Correct invalid traffic values."
)

add(
  "Negative Transaction Values",
  "transactions_cnt",
  format_count(
    negative_transactions
  ),
  "Must Be 0",
  rag_zero(
    negative_transactions
  ),
  "Transaction counts cannot be negative.",
  "Correct invalid transaction values."
)

add(
  "Missing Day Population",
  "pipeline1: traff_tbl_missing",
  if (is.null(traff_tbl_missing_validation)) {
    "Not supplied by Stage 1"
  } else {
    paste0(
      format_count(missing_day_count),
      " rows (",
      format_percentage(missing_day_rate, 4),
      ")"
    )
  },
  if (is.null(traff_tbl_missing_validation)) {
    "Not produced by Stage 1"
  } else {
    "Population Available"
  },
  if (is.null(traff_tbl_missing_validation)) {
    "NOT RUN"
  } else {
    "GREEN"
  },
  if (is.null(traff_tbl_missing_validation)) {
    "Stage 1 does not produce this optional validation population."
  } else {
    paste(
      "Pipeline 1 missing-day records carried into",
      "the Code 2 final output."
    )
  },
  if (is.null(traff_tbl_missing_validation)) {
    "No action required. This input is not part of the Stage 1 output contract."
  } else {
    paste(
      "Review major changes compared with the",
      "Pipeline 1 population."
    )
  }
)

add(
  "Zero Transaction Population",
  "pipeline1: traff_tbl_zero_trans",
  if (is.null(traff_tbl_zero_trans_validation)) {
    "Not supplied by Stage 1"
  } else {
    paste0(
      format_count(zero_transaction_count),
      " rows (",
      format_percentage(zero_transaction_rate, 4),
      ")"
    )
  },
  if (is.null(traff_tbl_zero_trans_validation)) {
    "Not produced by Stage 1"
  } else {
    "Population Available"
  },
  if (is.null(traff_tbl_zero_trans_validation)) {
    "NOT RUN"
  } else {
    "GREEN"
  },
  if (is.null(traff_tbl_zero_trans_validation)) {
    "Stage 1 does not produce this optional validation population."
  } else {
    paste(
      "Pipeline 1 zero-transaction records retained",
      "in the Code 2 final output."
    )
  },
  if (is.null(traff_tbl_zero_trans_validation)) {
    "No action required. This input is not part of the Stage 1 output contract."
  } else {
    paste(
      "Review unexpected changes compared with",
      "the Pipeline 1 population."
    )
  }
)

add(
  "Zero Transaction Rows In Training",
  "traffic_recipe_train",
  format_count(
    zero_transactions_in_training
  ),
  "Must Be 0",
  rag_zero(
    zero_transactions_in_training
  ),
  paste(
    "Zero-transaction rows should not be used",
    "for Code 2 training."
  ),
  "Remove zero-transaction rows from Code 2 training."
)

add(
  "Train Validation Overlap",
  "ssc_store_number + trans_date",
  format_count(
    train_validation_overlap
  ),
  "Must Be 0",
  train_validation_overlap_rag,
  paste(
    "Checks whether the same store-date exists",
    "in both Code 2 datasets."
  ),
  paste(
    "Save pre-recipe training and validation",
    "datasets when unavailable."
  )
)

add(
  "Previous Run Comparison",
  "All Features",
  previous_run_result,
  "Previous run required",
  previous_run_rag,
  paste(
    "Production feature drift requires a previous",
    "approved production output."
  ),
  "Provide the previous approved production output."
)

add(
  "Missing Traffic Values",
  "traffic_out",
  format_count(
    missing_traffic_values
  ),
  "Must Be 0",
  rag_zero(
    missing_traffic_values
  ),
  "All final records should contain traffic values.",
  "Investigate unscored or incomplete records."
)

add(
  "Infinite Traffic Values",
  "traffic_out",
  format_count(
    infinite_traffic_values
  ),
  "Must Be 0",
  rag_zero(
    infinite_traffic_values
  ),
  "Traffic values must be finite.",
  "Investigate transformation logic."
)

add(
  "Invalid Status Values",
  "complete_day_status",
  format_count(
    invalid_status_values
  ),
  "Must Be 0",
  rag_zero(
    invalid_status_values
  ),
  paste(
    "All output records must contain allowed",
    "status values."
  ),
  "Correct invalid status assignments."
)

add(
  "Output Reconciliation",
  "complete + complete_zero + missing + imputed",
  format_count(
    output_reconciliation
  ),
  "Must Be 0",
  rag_zero(
    output_reconciliation
  ),
  paste(
    "Allowed status populations must reconcile",
    "to final output rows."
  ),
  paste(
    "Investigate invalid, blank, or",
    "unreconciled statuses."
  )
)


# OVERALL STATUS ------------------------------------------------------------

completed_rag_values <- validation_report_tbl$RAG[
  validation_report_tbl$RAG %in%
    c(
      "GREEN",
      "AMBER",
      "RED"
    )
]

overall_status <- if (
  any(
    completed_rag_values == "RED"
  )
) {
  "RED"
} else if (
  any(
    completed_rag_values == "AMBER"
  )
) {
  "AMBER"
} else {
  "GREEN"
}

red_validation_count <- sum(
  validation_report_tbl$RAG == "RED"
)

amber_validation_count <- sum(
  validation_report_tbl$RAG == "AMBER"
)

not_run_validation_count <- sum(
  validation_report_tbl$RAG == "NOT RUN"
)

overall_business_meaning <- paste0(
  red_validation_count,
  " validation(s) failed, ",
  amber_validation_count,
  " validation(s) require review, and ",
  not_run_validation_count,
  " validation(s) were not run."
)

overall_action <- switch(
  overall_status,
  GREEN =
    "No action required.",
  AMBER =
    "Review AMBER validations before approval.",
  RED =
    "Resolve RED validations before approval."
)

add(
  "Model 2 Validation Status",
  "All Validations",
  overall_status,
  "Highest Severity Rule",
  overall_status,
  overall_business_meaning,
  overall_action
)


# VALIDATION GROUPS ---------------------------------------------------------

validation_report_tbl <-
  validation_report_tbl %>%
  mutate(
    `Validation Group` = case_when(
      `Validation Check` %in%
        c(
          "Training MSE",
          "Validation MSE",
          "Training RMSE",
          "Validation RMSE",
          "Training MAE",
          "Validation MAE",
          "Training R-Squared",
          "Validation R-Squared"
        ) ~
        "Model Accuracy",

      `Validation Check` %in%
        c(
          "MSE Degradation",
          "RMSE Degradation",
          "MAE Degradation",
          "R-Squared Reduction"
        ) ~
        "Model Performance",

      `Validation Check` ==
        "Classification Metrics Applicability" ~
        "Metric Applicability",

      `Validation Check` %in%
        c(
          "Final Model Artifact",
          "Portable XGBoost Artifact",
          "Prepared Recipe Artifact",
          "SageMaker Model Package",
          "Portable Model Prediction Test",
          "Tuning Artifact",
          "Best Parameters Artifact"
        ) ~
        "Pipeline Validation",

      `Validation Check` %in%
        c(
          "Training Dataset Row Count",
          "Validation Dataset Row Count",
          "Prediction Output File",
          "Final Output Row Count"
        ) ~
        "Dataset and Output Availability",

      `Validation Check` %in%
        c(
          "Duplicate Store-Date Records",
          "Missing Business Keys",
          "Negative Traffic Values",
          "Negative Transaction Values"
        ) ~
        "Data Quality Validation",

      `Validation Check` %in%
        c(
          "Missing Day Population",
          "Zero Transaction Population",
          "Zero Transaction Rows In Training"
        ) ~
        "Population Validation",

      `Validation Check` ==
        "Train Validation Overlap" ~
        "Data Leakage Validation",

      `Validation Check` ==
        "Previous Run Comparison" ~
        "Feature Drift Validation",

      `Validation Check` %in%
        c(
          "Missing Traffic Values",
          "Infinite Traffic Values"
        ) ~
        "Prediction Quality Validation",

      `Validation Check` %in%
        c(
          "Invalid Status Values",
          "Output Reconciliation"
        ) ~
        "Output Validation",

      `Validation Check` ==
        "Model 2 Validation Status" ~
        "Overall Validation",

      TRUE ~
        "Other Validation"
    )
  ) %>%
  relocate(
    `Validation Group`,
    .before =
      `Validation Check`
  )

executive_summary <-
  validation_report_tbl %>%
  filter(
    `Validation Check` ==
      "Model 2 Validation Status"
  )


# BEST PARAMETERS -----------------------------------------------------------

if (best_parameters_exist) {
  parameter_object <- get(
    "xgboost_best_params",
    inherits = TRUE
  )

  if (is.data.frame(parameter_object)) {
    best_parameters <- parameter_object
  } else {
    parameter_values <- unlist(
      parameter_object
    )

    best_parameters <- tibble(
      Parameter = if (
        is.null(
          names(
            parameter_values
          )
        )
      ) {
        paste0(
          "Parameter_",
          seq_along(
            parameter_values
          )
        )
      } else {
        names(
          parameter_values
        )
      },
      Value = as.character(
        parameter_values
      )
    )
  }
} else {
  best_parameters <- tibble(
    Parameter =
      "Not Available",
    Value =
      NA_character_
  )
}


# SAVE REPORTS --------------------------------------------------------------

write.csv(
  validation_report_tbl,
  validation_csv_file,
  row.names = FALSE,
  na = ""
)

write.csv(
  executive_summary,
  executive_summary_file,
  row.names = FALSE,
  na = ""
)

write.csv(
  status_counts,
  status_counts_file,
  row.names = FALSE,
  na = ""
)

write.csv(
  best_parameters,
  best_parameters_file,
  row.names = FALSE,
  na = ""
)

writexl::write_xlsx(
  list(
    Model2_Performance_Validation =
      validation_report_tbl,
    Executive_Summary =
      executive_summary,
    Status_Counts =
      status_counts,
    Best_Parameters =
      best_parameters
  ),
  validation_excel_file
)


# MODEL REGISTRY PERFORMANCE JSON ------------------------------------------

model_performance_summary <- list(
  model_metrics = list(
    training = list(
      mse =
        as.numeric(
          training_mse
        ),
      rmse =
        as.numeric(
          training_rmse
        ),
      mae =
        as.numeric(
          training_mae
        ),
      rsq =
        as.numeric(
          training_rsq
        )
    ),
    validation = list(
      mse =
        as.numeric(
          validation_mse
        ),
      rmse =
        as.numeric(
          validation_rmse
        ),
      mae =
        as.numeric(
          validation_mae
        ),
      rsq =
        as.numeric(
          validation_rsq
        )
    ),
    degradation_percent = list(
      mse =
        as.numeric(
          mse_degradation
        ),
      rmse =
        as.numeric(
          rmse_degradation
        ),
      mae =
        as.numeric(
          mae_degradation
        ),
      rsq_reduction =
        as.numeric(
          rsq_reduction
        )
    )
  ),
  validation_summary = list(
    overall_status =
      overall_status,
    validation_counts = list(
      red =
        as.integer(
          red_validation_count
        ),
      amber =
        as.integer(
          amber_validation_count
        ),
      not_run =
        as.integer(
          not_run_validation_count
        ),
      total =
        as.integer(
          nrow(
            validation_report_tbl
          )
        )
    )
  ),
  artifacts = list(
    model_rds =
      basename(
        model_file
      ),
    model_ubj =
      basename(
        model_ubj_file
      ),
    prepared_recipe =
      basename(
        recipe_file
      ),
    model_package =
      basename(
        model_package_file
      ),
    portable_prediction_test_passed =
      portable_model_prediction_passed,
    validation_report =
      basename(
        validation_excel_file
      )
  ),
  generated_at_utc = format(
    Sys.time(),
    tz = "UTC",
    format = "%Y-%m-%dT%H:%M:%SZ"
  )
)

jsonlite::write_json(
  model_performance_summary,
  model_performance_file,
  pretty = TRUE,
  auto_unbox = TRUE,
  na = "null",
  digits = NA
)

if (
  !file.exists(
    model_performance_file
  ) ||
    file.info(
      model_performance_file
    )$size <= 0
) {
  stop(
    "Model performance JSON was not created correctly.",
    call. = FALSE
  )
}


# FINAL OUTPUT VALIDATION ---------------------------------------------------

required_output_files <- c(
  validation_csv_file,
  executive_summary_file,
  status_counts_file,
  best_parameters_file,
  validation_excel_file,
  model_performance_file
)

missing_output_files <- required_output_files[
  !file.exists(required_output_files)
]

if (length(missing_output_files) > 0) {
  stop(
    paste0(
      "Required Model 2 validation outputs are missing:\n",
      paste(
        missing_output_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

output_file_information <- file.info(
  required_output_files
)

invalid_output_files <- required_output_files[
  is.na(
    output_file_information$size
  ) |
    output_file_information$size <= 0
]

if (length(invalid_output_files) > 0) {
  stop(
    paste0(
      "Model 2 validation outputs are empty:\n",
      paste(
        invalid_output_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# SAVE MODULE 09 SUMMARY AND PIPELINE STATUS -------------------------------

validation_summary_rds <- file.path(
  module_09_dir,
  "validation_summary.rds"
)

validation_status_file <- file.path(
  validation_dir,
  "stage2_validation_status.json"
)

validation_summary <- list(
  model_version = model_version,
  overall_status = overall_status,
  red_validation_count = as.integer(red_validation_count),
  amber_validation_count = as.integer(amber_validation_count),
  not_run_validation_count = as.integer(not_run_validation_count),
  total_validations = as.integer(nrow(validation_report_tbl)),
  generated_at_utc = format(
    Sys.time(),
    tz = "UTC",
    format = "%Y-%m-%dT%H:%M:%SZ"
  )
)

write_rds_atomic(
  validation_summary,
  validation_summary_rds,
  "Module 09 validation summary"
)

# GREEN is emitted only when the existing production RAG result is GREEN.
validation_status <- list(
  stage = "STAGE2",
  status = as.character(overall_status),
  model_version = model_version
)

jsonlite::write_json(
  validation_status,
  validation_status_file,
  pretty = TRUE,
  auto_unbox = TRUE
)

validate_file(validation_status_file, "Stage 2 validation status")
validate_file(validation_summary_rds, "Module 09 validation summary")


# FINAL STATUS --------------------------------------------------------------

message(
  "MODEL_2_VALIDATION_COMPLETE",
  "\nOverall model status: ",
  overall_status,
  "\nRed validations: ",
  red_validation_count,
  "\nAmber validations: ",
  amber_validation_count,
  "\nNot-run validations: ",
  not_run_validation_count,
  "\nValidation report: ",
  validation_excel_file,
  "\nModel performance JSON: ",
  model_performance_file
)