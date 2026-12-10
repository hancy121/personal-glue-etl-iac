# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 07: MODEL TUNING AND TRAINING
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = FALSE
)

# =============================================================================
# MODULE 07 LOCAL SAFE RDS WRITER
#
# The currently deployed Module 00 does not define write_rds_safely().
# Module 07 therefore defines the helper locally before using it.
# =============================================================================

write_rds_safely <- function(
  object,
  output_file
) {
  if (
    !is.character(output_file) ||
    length(output_file) != 1L ||
    is.na(output_file) ||
    !nzchar(trimws(output_file))
  ) {
    stop(
      "write_rds_safely received an invalid output path.",
      call. = FALSE
    )
  }

  output_directory <- dirname(
    output_file
  )

  dir.create(
    output_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(output_directory)) {
    stop(
      paste0(
        "Could not create the RDS output directory:\n",
        output_directory
      ),
      call. = FALSE
    )
  }

  temporary_file <- paste0(
    output_file,
    ".tmp"
  )

  if (file.exists(temporary_file)) {
    unlink(
      temporary_file,
      force = TRUE
    )
  }

  saveRDS(
    object,
    temporary_file,
    compress = TRUE
  )

  if (
    !file.exists(temporary_file) ||
    is.na(file.info(temporary_file)$size) ||
    file.info(temporary_file)$size <= 0
  ) {
    stop(
      paste0(
        "Temporary RDS was not created correctly:\n",
        temporary_file
      ),
      call. = FALSE
    )
  }

  tryCatch(
    {
      readRDS(
        temporary_file
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Temporary RDS could not be read:\n",
          temporary_file,
          "\nReason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )

  if (file.exists(output_file)) {
    unlink(
      output_file,
      force = TRUE
    )
  }

  rename_successful <- file.rename(
    temporary_file,
    output_file
  )

  if (!isTRUE(rename_successful)) {
    copy_successful <- file.copy(
      temporary_file,
      output_file,
      overwrite = TRUE,
      copy.mode = TRUE,
      copy.date = TRUE
    )

    if (!isTRUE(copy_successful)) {
      stop(
        paste0(
          "Could not finalize the RDS output:\n",
          output_file
        ),
        call. = FALSE
      )
    }

    unlink(
      temporary_file,
      force = TRUE
    )
  }

  if (
    !file.exists(output_file) ||
    is.na(file.info(output_file)$size) ||
    file.info(output_file)$size <= 0
  ) {
    stop(
      paste0(
        "Final RDS is missing or empty:\n",
        output_file
      ),
      call. = FALSE
    )
  }

  invisible(
    output_file
  )
}


message("")
message("============================================================")
message("MODULE 07 STARTED")
message("============================================================")

# -----------------------------------------------------------------------------
# LOAD MODULE 06 OUTPUTS
# -----------------------------------------------------------------------------

module_06_dir <- file.path(
  rds_output_dir,
  "module06"
)

module_06_files <- c(
  traffic_recipe_train = file.path(
    module_06_dir,
    "traffic_recipe_train.rds"
  ),
  traffic_recipe_valid = file.path(
    module_06_dir,
    "traffic_recipe_valid.rds"
  ),
  traffic_recipe_prep = file.path(
    module_06_dir,
    "traffic_recipe_prep.rds"
  )
)

for (input_name in names(module_06_files)) {
  validate_file(
    module_06_files[[input_name]],
    paste0("Module 06 ", input_name)
  )
}

traffic_recipe_train <- readRDS(
  module_06_files[["traffic_recipe_train"]]
)

traffic_recipe_valid <- readRDS(
  module_06_files[["traffic_recipe_valid"]]
)

traffic_recipe_prep <- readRDS(
  module_06_files[["traffic_recipe_prep"]]
)

if (
  nrow(traffic_recipe_train) == 0L ||
  nrow(traffic_recipe_valid) == 0L
) {
  stop(
    "Training or validation data contains zero rows.",
    call. = FALSE
  )
}

validate_required_columns(
  traffic_recipe_train,
  "traffic_out",
  "traffic_recipe_train"
)

validate_required_columns(
  traffic_recipe_valid,
  "traffic_out",
  "traffic_recipe_valid"
)

if (!identical(
  names(traffic_recipe_train),
  names(traffic_recipe_valid)
)) {
  stop(
    "Training and validation feature schemas do not match.",
    call. = FALSE
  )
}

if (!inherits(traffic_recipe_prep, "recipe")) {
  stop(
    "Module 06 prepared recipe is not a recipe object.",
    call. = FALSE
  )
}

message(
  "Training rows: ",
  format(nrow(traffic_recipe_train), big.mark = ",")
)

message(
  "Validation rows: ",
  format(nrow(traffic_recipe_valid), big.mark = ",")
)

message(
  "Baked columns: ",
  ncol(traffic_recipe_train)
)

# -----------------------------------------------------------------------------
# PARALLEL BACKEND
# -----------------------------------------------------------------------------

available_workers <- parallelly::availableCores()
workers_to_use <- min(
  parallel_workers,
  available_workers
)

workers_to_use <- max(
  1L,
  workers_to_use
)

doFuture::registerDoFuture()

future::plan(
  future::multisession,
  workers = workers_to_use
)

message(
  "Parallel workers: ",
  workers_to_use
)

# -----------------------------------------------------------------------------
# XGBOOST SPECIFICATION
# -----------------------------------------------------------------------------

xgboost_model <- parsnip::boost_tree(
  mode = "regression",
  trees = xgboost_tree_count,
  min_n = tune::tune(),
  tree_depth = tune::tune(),
  learn_rate = tune::tune(),
  loss_reduction = tune::tune()
) %>%
  parsnip::set_engine(
    "xgboost",
    objective = "reg:squarederror"
  )

# -----------------------------------------------------------------------------
# CROSS-VALIDATION AND WORKFLOW
# -----------------------------------------------------------------------------

set.seed(training_seed)

folds <- rsample::vfold_cv(
  traffic_recipe_train,
  v = cross_validation_folds
)

xgboost_wf <- workflows::workflow() %>%
  workflows::add_model(
    xgboost_model
  ) %>%
  workflows::add_formula(
    traffic_out ~ .
  )

# -----------------------------------------------------------------------------
# HYPERPARAMETER GRID
# -----------------------------------------------------------------------------

xgboost_params <- dials::parameters(
  dials::min_n(),
  dials::tree_depth(),
  dials::learn_rate(),
  dials::loss_reduction()
)

set.seed(training_seed)

xgboost_grid <- dials::grid_max_entropy(
  xgboost_params,
  size = tuning_grid_size
)

# -----------------------------------------------------------------------------
# MODEL TUNING
# -----------------------------------------------------------------------------

xgboost_tuned <- tryCatch(
  tune::tune_grid(
    object = xgboost_wf,
    resamples = folds,
    grid = xgboost_grid,
    metrics = yardstick::metric_set(
      yardstick::mae,
      yardstick::rmse,
      yardstick::rsq
    ),
    control = tune::control_grid(
      verbose = TRUE,
      parallel_over = "resamples"
    )
  ),
  finally = {
    future::plan(
      future::sequential
    )
  }
)

message("")
message("Best RMSE candidates:")
print(
  tune::show_best(
    xgboost_tuned,
    metric = "rmse"
  )
)

# -----------------------------------------------------------------------------
# FINAL MODEL
# -----------------------------------------------------------------------------

xgboost_best_params <- tune::select_best(
  xgboost_tuned,
  metric = "rmse"
)

xgboost_model_final <- tune::finalize_model(
  xgboost_model,
  xgboost_best_params
)

missing_day_model_final <- parsnip::fit(
  xgboost_model_final,
  formula = traffic_out ~ .,
  data = traffic_recipe_train
)

if (
  !inherits(
    missing_day_model_final,
    "model_fit"
  ) ||
  !inherits(
    missing_day_model_final$fit,
    "xgb.Booster"
  )
) {
  stop(
    "Final fit did not produce a parsnip XGBoost model.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------------
# TRAINING METRICS
# -----------------------------------------------------------------------------

train_prediction <- predict(
  missing_day_model_final,
  new_data = traffic_recipe_train
) %>%
  dplyr::bind_cols(
    traffic_recipe_train
  )

xgboost_score_train <- yardstick::metrics(
  train_prediction,
  truth = traffic_out,
  estimate = .pred
)

# -----------------------------------------------------------------------------
# VALIDATION METRICS
# -----------------------------------------------------------------------------

train_prediction_valid <- predict(
  missing_day_model_final,
  new_data = traffic_recipe_valid
) %>%
  dplyr::bind_cols(
    traffic_recipe_valid
  )

xgboost_score_valid <- yardstick::metrics(
  train_prediction_valid,
  truth = traffic_out,
  estimate = .pred
)

message("")
message("Training metrics:")
print(xgboost_score_train)

message("")
message("Validation metrics:")
print(xgboost_score_valid)

# -----------------------------------------------------------------------------
# SAVE EVALUATION OUTPUT
# -----------------------------------------------------------------------------

validation_workbook_file <- file.path(
  evaluation_output_dir,
  paste0(
    "Traffic_MISSING_",
    model_version,
    ".xlsx"
  )
)

dir.create(
  dirname(validation_workbook_file),
  recursive = TRUE,
  showWarnings = FALSE
)

writexl::write_xlsx(
  list(
    Validation_Predictions =
      train_prediction_valid,
    Training_Metrics =
      xgboost_score_train,
    Validation_Metrics =
      xgboost_score_valid,
    Best_Parameters =
      xgboost_best_params
  ),
  validation_workbook_file
)

# -----------------------------------------------------------------------------
# SAVE MODEL ARTIFACTS
#
# RDS contains the complete parsnip model.
# JSON and UBJ contain the native XGBoost booster from the same fitted model.
# -----------------------------------------------------------------------------

missing_days_recipe_rds <- file.path(
  rds_output_dir,
  paste0(
    "missing_days_recipe_prep_",
    model_version,
    ".rds"
  )
)

write_rds_safely(
  missing_day_model_final,
  model_rds_file
)

write_rds_safely(
  traffic_recipe_prep,
  missing_days_recipe_rds
)

dir.create(
  dirname(model_json_file),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  dirname(model_ubj_file),
  recursive = TRUE,
  showWarnings = FALSE
)

xgboost::xgb.save(
  missing_day_model_final$fit,
  model_json_file
)

xgboost::xgb.save(
  missing_day_model_final$fit,
  model_ubj_file
)

# -----------------------------------------------------------------------------
# SAVE MODULE 07 INTERMEDIATE OUTPUTS
# -----------------------------------------------------------------------------

module_07_dir <- file.path(
  rds_output_dir,
  "module07"
)

dir.create(
  module_07_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

module_07_outputs <- list(
  xgboost_grid = xgboost_grid,
  xgboost_folds = folds,
  xgboost_tuned = xgboost_tuned,
  xgboost_best_params =
    xgboost_best_params,
  xgboost_train_metrics =
    xgboost_score_train,
  xgboost_valid_metrics =
    xgboost_score_valid
)

for (output_name in names(module_07_outputs)) {
  output_file <- file.path(
    module_07_dir,
    paste0(output_name, ".rds")
  )

  write_rds_safely(
    module_07_outputs[[output_name]],
    output_file
  )

  validate_file(
    output_file,
    paste0("Module 07 ", output_name)
  )
}

# -----------------------------------------------------------------------------
# VERIFY ARTIFACTS CAN BE LOADED
# -----------------------------------------------------------------------------

model_artifacts <- c(
  model_rds = model_rds_file,
  prepared_recipe = missing_days_recipe_rds,
  model_json = model_json_file,
  model_ubj = model_ubj_file,
  validation_workbook =
    validation_workbook_file
)

for (artifact_name in names(model_artifacts)) {
  validate_file(
    model_artifacts[[artifact_name]],
    artifact_name
  )
}

restored_model <- readRDS(
  model_rds_file
)

restored_recipe <- readRDS(
  missing_days_recipe_rds
)

restored_json <- xgboost::xgb.load(
  model_json_file
)

restored_ubj <- xgboost::xgb.load(
  model_ubj_file
)

if (
  !inherits(restored_model, "model_fit") ||
  !inherits(restored_model$fit, "xgb.Booster")
) {
  stop(
    "Saved RDS is not a valid parsnip XGBoost model.",
    call. = FALSE
  )
}

if (!inherits(restored_recipe, "recipe")) {
  stop(
    "Saved preprocessing artifact is not a recipe.",
    call. = FALSE
  )
}

if (
  !inherits(restored_json, "xgb.Booster") ||
  !inherits(restored_ubj, "xgb.Booster")
) {
  stop(
    "JSON or UBJ artifact is not a valid XGBoost booster.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------------
# MODULE SUMMARY
# -----------------------------------------------------------------------------

message("")
message("============================================================")
message("MODULE 07 COMPLETE")
message("============================================================")
message("Model RDS: ", model_rds_file)
message("Prepared recipe: ", missing_days_recipe_rds)
message("Model JSON: ", model_json_file)
message("Model UBJ: ", model_ubj_file)
message(
  "Validation workbook: ",
  validation_workbook_file
)
message(
  "Training rows: ",
  format(nrow(traffic_recipe_train), big.mark = ",")
)
message(
  "Validation rows: ",
  format(nrow(traffic_recipe_valid), big.mark = ",")
)
message("MODULE 07 FINISHED")
