# ==================================================
# SCRIPT 2: IMPUTED TRAFFIC MODEL REFRESH
# MODULE 07: MODEL TUNING AND TRAINING
# ==================================================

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
module_03_dir <- file.path(rds_output_dir, "module03")

dir.create(module_07_dir, recursive = TRUE, showWarnings = FALSE)
validate_directory(module_06_dir, "Module 06 input directory")
validate_directory(module_07_dir, "Module 07 output directory")
validate_directory(module_03_dir, "Module 03 input directory")

# Module 06 currently produces these names. They are the baked recipe outputs.
training_file <- file.path(module_06_dir, "traffic_recipe_train.rds")
validation_file <- file.path(module_06_dir, "traffic_recipe_valid.rds")
prepared_recipe_file <- file.path(module_06_dir, "traffic_recipe_prep.rds")

# Also accept the canonical aliases if Module 06 is updated to the architecture
# document's artifact names without changing the underlying data.
if (!file.exists(training_file)) {
  training_file <- file.path(module_06_dir, "baked_training_data.rds")
}
if (!file.exists(validation_file)) {
  validation_file <- file.path(module_06_dir, "baked_validation_data.rds")
}
if (!file.exists(prepared_recipe_file)) {
  prepared_recipe_file <- file.path(module_06_dir, "imputed_traffic_recipe_prep.rds")
}

input_files <- c(
  training = training_file,
  validation = validation_file,
  prepared_recipe = prepared_recipe_file
)
for (input_name in names(input_files)) {
  validate_file(input_files[[input_name]], paste("Module 07 input", input_name))
}

message("MODULE 07 STARTED")


# LOAD INPUTS ---------------------------------------------------------------

traffic_recipe_train <- readRDS(input_files[["training"]])
traffic_recipe_valid <- readRDS(input_files[["validation"]])
traffic_recipe_prep <- readRDS(input_files[["prepared_recipe"]])


# VALIDATE MODEL DATASETS ---------------------------------------------------
#
# Module 06 requests up to 50,000 training rows and 10,000 validation rows.
# Its safe_sample() function caps each sample at the number of rows actually
# available. Therefore, these are maximum sample sizes, not fixed row counts.
# Do not reject a valid smaller dataset merely because it contains fewer rows.
#
# Preserve the upstream sampling logic and validate only that both datasets
# contain usable observations.
# ---------------------------------------------------------------------------

if (nrow(traffic_recipe_train) == 0L) {
  stop(
    "Training dataset is empty. Check Module 06 training population and sampling.",
    call. = FALSE
  )
}

if (nrow(traffic_recipe_valid) == 0L) {
  stop(
    "Validation dataset is empty. Check Module 06 validation population and sampling.",
    call. = FALSE
  )
}

message(
  "Training rows received from Module 06: ",
  format(nrow(traffic_recipe_train), big.mark = ",")
)

message(
  "Validation rows received from Module 06: ",
  format(nrow(traffic_recipe_valid), big.mark = ",")
)

if (
  !"traffic_out" %in% names(traffic_recipe_train) ||
  !"traffic_out" %in% names(traffic_recipe_valid)
) {
  stop(
    "The traffic_out outcome column is missing from ",
    "the prepared model datasets.",
    call. = FALSE
  )
}

if (
  !identical(
    names(traffic_recipe_train),
    names(traffic_recipe_valid)
  )
) {
  stop(
    "Training and validation feature columns do not match.",
    call. = FALSE
  )
}

if (
  any(!is.finite(traffic_recipe_train$traffic_out)) ||
  any(!is.finite(traffic_recipe_valid$traffic_out))
) {
  stop(
    "Training or validation traffic_out contains ",
    "non-finite values.",
    call. = FALSE
  )
}


# REPRODUCIBILITY SETTINGS --------------------------------------------------
#
# Module 07 executes in a separate R process in SageMaker.
# Reset the seed here so cross-validation folds, tuning-grid construction,
# and XGBoost training are reproducible.
#
# nthread = 1 minimizes floating-point variation caused by parallel
# XGBoost execution.

model_seed <- 123L

set.seed(model_seed)


# XGBOOST TUNING ------------------------------------------------------------

training_start <- Sys.time()

xgboost_model <- parsnip::boost_tree(
  mode = "regression",
  trees = 1000,
  min_n = tune::tune(),
  tree_depth = tune::tune(),
  learn_rate = tune::tune(),
  loss_reduction = tune::tune()
) %>%
  parsnip::set_engine(
    "xgboost",
    objective = "reg:squarederror",
    seed = model_seed,
    nthread = 1
  )


# Use a fixed seed immediately before fold construction.

set.seed(model_seed)

folds <- rsample::vfold_cv(
  traffic_recipe_train,
  v = 3,
  repeats = 1
)


xgboost_wf <- workflows::workflow() %>%
  workflows::add_model(
    xgboost_model
  ) %>%
  workflows::add_formula(
    traffic_out ~ .
  )


xgboost_params <- dials::parameters(
  dials::min_n(),
  dials::tree_depth(),
  dials::learn_rate(),
  dials::loss_reduction()
)


# Use a fixed seed immediately before generating the tuning grid.

set.seed(model_seed)

xgboost_grid <- dials::grid_max_entropy(
  xgboost_params,
  size = 30
)


# Use a fixed seed immediately before tuning.

set.seed(model_seed)

xgboost_tuned <- tune::tune_grid(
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
    parallel_over = "resamples",
    allow_par = FALSE,
    save_pred = TRUE
  )
)


# SELECT BEST PARAMETERS ----------------------------------------------------

xgboost_best_params <- xgboost_tuned %>%
  tune::select_best(
    metric = "mae"
  )


# FINAL MODEL ---------------------------------------------------------------

xgboost_model_final <- xgboost_model %>%
  tune::finalize_model(
    xgboost_best_params
  )


# Reset the seed immediately before fitting the final model.

set.seed(model_seed)

imputed_traffic_final_model <- xgboost_model_final %>%
  parsnip::fit(
    formula = traffic_out ~ .,
    data = traffic_recipe_train
  )

training_end <- Sys.time()


# MODEL METRICS -------------------------------------------------------------

train_prediction <- imputed_traffic_final_model %>%
  predict(
    new_data = traffic_recipe_train
  ) %>%
  dplyr::bind_cols(
    traffic_recipe_train
  )

validation_prediction <- imputed_traffic_final_model %>%
  predict(
    new_data = traffic_recipe_valid
  ) %>%
  dplyr::bind_cols(
    traffic_recipe_valid
  )


xgboost_score_train <- train_prediction %>%
  yardstick::metrics(
    truth = traffic_out,
    estimate = .pred
  )

xgboost_score_valid <- validation_prediction %>%
  yardstick::metrics(
    truth = traffic_out,
    estimate = .pred
  )


# VALIDATE PREDICTIONS ------------------------------------------------------

if (
  any(!is.finite(train_prediction$.pred)) ||
  any(!is.finite(validation_prediction$.pred))
) {
  stop(
    "The trained model produced non-finite predictions.",
    call. = FALSE
  )
}


# OUTPUT PATHS --------------------------------------------------------------

official_model_rds <- file.path(
  model_rds_output_dir,
  paste0("official_imputed_traffic_model_", model_version, ".rds")
)

official_model_ubj <- file.path(
  model_ubj_output_dir,
  paste0("official_imputed_traffic_model_", model_version, ".ubj")
)

official_model_json <- file.path(
  model_json_output_dir,
  paste0("official_imputed_traffic_model_", model_version, ".json")
)

official_recipe_rds <- file.path(
  model_rds_output_dir,
  paste0("imputed_traffic_recipe_prep_", model_version, ".rds")
)

official_converter_rds <- file.path(
  model_rds_output_dir,
  paste0("transaction_converter_", model_version, ".rds")
)

validation_workbook <- file.path(
  evaluation_output_dir,
  paste0("imputed_traffic_model_evaluation_", model_version, ".xlsx")
)

session_info_file <- file.path(
  reports_output_dir,
  "imputed_model_session_info.txt"
)

package_versions_file <- file.path(
  reports_output_dir,
  "imputed_model_package_versions.csv"
)

model_metadata_file <- file.path(
  reports_output_dir,
  "imputed_model_training_metadata.csv"
)

tuning_results_file <- file.path(module_07_dir, "tuning_results.rds")
best_parameters_file <- file.path(module_07_dir, "best_parameters.rds")
training_metrics_file <- file.path(module_07_dir, "training_metrics.rds")
validation_metrics_file <- file.path(module_07_dir, "validation_metrics.rds")
cv_folds_file <- file.path(module_07_dir, "xgboost_cv_folds.rds")
tuning_grid_file <- file.path(module_07_dir, "xgboost_tuning_grid.rds")

# SAVE MODEL ARTIFACTS ------------------------------------------------------

writexl::write_xlsx(
  validation_prediction,
  validation_workbook
)

saveRDS(
  imputed_traffic_final_model,
  official_model_rds
)

xgboost::xgb.save(
  imputed_traffic_final_model$fit,
  official_model_ubj
)

# JSON-format XGBoost artifact for portable inspection/deployment.
xgboost::xgb.save(
  imputed_traffic_final_model$fit,
  official_model_json
)

saveRDS(
  traffic_recipe_prep,
  official_recipe_rds
)

saveRDS(
  xgboost_tuned,
  tuning_results_file
)

saveRDS(
  xgboost_best_params,
  best_parameters_file
)

saveRDS(
  folds,
  cv_folds_file
)

saveRDS(
  xgboost_grid,
  tuning_grid_file
)

# Standardized metrics consumed by Module 09.
write_rds_atomic(
  xgboost_score_train,
  training_metrics_file,
  "Module 07 training metrics"
)
write_rds_atomic(
  xgboost_score_valid,
  validation_metrics_file,
  "Module 07 validation metrics"
)

# Publish the exact prepared recipe and Module 03 transaction converter
# as versioned Stage 2 model artifacts.
write_rds_atomic(
  traffic_recipe_prep,
  official_recipe_rds,
  "Official Stage 2 prepared recipe"
)

module_03_converter_file <- file.path(
  module_03_dir,
  "transaction_converter.rds"
)
validate_file(
  module_03_converter_file,
  "Module 03 transaction converter"
)
transaction_converter <- readRDS(module_03_converter_file)
write_rds_atomic(
  transaction_converter,
  official_converter_rds,
  "Official Stage 2 transaction converter"
)


# SAVE SESSION AND PACKAGE INFORMATION -------------------------------------

writeLines(
  capture.output(
    sessionInfo()
  ),
  session_info_file
)

package_versions <- tibble::tibble(
  package = c(
    "R",
    "xgboost",
    "parsnip",
    "recipes",
    "tidymodels",
    "tune",
    "dials",
    "rsample",
    "workflows",
    "yardstick"
  ),
  version = c(
    R.version.string,
    as.character(
      packageVersion("xgboost")
    ),
    as.character(
      packageVersion("parsnip")
    ),
    as.character(
      packageVersion("recipes")
    ),
    as.character(
      packageVersion("tidymodels")
    ),
    as.character(
      packageVersion("tune")
    ),
    as.character(
      packageVersion("dials")
    ),
    as.character(
      packageVersion("rsample")
    ),
    as.character(
      packageVersion("workflows")
    ),
    as.character(
      packageVersion("yardstick")
    )
  )
)

readr::write_csv(
  package_versions,
  package_versions_file
)


# SAVE TRAINING METADATA ----------------------------------------------------

model_metadata <- tibble::tibble(
  model_seed = model_seed,
  xgboost_nthread = 1L,
  training_rows = nrow(
    traffic_recipe_train
  ),
  validation_rows = nrow(
    traffic_recipe_valid
  ),
  model_columns = ncol(
    traffic_recipe_train
  ),
  tuning_grid_size = nrow(
    xgboost_grid
  ),
  cross_validation_folds = 3L,
  trees = 1000L,
  selected_min_n =
    xgboost_best_params$min_n,
  selected_tree_depth =
    xgboost_best_params$tree_depth,
  selected_learn_rate =
    xgboost_best_params$learn_rate,
  selected_loss_reduction =
    xgboost_best_params$loss_reduction,
  training_start =
    format(
      training_start,
      "%Y-%m-%d %H:%M:%S %Z"
    ),
  training_end =
    format(
      training_end,
      "%Y-%m-%d %H:%M:%S %Z"
    )
)

readr::write_csv(
  model_metadata,
  model_metadata_file
)


# VERIFY THE SAVED RDS MODEL INDEPENDENTLY -------------------------------
#
# The RDS model_fit object is the canonical Stage 4 inference artifact.
# It must contain a fitted XGBoost booster and must predict without
# loading or replacing its booster from the UBJ file.

verification_rows <- min(
  5L,
  nrow(traffic_recipe_valid)
)

verification_data <- traffic_recipe_valid[
  seq_len(verification_rows),
  ,
  drop = FALSE
]

rds_verification_model <- readRDS(
  official_model_rds
)

if (!inherits(rds_verification_model, "model_fit")) {
  stop(
    "Saved RDS is not a valid parsnip model_fit object.",
    call. = FALSE
  )
}

if (
  !any(
    class(rds_verification_model$fit) %in%
      c("xgb.Booster", "_xgb.Booster")
  )
) {
  stop(
    "Saved RDS does not contain a fitted XGBoost booster.",
    call. = FALSE
  )
}

rds_verification_prediction <- predict(
  rds_verification_model,
  new_data = verification_data
)

original_verification_prediction <- predict(
  imputed_traffic_final_model,
  new_data = verification_data
)

if (
  !".pred" %in% names(rds_verification_prediction) ||
  any(!is.finite(rds_verification_prediction$.pred))
) {
  stop(
    "Standalone RDS model prediction test failed.",
    call. = FALSE
  )
}

rds_prediction_difference <- max(
  abs(
    original_verification_prediction$.pred -
      rds_verification_prediction$.pred
  ),
  na.rm = TRUE
)

if (
  !is.finite(rds_prediction_difference) ||
  rds_prediction_difference > 1e-10
) {
  stop(
    "Saved RDS predictions differ from the in-memory model. ",
    "Maximum difference: ",
    rds_prediction_difference,
    call. = FALSE
  )
}

message(
  "STANDALONE_RDS_MODEL_VERIFIED",
  " | max prediction difference: ",
  format(rds_prediction_difference, scientific = TRUE)
)


# VERIFY UBJ ARTIFACT SEPARATELY -------------------------------------------
# UBJ is retained as a secondary portable booster artifact. Stage 4
# should use the RDS artifact and does not need this file.

ubj_verification_model <- imputed_traffic_final_model
ubj_verification_model$fit <- xgboost::xgb.load(official_model_ubj)

ubj_verification_prediction <- predict(
  ubj_verification_model,
  new_data = verification_data
)

ubj_prediction_difference <- max(
  abs(
    original_verification_prediction$.pred -
      ubj_verification_prediction$.pred
  ),
  na.rm = TRUE
)

if (
  !is.finite(ubj_prediction_difference) ||
  ubj_prediction_difference > 1e-10
) {
  stop(
    "Secondary UBJ verification failed. Maximum difference: ",
    ubj_prediction_difference,
    call. = FALSE
  )
}


# VERIFY ALL REQUIRED FILES -------------------------------------------------

required_output_files <- c(
  official_model_rds,
  official_model_ubj,
  official_recipe_rds,
  validation_workbook,
  session_info_file,
  package_versions_file,
  model_metadata_file,
  tuning_results_file,
  best_parameters_file,
  cv_folds_file,
  tuning_grid_file,
  official_model_json,
  official_converter_rds,
  training_metrics_file,
  validation_metrics_file
)

missing_output_files <- required_output_files[
  !file.exists(required_output_files)
]

if (length(missing_output_files) > 0) {
  stop(
    "Module 07 failed to create required outputs:\n",
    paste(
      missing_output_files,
      collapse = "\n"
    ),
    call. = FALSE
  )
}


# MODULE SUMMARY ------------------------------------------------------------

training_minutes <- as.numeric(
  difftime(
    training_end,
    training_start,
    units = "mins"
  )
)

message(
  "Selected XGBoost parameters:"
)

print(
  xgboost_best_params
)

message(
  "Training metrics:"
)

print(
  xgboost_score_train
)

message(
  "Validation metrics:"
)

print(
  xgboost_score_valid
)

message(
  "MODULE 07 COMPLETE",
  "\nModel seed: ",
  model_seed,
  "\nXGBoost threads: 1",
  "\nTraining rows: ",
  format(
    nrow(traffic_recipe_train),
    big.mark = ","
  ),
  "\nValidation rows: ",
  format(
    nrow(traffic_recipe_valid),
    big.mark = ","
  ),
  "\nModel columns: ",
  ncol(traffic_recipe_train),
  "\nTraining minutes: ",
  round(
    training_minutes,
    2
  ),
  "\nModel RDS: ",
  official_model_rds,
  "\nModel UBJ: ",
  official_model_ubj,
  "\nRecipe RDS: ",
  official_recipe_rds,
  "\nValidation workbook: ",
  validation_workbook,
  "\nTraining metadata: ",
  model_metadata_file,
  "\nPortable model verification rows: ",
  verification_rows,
  "\nMaximum RDS vs UBJ prediction difference: ",
  format(
    ubj_prediction_difference,
    scientific = TRUE
  )
)