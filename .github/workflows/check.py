# ==================================================
# SCRIPT 2: IMPUTED TRAFFIC MODEL REFRESH
# MODULE 07: MODEL TUNING AND TRAINING
# ==================================================

source("Code/00_packages_and_configuration.R")

message("MODULE 07 STARTED")


# LOAD INPUTS ---------------------------------------------------------------

input_files <- file.path(
  rds_dir,
  c(
    "traffic_recipe_train.rds",
    "traffic_recipe_valid.rds",
    "traffic_recipe_prep.rds"
  )
)

missing_input_files <- input_files[
  !file.exists(input_files)
]

if (length(missing_input_files) > 0) {
  stop(
    "Module 07 input files are missing:\n",
    paste(
      missing_input_files,
      collapse = "\n"
    ),
    call. = FALSE
  )
}

traffic_recipe_train <- readRDS(
  input_files[1]
)

traffic_recipe_valid <- readRDS(
  input_files[2]
)

traffic_recipe_prep <- readRDS(
  input_files[3]
)


# VALIDATE MODEL DATASETS ---------------------------------------------------

if (
  nrow(traffic_recipe_train) != 50000 ||
  nrow(traffic_recipe_valid) != 10000
) {
  stop(
    "Unexpected model dataset sizes: training=",
    nrow(traffic_recipe_train),
    ", validation=",
    nrow(traffic_recipe_valid),
    call. = FALSE
  )
}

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

imputed_model_rds <- file.path(
  model_dir,
  "official_imputed_model_Q4_2025_update_1.2.26.rds"
)

imputed_model_ubj <- file.path(
  model_dir,
  "official_imputed_model_Q4_2025_update_1.2.26.ubj"
)

imputed_recipe_rds <- file.path(
  model_dir,
  "imputed_traffic_recipe_prep.rds"
)

validation_workbook <- file.path(
  validation_dir,
  "Traffic_IMPUTED_1.2.25.xlsx"
)

session_info_file <- file.path(
  model_dir,
  "imputed_model_session_info.txt"
)

package_versions_file <- file.path(
  model_dir,
  "imputed_model_package_versions.csv"
)

model_metadata_file <- file.path(
  model_dir,
  "imputed_model_training_metadata.csv"
)


# SAVE MODEL ARTIFACTS ------------------------------------------------------

writexl::write_xlsx(
  validation_prediction,
  validation_workbook
)

saveRDS(
  imputed_traffic_final_model,
  imputed_model_rds
)

xgboost::xgb.save(
  imputed_traffic_final_model$fit,
  imputed_model_ubj
)

saveRDS(
  traffic_recipe_prep,
  imputed_recipe_rds
)

saveRDS(
  xgboost_tuned,
  file.path(
    rds_dir,
    "xgboost_tuned.rds"
  )
)

saveRDS(
  xgboost_best_params,
  file.path(
    rds_dir,
    "xgboost_best_params.rds"
  )
)

saveRDS(
  folds,
  file.path(
    rds_dir,
    "xgboost_cv_folds.rds"
  )
)

saveRDS(
  xgboost_grid,
  file.path(
    rds_dir,
    "xgboost_tuning_grid.rds"
  )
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
  imputed_model_rds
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
ubj_verification_model$fit <- xgboost::xgb.load(imputed_model_ubj)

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
  imputed_model_rds,
  imputed_model_ubj,
  imputed_recipe_rds,
  validation_workbook,
  session_info_file,
  package_versions_file,
  model_metadata_file,
  file.path(
    rds_dir,
    "xgboost_tuned.rds"
  ),
  file.path(
    rds_dir,
    "xgboost_best_params.rds"
  ),
  file.path(
    rds_dir,
    "xgboost_cv_folds.rds"
  ),
  file.path(
    rds_dir,
    "xgboost_tuning_grid.rds"
  )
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
  imputed_model_rds,
  "\nModel UBJ: ",
  imputed_model_ubj,
  "\nRecipe RDS: ",
  imputed_recipe_rds,
  "\nValidation workbook: ",
  validation_workbook,
  "\nTraining metadata: ",
  model_metadata_file,
  "\nPortable model verification rows: ",
  verification_rows,
  "\nMaximum RDS vs UBJ prediction difference: ",
  format(
    portable_prediction_difference,
    scientific = TRUE
  )
)
