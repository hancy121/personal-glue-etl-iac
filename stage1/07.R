
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 07: MODEL TUNING AND TRAINING
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 07 STARTED")


# ==================================================
# SAFE RDS READER
# ==================================================

read_required_rds <- function(file_path, object_name) {

  if (!file.exists(file_path)) {
    stop(
      object_name, " was not found: ", file_path,
      call. = FALSE
    )
  }

  if (is.na(file.info(file_path)$size) ||
      file.info(file_path)$size <= 0) {
    stop(
      object_name, " is empty: ", file_path,
      call. = FALSE
    )
  }

  tryCatch(
    readRDS(file_path),
    error = function(e) {
      stop(
        "Failed to read ", object_name,
        ". Reason: ", conditionMessage(e),
        call. = FALSE
      )
    }
  )
}


# ==================================================
# LOAD MODULE 06 OUTPUTS
# ==================================================

module_06_input_files <- c(
  traffic_recipe_train = file.path(rds_dir, "traffic_recipe_train.rds"),
  traffic_recipe_valid = file.path(rds_dir, "traffic_recipe_valid.rds"),
  traffic_recipe_prep = file.path(rds_dir, "traffic_recipe_prep.rds"),
  traffic_valid = file.path(rds_dir, "traffic_valid.rds")
)

missing_files <- module_06_input_files[
  !file.exists(module_06_input_files)
]

if (length(missing_files) > 0L) {
  stop(
    "Required Module 06 files are missing:\n",
    paste(missing_files, collapse = "\n"),
    call. = FALSE
  )
}

traffic_recipe_train <- read_required_rds(
  module_06_input_files[["traffic_recipe_train"]],
  "Baked training data"
)

traffic_recipe_valid <- read_required_rds(
  module_06_input_files[["traffic_recipe_valid"]],
  "Baked validation data"
)

traffic_recipe_prep <- read_required_rds(
  module_06_input_files[["traffic_recipe_prep"]],
  "Prepared training recipe"
)

traffic_valid <- read_required_rds(
  module_06_input_files[["traffic_valid"]],
  "Raw validation data"
)


# ==================================================
# VALIDATE MODULE 06 OBJECTS
# ==================================================

if (!is.data.frame(traffic_recipe_train) ||
    nrow(traffic_recipe_train) == 0L) {
  stop("Training dataset is empty or invalid.", call. = FALSE)
}

if (!is.data.frame(traffic_recipe_valid) ||
    nrow(traffic_recipe_valid) == 0L) {
  stop("Validation dataset is empty or invalid.", call. = FALSE)
}

if (!is.data.frame(traffic_valid) ||
    nrow(traffic_valid) == 0L) {
  stop("Raw validation dataset is empty or invalid.", call. = FALSE)
}

if (!inherits(traffic_recipe_prep, "recipe")) {
  stop("Prepared recipe is not a recipes object.", call. = FALSE)
}

if (!"traffic_out" %in% names(traffic_recipe_train) ||
    !"traffic_out" %in% names(traffic_recipe_valid)) {
  stop("traffic_out is missing from the baked datasets.", call. = FALSE)
}

if (!identical(
  names(traffic_recipe_train),
  names(traffic_recipe_valid)
)) {
  stop(
    "Training and validation feature schemas do not match.",
    call. = FALSE
  )
}

message(
  "Training rows: ", format(nrow(traffic_recipe_train), big.mark = ","),
  "\nValidation rows: ", format(nrow(traffic_recipe_valid), big.mark = ","),
  "\nRaw validation rows: ", format(nrow(traffic_valid), big.mark = ",")
)


# ==================================================
# FUNCTIONALLY VALIDATE MODULE 06 RECIPE
# ==================================================

initial_recipe_test_rows <- min(100L, nrow(traffic_valid))

initial_recipe_test_raw <- traffic_valid[
  seq_len(initial_recipe_test_rows),
  ,
  drop = FALSE
]

initial_recipe_test_baked <- tryCatch(
  recipes::bake(
    traffic_recipe_prep,
    new_data = initial_recipe_test_raw
  ),
  error = function(e) {
    stop(
      "Module 06 recipe could not bake raw validation data: ",
      conditionMessage(e),
      call. = FALSE
    )
  }
)

if (!identical(
  names(initial_recipe_test_baked),
  names(traffic_recipe_valid)
)) {
  stop(
    "Module 06 recipe does not reproduce the expected validation schema.",
    call. = FALSE
  )
}

if (nrow(initial_recipe_test_baked) != initial_recipe_test_rows) {
  stop("Recipe changed the validation row count.", call. = FALSE)
}

message("Module 06 prepared recipe functional test passed.")


# ==================================================
# RESTORE MODULE 06 RANDOM STATE
# ==================================================

random_seed_file <- file.path(
  rds_dir,
  "module_06_random_seed.rds"
)

if (file.exists(random_seed_file)) {

  restored_random_seed <- read_required_rds(
    random_seed_file,
    "Module 06 random state"
  )

  if (!is.integer(restored_random_seed) ||
      length(restored_random_seed) == 0L) {
    stop("Module 06 random state is invalid.", call. = FALSE)
  }

  .Random.seed <- restored_random_seed

  message("Module 06 random state restored.")

} else {

  set.seed(123)

  warning(
    "Module 06 random state not found. Using set.seed(123).",
    call. = FALSE
  )
}


# ==================================================
# PARALLEL BACKEND
# ==================================================

doFuture::registerDoFuture()

future::plan(
  future::multisession,
  workers = parallelly::availableCores()
)


# ==================================================
# XGBOOST MODEL SPECIFICATION
# ==================================================

xgboost_model <- parsnip::boost_tree(
  mode = "regression",
  trees = 500,
  min_n = tune::tune(),
  tree_depth = tune::tune(),
  learn_rate = tune::tune(),
  loss_reduction = tune::tune()
) %>%
  parsnip::set_engine(
    "xgboost",
    objective = "reg:squarederror"
  )


# ==================================================
# CROSS-VALIDATION FOLDS
# ==================================================

folds <- rsample::vfold_cv(
  traffic_recipe_train,
  v = 5
)


# ==================================================
# XGBOOST WORKFLOW
# ==================================================

xgboost_wf <- workflows::workflow() %>%
  workflows::add_model(xgboost_model) %>%
  workflows::add_formula(traffic_out ~ .)


# ==================================================
# HYPERPARAMETER GRID
# ==================================================

xgboost_params <- dials::parameters(
  dials::min_n(),
  dials::tree_depth(),
  dials::learn_rate(),
  dials::loss_reduction()
)

xgboost_grid <- dials::grid_max_entropy(
  xgboost_params,
  size = 50
)


# ==================================================
# TUNE XGBOOST
# ==================================================

xgboost_tuned <- tryCatch(
  {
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
    )
  },
  error = function(e) {
    stop(
      "XGBoost tuning failed: ",
      conditionMessage(e),
      call. = FALSE
    )
  },
  finally = {
    future::plan(future::sequential)
  }
)


# ==================================================
# REVIEW TUNING RESULTS
# ==================================================

print(
  tune::show_best(
    xgboost_tuned,
    metric = "rmse"
  )
)

print(
  tune::show_best(
    xgboost_tuned,
    metric = "mae"
  )
)

print(
  tune::show_best(
    xgboost_tuned,
    metric = "rsq"
  )
)


# ==================================================
# SELECT BEST PARAMETERS
# ==================================================

xgboost_best_params <- xgboost_tuned %>%
  tune::select_best(metric = "rmse")

if (nrow(xgboost_best_params) != 1L) {
  stop(
    "Tuning did not return exactly one best parameter set.",
    call. = FALSE
  )
}

print(xgboost_best_params)


# ==================================================
# FINALIZE MODEL
# ==================================================

xgboost_model_final <- xgboost_model %>%
  tune::finalize_model(xgboost_best_params)


# ==================================================
# TRAIN FINAL MODEL
# ==================================================

missing_day_model_final <- tryCatch(
  {
    parsnip::fit(
      xgboost_model_final,
      formula = traffic_out ~ .,
      data = traffic_recipe_train
    )
  },
  error = function(e) {
    stop(
      "Final XGBoost training failed: ",
      conditionMessage(e),
      call. = FALSE
    )
  }
)

if (!inherits(missing_day_model_final, "model_fit")) {
  stop("Final model is not a parsnip model_fit object.", call. = FALSE)
}

if (!inherits(missing_day_model_final$fit, "xgb.Booster")) {
  stop(
    "The fitted model does not contain an XGBoost booster. Internal class: ",
    paste(class(missing_day_model_final$fit), collapse = ", "),
    call. = FALSE
  )
}


# ==================================================
# TRAINING METRICS
# ==================================================

train_prediction <- predict(
  missing_day_model_final,
  new_data = traffic_recipe_train
) %>%
  dplyr::bind_cols(traffic_recipe_train)

xgboost_score_train <- train_prediction %>%
  yardstick::metrics(
    truth = traffic_out,
    estimate = .pred
  )

print(xgboost_score_train)


# ==================================================
# VALIDATION METRICS
# ==================================================

train_prediction_valid <- predict(
  missing_day_model_final,
  new_data = traffic_recipe_valid
) %>%
  dplyr::bind_cols(traffic_recipe_valid)

xgboost_score_valid <- train_prediction_valid %>%
  yardstick::metrics(
    truth = traffic_out,
    estimate = .pred
  )

print(xgboost_score_valid)


# ==================================================
# SAVE VALIDATION WORKBOOK
# ==================================================

dir.create(
  validation_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

validation_workbook_file <- file.path(
  validation_dir,
  "Traffic_MISSING_q4fy26.xlsx"
)

writexl::write_xlsx(
  train_prediction_valid,
  validation_workbook_file
)


# ==================================================
# MODEL ARTIFACT PATHS
# ==================================================

dir.create(
  model_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

missing_days_model_rds <- file.path(
  model_dir,
  "official_missing_days_model_merch_Q4_2026.rds"
)

missing_days_recipe_rds <- file.path(
  model_dir,
  "missing_days_recipe_prep.rds"
)

missing_days_model_json <- file.path(
  model_dir,
  "official_missing_days_model_merch_Q4_2026.json"
)


# ==================================================
# SAVE COMPLETE MODEL AND PREPARED RECIPE
# ==================================================

# RDS contains the complete parsnip model object.
saveRDS(
  missing_day_model_final,
  missing_days_model_rds,
  compress = TRUE
)

# Recipe is saved separately for raw-data preprocessing.
saveRDS(
  traffic_recipe_prep,
  missing_days_recipe_rds,
  compress = TRUE
)

# Native XGBoost JSON is extracted from the SAME fitted model.
xgboost::xgb.save(
  missing_day_model_final$fit,
  missing_days_model_json
)


# ==================================================
# VERIFY SAVED ARTIFACT FILES
# ==================================================

required_model_artifacts <- c(
  model_rds = missing_days_model_rds,
  prepared_recipe = missing_days_recipe_rds,
  model_json = missing_days_model_json,
  validation_workbook = validation_workbook_file
)

missing_artifacts <- required_model_artifacts[
  !file.exists(required_model_artifacts)
]

if (length(missing_artifacts) > 0L) {
  stop(
    "Failed to save artifact(s):\n",
    paste(missing_artifacts, collapse = "\n"),
    call. = FALSE
  )
}

artifact_information <- file.info(required_model_artifacts)

empty_artifacts <- required_model_artifacts[
  is.na(artifact_information$size) |
    artifact_information$size <= 0
]

if (length(empty_artifacts) > 0L) {
  stop(
    "Empty artifact(s) detected:\n",
    paste(empty_artifacts, collapse = "\n"),
    call. = FALSE
  )
}


# ==================================================
# VERIFY SAVED RDS MODEL
# ==================================================

restored_model <- read_required_rds(
  missing_days_model_rds,
  "Saved Missing Days model RDS"
)

if (!inherits(restored_model, "model_fit") ||
    !inherits(restored_model$fit, "xgb.Booster")) {
  stop(
    "Saved RDS does not contain a valid parsnip XGBoost model.",
    call. = FALSE
  )
}

model_verification_row_count <- min(
  100L,
  nrow(traffic_recipe_valid)
)

model_verification_data <- traffic_recipe_valid[
  seq_len(model_verification_row_count),
  ,
  drop = FALSE
]

original_rds_prediction <- predict(
  missing_day_model_final,
  new_data = model_verification_data
)$.pred

restored_rds_prediction <- predict(
  restored_model,
  new_data = model_verification_data
)$.pred

if (any(!is.finite(original_rds_prediction)) ||
    any(!is.finite(restored_rds_prediction))) {
  stop("RDS verification returned invalid predictions.", call. = FALSE)
}

maximum_rds_difference <- max(
  abs(original_rds_prediction - restored_rds_prediction)
)

if (!is.finite(maximum_rds_difference) ||
    maximum_rds_difference > 1e-10) {
  stop(
    "Saved RDS predictions differ from the original model. Difference: ",
    maximum_rds_difference,
    call. = FALSE
  )
}

message("Direct RDS restoration test passed.")


# ==================================================
# VERIFY SAVED JSON BOOSTER
# ==================================================

# Load the native JSON model using XGBoost.
restored_json_booster <- tryCatch(
  {
    xgboost::xgb.load(missing_days_model_json)
  },
  error = function(e) {
    stop(
      "Saved JSON booster could not be loaded: ",
      conditionMessage(e),
      call. = FALSE
    )
  }
)

if (!inherits(restored_json_booster, "xgb.Booster")) {
  stop("Loaded JSON file is not a valid XGBoost booster.", call. = FALSE)
}


# Prepare predictor matrix using the exact baked feature order.
json_verification_predictors <- model_verification_data %>%
  dplyr::select(-traffic_out) %>%
  as.matrix()

storage.mode(json_verification_predictors) <- "double"

json_verification_matrix <- xgboost::xgb.DMatrix(
  data = json_verification_predictors
)

json_predictions <- predict(
  restored_json_booster,
  newdata = json_verification_matrix
)

if (length(json_predictions) != model_verification_row_count ||
    any(!is.finite(json_predictions))) {
  stop(
    "JSON booster returned invalid predictions.",
    call. = FALSE
  )
}


# Compare native JSON predictions against the original RDS model.
maximum_json_difference <- max(
  abs(original_rds_prediction - json_predictions)
)

if (!is.finite(maximum_json_difference) ||
    maximum_json_difference > 1e-5) {
  stop(
    paste0(
      "JSON and RDS predictions do not match.",
      "\nMaximum prediction difference: ",
      maximum_json_difference
    ),
    call. = FALSE
  )
}

message(
  "JSON booster verification passed.",
  "\nRows tested: ", model_verification_row_count,
  "\nMaximum JSON prediction difference: ",
  maximum_json_difference
)


# ==================================================
# VERIFY SAVED PREPARED RECIPE
# ==================================================

restored_recipe <- read_required_rds(
  missing_days_recipe_rds,
  "Saved prepared Missing Days recipe"
)

if (!inherits(restored_recipe, "recipe")) {
  stop("Saved prepared recipe is not a recipe object.", call. = FALSE)
}

recipe_verification_row_count <- min(
  100L,
  nrow(traffic_valid)
)

raw_recipe_verification_data <- traffic_valid[
  seq_len(recipe_verification_row_count),
  ,
  drop = FALSE
]

restored_recipe_validation <- recipes::bake(
  restored_recipe,
  new_data = raw_recipe_verification_data
)

if (!identical(
  names(restored_recipe_validation),
  names(traffic_recipe_valid)
)) {
  stop(
    "Restored recipe schema does not match Module 06.",
    call. = FALSE
  )
}

if (nrow(restored_recipe_validation) != recipe_verification_row_count) {
  stop("Restored recipe changed the validation row count.", call. = FALSE)
}


# ==================================================
# VERIFY RDS + PREPARED RECIPE TOGETHER
# ==================================================

restored_recipe_predictions <- predict(
  restored_model,
  new_data = restored_recipe_validation
)

if (!".pred" %in% names(restored_recipe_predictions) ||
    nrow(restored_recipe_predictions) != recipe_verification_row_count ||
    any(!is.finite(restored_recipe_predictions$.pred))) {
  stop(
    "Saved RDS model failed the prepared-recipe prediction test.",
    call. = FALSE
  )
}

message("Prepared recipe + RDS model verification passed.")


# ==================================================
# SAVE TRAINING AND TUNING OUTPUTS
# ==================================================

module_07_outputs <- list(
  xgboost_grid = xgboost_grid,
  xgboost_folds = folds,
  xgboost_tuned = xgboost_tuned,
  xgboost_best_params = xgboost_best_params,
  xgboost_train_metrics = xgboost_score_train,
  xgboost_valid_metrics = xgboost_score_valid,
  rds_restoration_difference = maximum_rds_difference,
  json_restoration_difference = maximum_json_difference
)

for (output_name in names(module_07_outputs)) {

  output_file <- file.path(
    rds_dir,
    paste0(output_name, ".rds")
  )

  saveRDS(
    module_07_outputs[[output_name]],
    output_file,
    compress = TRUE
  )

  if (!file.exists(output_file) ||
      is.na(file.info(output_file)$size) ||
      file.info(output_file)$size <= 0) {
    stop(
      "Failed to save Module 07 output: ",
      output_file,
      call. = FALSE
    )
  }
}


# ==================================================
# FINAL MODULE 07 SUMMARY
# ==================================================

message("")
message("========================================")
message("MODULE 07 COMPLETE")
message("========================================")

message("Model RDS: ", missing_days_model_rds)
message("Prepared recipe: ", missing_days_recipe_rds)
message("Native XGBoost JSON: ", missing_days_model_json)

message(
  "Model wrapper class: ",
  paste(class(restored_model), collapse = ", ")
)

message(
  "Internal booster class: ",
  paste(class(restored_model$fit), collapse = ", ")
)

message("Direct RDS prediction test: PASSED")
message("Native JSON loading test: PASSED")
message("RDS and JSON prediction comparison: PASSED")
message("Prepared recipe functional test: PASSED")
message("RDS + prepared recipe prediction test: PASSED")

message(
  "Maximum RDS prediction difference: ",
  maximum_rds_difference
)

message(
  "Maximum JSON prediction difference: ",
  maximum_json_difference
)

message("Stage 3 can load the RDS model directly.")
message("Native JSON booster is available for direct XGBoost inference.")
message("Module 07 completed successfully.")
