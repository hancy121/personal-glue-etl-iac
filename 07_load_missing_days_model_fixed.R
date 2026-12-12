# =============================================================================
# STAGE 3 MODULE 07
# LOAD APPROVED MODEL AND PREPARED RECIPE
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("========================================")
message("STAGE 3 MODULE 07 STARTED")
message("========================================")

# =============================================================================
# LOAD MODULE 00
# =============================================================================

module_00_file <- file.path(
  Sys.getenv(
    "CODE_DIR",
    unset = "/opt/ml/processing/code"
  ),
  "00_packages_and_configuration.R"
)

if (!file.exists(module_00_file)) {
  stop(
    paste0("Module 00 not found: ", module_00_file),
    call. = FALSE
  )
}

source(module_00_file, local = FALSE)

# =============================================================================
# DIRECTORIES
# =============================================================================

module_06_dir <- file.path(
  rds_output_dir,
  "module06"
)

module_07_dir <- file.path(
  rds_output_dir,
  "module07"
)

dir.create(
  module_07_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

validate_directory(
  module_06_dir,
  "Module 06 input directory"
)

validate_directory(
  module_07_dir,
  "Module 07 output directory"
)

# =============================================================================
# INPUT FILES
# =============================================================================

input_files <- c(
  model = stage1_model_rds,
  recipe = stage1_recipe_rds,
  missing_data = file.path(
    module_06_dir,
    "traff_tbl_missing.rds"
  )
)

for (input_name in names(input_files)) {
  validate_file(
    input_files[[input_name]],
    paste0("Module 07 input ", input_name)
  )
}

# =============================================================================
# LOAD APPROVED MODEL
# =============================================================================

message("Loading approved Stage 1 model")

model_fit_xgboost <- readRDS(
  input_files[["model"]]
)

if (
  !inherits(model_fit_xgboost, "model_fit") ||
  !inherits(model_fit_xgboost$fit, "xgb.Booster")
) {
  stop(
    "Stage 1 model is not a valid parsnip XGBoost model_fit.",
    call. = FALSE
  )
}

# =============================================================================
# LOAD PREPARED RECIPE
# =============================================================================

message("Loading approved Stage 1 recipe")

traffic_recipe_prep_missing <- readRDS(
  input_files[["recipe"]]
)

if (!inherits(traffic_recipe_prep_missing, "recipe")) {
  stop(
    "Stage 1 recipe is not a valid recipes object.",
    call. = FALSE
  )
}

# Do not check recipe$trained.
# Test the recipe by baking actual scoring rows.

# =============================================================================
# LOAD MISSING-DAY DATA
# =============================================================================

traff_tbl_missing <- readRDS(
  input_files[["missing_data"]]
)

if (
  !is.data.frame(traff_tbl_missing) ||
  nrow(traff_tbl_missing) == 0L
) {
  stop(
    "Missing-day scoring population is invalid or empty.",
    call. = FALSE
  )
}

message(
  "Missing-day rows: ",
  nrow(traff_tbl_missing)
)

# =============================================================================
# VALIDATE REQUIRED INPUT COLUMNS
# =============================================================================

required_recipe_columns <- c(
  "traffic_out",
  "channel",
  "sub_channel",
  "banner",
  "fiscal_season",
  "fiscal_month",
  "fiscal_week",
  "transactions_cnt",
  "day_of_week",
  "lag7_zero_ind",
  "avg_traffic_dow",
  "avg_traffic_date",
  "holiday"
)

validate_required_columns(
  traff_tbl_missing,
  required_recipe_columns,
  "Missing-day scoring data"
)

# =============================================================================
# BAKE USING APPROVED RECIPE
# =============================================================================

message("Baking missing-day data")

traffic_recipe_train_missing <- tryCatch(
  recipes::bake(
    traffic_recipe_prep_missing,
    new_data = traff_tbl_missing
  ),
  error = function(e) {
    stop(
      paste0(
        "Stage 1 recipe could not bake missing-day data: ",
        conditionMessage(e),
        ". Verify that this is the prepared recipe ",
        "associated with the approved model."
      ),
      call. = FALSE
    )
  }
)

if (
  nrow(traffic_recipe_train_missing) !=
  nrow(traff_tbl_missing)
) {
  stop(
    "Recipe baking changed the missing-day row count.",
    call. = FALSE
  )
}

message(
  "Baked rows: ",
  nrow(traffic_recipe_train_missing)
)

message(
  "Baked columns: ",
  ncol(traffic_recipe_train_missing)
)

# =============================================================================
# REMOVE OUTCOME
# =============================================================================

if (
  "traffic_out" %in%
  names(traffic_recipe_train_missing)
) {
  traffic_recipe_train_missing <-
    dplyr::select(
      traffic_recipe_train_missing,
      -traffic_out
    )
}

# =============================================================================
# VALIDATE NUMERIC FEATURES
# =============================================================================

non_numeric_columns <- names(
  traffic_recipe_train_missing
)[
  !vapply(
    traffic_recipe_train_missing,
    is.numeric,
    logical(1)
  )
]

if (length(non_numeric_columns) > 0L) {
  stop(
    paste0(
      "Nonnumeric model features: ",
      paste(non_numeric_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

for (
  predictor_name in names(traffic_recipe_train_missing)
) {
  values <- traffic_recipe_train_missing[[predictor_name]]

  values[!is.finite(values)] <- NA_real_

  traffic_recipe_train_missing[[predictor_name]] <- values
}

# =============================================================================
# ALIGN FEATURES WITH FITTED MODEL
# =============================================================================

# Some R/parsnip XGBoost workflows serialize the Booster without retaining
# feature_names. If names exist, validate and follow the model's names.
# If they do not, use the baked column order from the exact Stage 1 recipe
# paired with this approved model.
model_feature_names <- model_fit_xgboost$fit$feature_names

if (
  is.null(model_feature_names) ||
  length(model_feature_names) == 0L
) {
  warning(
    paste0(
      "The approved XGBoost Booster has no stored feature names. ",
      "Using the Stage 1 prepared recipe's baked column order. ",
      "This assumes the model and recipe are the matching approved artifacts."
    ),
    call. = FALSE
  )

  model_feature_names <- names(traffic_recipe_train_missing)
} else {
  if (anyDuplicated(model_feature_names)) {
    stop(
      "Approved XGBoost model contains duplicated feature names.",
      call. = FALSE
    )
  }

  missing_features <- setdiff(
    model_feature_names,
    names(traffic_recipe_train_missing)
  )

  extra_features <- setdiff(
    names(traffic_recipe_train_missing),
    model_feature_names
  )

  if (
    length(missing_features) > 0L ||
    length(extra_features) > 0L
  ) {
    stop(
      paste0(
        "Model/recipe feature mismatch.\\n",
        "Missing: ",
        paste(missing_features, collapse = ", "),
        "\\nExtra: ",
        paste(extra_features, collapse = ", ")
      ),
      call. = FALSE
    )
  }
}

if (
  length(model_feature_names) == 0L ||
  anyDuplicated(model_feature_names)
) {
  stop(
    "Prepared recipe produced an invalid model feature list.",
    call. = FALSE
  )
}

traffic_recipe_train_missing <-
  traffic_recipe_train_missing[
    ,
    model_feature_names,
    drop = FALSE
  ]

# Validate the model's feature count when this metadata is available.
# The prediction smoke test below is the final compatibility check.
model_feature_count <- model_fit_xgboost$fit$nfeatures

if (
  !is.null(model_feature_count) &&
  length(model_feature_count) == 1L &&
  is.finite(as.numeric(model_feature_count)) &&
  as.integer(model_feature_count) != length(model_feature_names)
) {
  stop(
    paste0(
      "Model/recipe feature-count mismatch. Model expects ",
      as.integer(model_feature_count),
      " features, but the prepared recipe produced ",
      length(model_feature_names),
      "."
    ),
    call. = FALSE
  )
}

# =============================================================================
# BUILD PREDICTION MATRIX
# =============================================================================

predictor_matrix <- as.matrix(
  traffic_recipe_train_missing
)

storage.mode(predictor_matrix) <- "double"

prediction_matrix <- xgboost::xgb.DMatrix(
  data = predictor_matrix,
  missing = NA_real_,
  feature_names = colnames(predictor_matrix)
)

# =============================================================================
# TEST MODEL PREDICTION
# =============================================================================

message("Validating production model prediction")

test_row_count <- min(
  5L,
  nrow(traffic_recipe_train_missing)
)

test_matrix <- prediction_matrix[
  seq_len(test_row_count),
]

test_prediction <- tryCatch(
  predict(
    model_fit_xgboost$fit,
    newdata = test_matrix
  ),
  error = function(e) {
    stop(
      paste0(
        "Production model prediction failed: ",
        conditionMessage(e)
      ),
      call. = FALSE
    )
  }
)

if (
  length(test_prediction) != test_row_count ||
  anyNA(test_prediction) ||
  any(!is.finite(test_prediction))
) {
  stop(
    "Production model returned invalid predictions.",
    call. = FALSE
  )
}

message(
  "Model prediction test successful: ",
  test_row_count,
  " rows"
)

# =============================================================================
# SAVE MODULE 07 ARTIFACTS
# =============================================================================

model_output <- file.path(
  module_07_dir,
  "model_fit_xgboost.rds"
)

recipe_output <- file.path(
  module_07_dir,
  "traffic_recipe_prep_missing.rds"
)

write_rds_safely(
  model_fit_xgboost,
  model_output
)

write_rds_safely(
  traffic_recipe_prep_missing,
  recipe_output
)

# =============================================================================
# VERIFY SAVED ARTIFACTS
# =============================================================================

saved_model <- readRDS(model_output)
saved_recipe <- readRDS(recipe_output)

saved_baked <- recipes::bake(
  saved_recipe,
  new_data = traff_tbl_missing[
    seq_len(test_row_count),
    ,
    drop = FALSE
  ]
)

if ("traffic_out" %in% names(saved_baked)) {
  saved_baked <- dplyr::select(
    saved_baked,
    -traffic_out
  )
}

if (
  !setequal(
    names(saved_baked),
    model_feature_names
  ) ||
  anyDuplicated(names(saved_baked))
) {
  stop(
    "Reloaded recipe produced incompatible model features.",
    call. = FALSE
  )
}

saved_baked <- saved_baked[
  ,
  model_feature_names,
  drop = FALSE
]

for (name in names(saved_baked)) {
  values <- saved_baked[[name]]
  values[!is.finite(values)] <- NA_real_
  saved_baked[[name]] <- values
}

saved_matrix <- as.matrix(saved_baked)
storage.mode(saved_matrix) <- "double"

saved_dmatrix <- xgboost::xgb.DMatrix(
  data = saved_matrix,
  missing = NA_real_,
  feature_names = colnames(saved_matrix)
)

saved_prediction <- predict(
  saved_model$fit,
  newdata = saved_dmatrix
)

maximum_reload_difference <- max(
  abs(
    as.numeric(test_prediction) -
    as.numeric(saved_prediction)
  )
)

if (
  !is.finite(maximum_reload_difference) ||
  maximum_reload_difference > 1e-10
) {
  stop(
    "Saved Module 07 artifacts changed predictions.",
    call. = FALSE
  )
}

# =============================================================================
# FINAL SUMMARY
# =============================================================================

message("")
message("========================================")
message("STAGE 3 MODULE 07 COMPLETE")
message("========================================")

message("Missing-day rows: ", nrow(traff_tbl_missing))
message("Model features: ", length(model_feature_names))
message("Rows tested: ", test_row_count)
message("Maximum reload difference: ", maximum_reload_difference)
message("Model input: ", stage1_model_rds)
message("Recipe input: ", stage1_recipe_rds)
message("Model output: ", model_output)
message("Recipe output: ", recipe_output)
message("MODULE 07 FINISHED")