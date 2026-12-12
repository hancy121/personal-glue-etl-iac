message("========================================")
message("STAGE 3 MODULE 08 STARTED")
message("========================================")

# ============================================================
# LOAD MODULE 00 CONFIGURATION
# ============================================================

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


# ============================================================
# INPUT AND OUTPUT DIRECTORIES
# ============================================================

module_06_dir <- file.path(rds_output_dir, "module06")
module_07_dir <- file.path(rds_output_dir, "module07")
module_08_dir <- file.path(rds_output_dir, "module08")

dir.create(
  module_08_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  data_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

for (path in c(
  module_06_dir,
  module_07_dir,
  module_08_dir,
  data_output_dir
)) {
  validate_directory(
    path,
    "Module 08 directory"
  )
}


# ============================================================
# INPUT FILES
# EXISTING AWS PATHS UNCHANGED
# ============================================================

input_files <- c(
  missing = file.path(
    module_06_dir,
    "traff_tbl_missing.rds"
  ),

  complete = file.path(
    module_06_dir,
    "traff_tbl_complete.rds"
  ),

  zero = file.path(
    module_06_dir,
    "traff_tbl_zero_trans.rds"
  ),

  model = file.path(
    module_07_dir,
    "model_fit_xgboost.rds"
  ),

  recipe = file.path(
    module_07_dir,
    "traffic_recipe_prep_missing.rds"
  )
)

for (input_name in names(input_files)) {
  validate_file(
    input_files[[input_name]],
    paste0("Module 08 input ", input_name)
  )
}


# ============================================================
# LOAD INPUT OBJECTS
# ============================================================

traff_tbl_missing <- readRDS(
  input_files[["missing"]]
)

traff_tbl_complete <- readRDS(
  input_files[["complete"]]
)

traff_tbl_zero_trans <- readRDS(
  input_files[["zero"]]
)

model_fit_xgboost <- readRDS(
  input_files[["model"]]
)

traffic_recipe_prep_missing <- readRDS(
  input_files[["recipe"]]
)


# ============================================================
# VALIDATE INPUT DATA
# ============================================================

for (object_name in c(
  "traff_tbl_missing",
  "traff_tbl_complete",
  "traff_tbl_zero_trans"
)) {

  object <- get(object_name)

  if (!is.data.frame(object)) {
    stop(
      paste0(object_name, " is not a data frame."),
      call. = FALSE
    )
  }

  validate_required_columns(
    object,
    c(
      "record",
      "traffic_out",
      "transactions_cnt"
    ),
    object_name
  )

  if (
    anyNA(object$record) ||
    anyDuplicated(object$record) > 0L
  ) {
    stop(
      paste0(
        object_name,
        " has invalid record identifiers."
      ),
      call. = FALSE
    )
  }
}


# ============================================================
# VALIDATE APPROVED PRODUCTION MODEL
# ============================================================

if (
  !inherits(model_fit_xgboost, "model_fit") ||
  !inherits(model_fit_xgboost$fit, "xgb.Booster")
) {
  stop(
    "Module 07 model is not a valid parsnip XGBoost model_fit.",
    call. = FALSE
  )
}

if (!inherits(
  traffic_recipe_prep_missing,
  "recipe"
)) {
  stop(
    "Module 07 prepared recipe is invalid.",
    call. = FALSE
  )
}


# ============================================================
# PREPARE MISSING-DAY SCORING DATA
# ORIGINAL PRODUCTION LOGIC
# ============================================================

message("Preparing missing-day scoring data")

if (nrow(traff_tbl_missing) > 0L) {

  traffic_recipe_train_missing <-
    recipes::bake(
      traffic_recipe_prep_missing,
      new_data = traff_tbl_missing
    )

  if (
    nrow(traffic_recipe_train_missing) !=
    nrow(traff_tbl_missing)
  ) {
    stop(
      "Recipe bake changed the missing-day row count.",
      call. = FALSE
    )
  }


  # ========================================================
  # PREDICT MISSING TRAFFIC
  # ORIGINAL PRODUCTION LOGIC
  # ========================================================

  message("Predicting missing-day traffic")

  # --------------------------------------------------------
  # VALIDATE THE BAKED PREDICTION MATRIX
  # --------------------------------------------------------

  if (!is.data.frame(traffic_recipe_train_missing)) {
    stop(
      "Recipe bake did not return a data frame.",
      call. = FALSE
    )
  }

  if (ncol(traffic_recipe_train_missing) == 0L) {
    stop(
      "Recipe bake returned zero prediction features.",
      call. = FALSE
    )
  }

  if (anyDuplicated(names(traffic_recipe_train_missing))) {
    stop(
      "Baked prediction data contains duplicated feature names.",
      call. = FALSE
    )
  }

  non_numeric_features <- names(
    traffic_recipe_train_missing
  )[
    !vapply(
      traffic_recipe_train_missing,
      is.numeric,
      logical(1)
    )
  ]

  if (length(non_numeric_features) > 0L) {
    stop(
      paste0(
        "Baked prediction data contains non-numeric features: ",
        paste(non_numeric_features, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  prediction_matrix <- as.matrix(
    traffic_recipe_train_missing
  )

  storage.mode(prediction_matrix) <- "double"

  if (any(!is.finite(prediction_matrix))) {
    stop(
      "Baked prediction matrix contains NA, NaN, or infinite values.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # VALIDATE BOOSTER FEATURE COUNT
  # --------------------------------------------------------

  expected_feature_count <- model_fit_xgboost$fit$nfeatures

  if (
    !is.null(expected_feature_count) &&
    length(expected_feature_count) == 1L &&
    !is.na(expected_feature_count) &&
    as.integer(expected_feature_count) != ncol(prediction_matrix)
  ) {
    stop(
      paste0(
        "XGBoost feature-count mismatch. Model expects ",
        as.integer(expected_feature_count),
        " features, but recipe bake produced ",
        ncol(prediction_matrix),
        "."
      ),
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # PREDICT DIRECTLY WITH THE APPROVED XGBOOST BOOSTER
  #
  # The recipe has already baked the data. Calling the
  # parsnip predict() method here can invoke formula/model-frame
  # processing again and fail on variables such as
  # channel_UNKNOWN.
  # --------------------------------------------------------

  message(
    "Running direct XGBoost Booster prediction with ",
    ncol(prediction_matrix),
    " features."
  )

  missing_predictions <- xgboost::predict(
    model_fit_xgboost$fit,
    newdata = prediction_matrix
  )

  if (
    length(missing_predictions) != nrow(traff_tbl_missing)
  ) {
    stop(
      paste0(
        "Prediction count mismatch. Expected ",
        nrow(traff_tbl_missing),
        " predictions but received ",
        length(missing_predictions),
        "."
      ),
      call. = FALSE
    )
  }

  if (any(!is.finite(missing_predictions))) {
    stop(
      "XGBoost returned NA, NaN, or infinite predictions.",
      call. = FALSE
    )
  }

  # --------------------------------------------------------
  # REBUILD PREDICTION OUTPUT
  # Preserve the original log1p inverse transformation.
  # --------------------------------------------------------

  train_prediction_xg_missing <-
    dplyr::bind_cols(
      traff_tbl_missing,
      tibble::tibble(
        .pred = as.numeric(missing_predictions)
      )
    ) %>%
    dplyr::mutate(
      traffic_out = exp(.pred) - 1
    ) %>%
    dplyr::select(
      -.pred
    ) %>%
    dplyr::mutate(
      complete_day_status = "missing"
    )

} else {

  message("No missing-day rows require prediction.")

  train_prediction_xg_missing <- traff_tbl_missing

  train_prediction_xg_missing$complete_day_status <-
    character(0)
}


# ============================================================
# REJOIN MISSING DAYS TO COMPLETE DATASET
# ORIGINAL PRODUCTION LOGIC
# ============================================================

message("Combining complete and predicted traffic")

traff_tbl_all_w_missing <-
  traff_tbl_complete %>%

  dplyr::mutate(
    complete_day_status = "complete"
  ) %>%

  rbind(
    traff_tbl_zero_trans %>%
      dplyr::mutate(
        complete_day_status = "complete_zero"
      )
  ) %>%

  rbind(
    train_prediction_xg_missing
  )


# ============================================================
# VALIDATE FINAL POPULATION
# ============================================================

expected_rows <-
  nrow(traff_tbl_complete) +
  nrow(traff_tbl_zero_trans) +
  nrow(traff_tbl_missing)

if (
  nrow(traff_tbl_all_w_missing) != expected_rows
) {
  stop(
    "Final Stage 3 row count does not match input populations.",
    call. = FALSE
  )
}

if (
  anyNA(traff_tbl_all_w_missing$record) ||
  anyDuplicated(traff_tbl_all_w_missing$record) > 0L
) {
  stop(
    "Final Stage 3 output contains invalid record identifiers.",
    call. = FALSE
  )
}


# ============================================================
# OUTPUT FILE PATHS
# EXISTING AWS PATHS UNCHANGED
# ============================================================

final_csv <- stage3_output_file

final_rds <- file.path(
  module_08_dir,
  "traff_tbl_all_w_missing.rds"
)

predictions_rds <- file.path(
  module_08_dir,
  "missing_day_predictions.rds"
)


# ============================================================
# SAVE FINAL CSV
# ORIGINAL PRODUCTION WRITE.CSV LOGIC
# ============================================================

message("Saving final Stage 3 CSV")

utils::write.csv(
  traff_tbl_all_w_missing,
  file = final_csv
)


# ============================================================
# SAVE EXISTING AWS RDS OUTPUTS
# ============================================================

write_rds_safely(
  traff_tbl_all_w_missing,
  final_rds
)

write_rds_safely(
  train_prediction_xg_missing,
  predictions_rds
)


# ============================================================
# VALIDATE SAVED OUTPUT FILES
# ============================================================

for (path in c(
  final_csv,
  final_rds,
  predictions_rds
)) {
  validate_file(
    path,
    "Module 08 output"
  )
}


# ============================================================
# FINAL SUMMARY
# ============================================================

message("")
message("========================================")
message("STAGE 3 MODULE 08 COMPLETE")
message("========================================")

message(
  "Complete rows: ",
  format(
    nrow(traff_tbl_complete),
    big.mark = ","
  )
)

message(
  "Complete-zero rows: ",
  format(
    nrow(traff_tbl_zero_trans),
    big.mark = ","
  )
)

message(
  "Missing rows scored: ",
  format(
    nrow(train_prediction_xg_missing),
    big.mark = ","
  )
)

message(
  "Final rows: ",
  format(
    nrow(traff_tbl_all_w_missing),
    big.mark = ","
  )
)

message(
  "Final columns: ",
  ncol(traff_tbl_all_w_missing)
)

message(
  "CSV output: ",
  final_csv
)

message(
  "RDS output: ",
  final_rds
)

message("STAGE 3 MODULE 08 FINISHED")