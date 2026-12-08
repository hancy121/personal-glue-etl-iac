# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 08: MODEL PREDICTION AND FINAL OUTPUT
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = FALSE
)

message("")
message("============================================================")
message("MODULE 08 STARTED")
message("============================================================")

# -----------------------------------------------------------------------------
# LOAD MODULE 06 POPULATIONS
# -----------------------------------------------------------------------------

module_06_dir <- file.path(
  rds_output_dir,
  "module06"
)

population_files <- c(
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
  )
)

for (population_name in names(population_files)) {
  validate_file(
    population_files[[population_name]],
    paste0(
      "Module 06 ",
      population_name,
      " population"
    )
  )
}

traff_tbl_missing <- readRDS(
  population_files[["missing"]]
)

traff_tbl_complete <- readRDS(
  population_files[["complete"]]
)

traff_tbl_zero_trans <- readRDS(
  population_files[["zero"]]
)

# -----------------------------------------------------------------------------
# LOAD MODULE 07 MODEL AND RECIPE
# -----------------------------------------------------------------------------

# Module 08 receives Module 07's ProcessingOutput at this location.
# Module 07 writes its model and prepared recipe under model/rds/.
UPSTREAM_ARTIFACTS_DIR <- Sys.getenv(
  "UPSTREAM_ARTIFACTS_DIR",
  "/opt/ml/processing/input/upstream"
)

module_07_rds_dir <- file.path(
  UPSTREAM_ARTIFACTS_DIR,
  "model",
  "rds"
)

# Preserve the production model filename defined by the shared
# configuration; only change the directory from local output to
# Module 07's upstream artifact directory.
module_07_model_rds_file <- file.path(
  module_07_rds_dir,
  basename(model_rds_file)
)

missing_days_recipe_rds <- file.path(
  module_07_rds_dir,
  paste0(
    "missing_days_recipe_prep_",
    model_version,
    ".rds"
  )
)

validate_file(
  module_07_model_rds_file,
  "Missing Days model"
)

validate_file(
  missing_days_recipe_rds,
  "Missing Days prepared recipe"
)

missing_day_model_final <- readRDS(
  module_07_model_rds_file
)

missing_days_recipe_prep <- readRDS(
  missing_days_recipe_rds
)

if (
  !inherits(missing_day_model_final, "model_fit") ||
  !inherits(missing_day_model_final$fit, "xgb.Booster")
) {
  stop(
    "Loaded model is not a parsnip XGBoost model.",
    call. = FALSE
  )
}

if (!inherits(
  missing_days_recipe_prep,
  "recipe"
)) {
  stop(
    "Loaded prepared recipe is invalid.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------------
# VALIDATE POPULATIONS
# -----------------------------------------------------------------------------

for (dataset_name in c(
  "traff_tbl_missing",
  "traff_tbl_complete",
  "traff_tbl_zero_trans"
)) {
  dataset <- get(dataset_name)

  validate_required_columns(
    dataset,
    c(
      "record",
      "traffic_out",
      "transactions_cnt"
    ),
    dataset_name
  )

  if (
    anyNA(dataset$record) ||
    anyDuplicated(dataset$record) > 0L
  ) {
    stop(
      paste0(
        dataset_name,
        " contains missing or duplicate record IDs."
      ),
      call. = FALSE
    )
  }
}

# -----------------------------------------------------------------------------
# BAKE AND SCORE MISSING DAYS
# -----------------------------------------------------------------------------

if (nrow(traff_tbl_missing) > 0L) {
  traffic_recipe_train_missing <- recipes::bake(
    missing_days_recipe_prep,
    new_data = traff_tbl_missing
  )

  if (
    nrow(traffic_recipe_train_missing) !=
      nrow(traff_tbl_missing)
  ) {
    stop(
      "Recipe changed the missing-day row count.",
      call. = FALSE
    )
  }

  missing_predictions <- predict(
    missing_day_model_final,
    new_data = traffic_recipe_train_missing
  )

  if (
    nrow(missing_predictions) !=
      nrow(traff_tbl_missing)
  ) {
    stop(
      "Prediction row count does not match the missing population.",
      call. = FALSE
    )
  }

  train_prediction_xg_missing <-
    missing_predictions %>%
    dplyr::bind_cols(
      traff_tbl_missing
    ) %>%
    dplyr::mutate(
      traffic_out = exp(.pred) - 1,
      complete_day_status = "missing"
    ) %>%
    dplyr::select(
      -.pred
    )
} else {
  train_prediction_xg_missing <-
    traff_tbl_missing %>%
    dplyr::mutate(
      complete_day_status = "missing"
    )
}

if (
  nrow(train_prediction_xg_missing) > 0L &&
  any(
    !is.finite(
      train_prediction_xg_missing$traffic_out
    )
  )
) {
  stop(
    "Predicted traffic contains non-finite values.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------------
# REJOIN PRODUCTION POPULATIONS
# -----------------------------------------------------------------------------

traff_tbl_all_w_missing <- dplyr::bind_rows(
  traff_tbl_complete %>%
    dplyr::mutate(
      complete_day_status = "complete"
    ),
  traff_tbl_zero_trans %>%
    dplyr::mutate(
      complete_day_status = "complete_zero"
    ),
  train_prediction_xg_missing
)

expected_total_rows <-
  nrow(traff_tbl_complete) +
  nrow(traff_tbl_zero_trans) +
  nrow(traff_tbl_missing)

if (
  nrow(traff_tbl_all_w_missing) !=
    expected_total_rows
) {
  stop(
    paste0(
      "Final row count does not reconcile. Expected ",
      expected_total_rows,
      "; received ",
      nrow(traff_tbl_all_w_missing),
      "."
    ),
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_all_w_missing$record
  ) > 0L
) {
  stop(
    "Final output contains duplicate record identifiers.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_all_w_missing$traffic_out
  ) ||
  any(
    !is.finite(
      traff_tbl_all_w_missing$traffic_out
    )
  )
) {
  stop(
    "Final output contains an invalid traffic value.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------------
# SAVE FINAL OUTPUT
# -----------------------------------------------------------------------------

module_08_dir <- file.path(
  rds_output_dir,
  "module08"
)

dir.create(
  module_08_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

traffic_output_rds <- file.path(
  module_08_dir,
  "traff_tbl_all_w_missing.rds"
)

readr::write_csv(
  traff_tbl_all_w_missing,
  final_model1_csv_file
)

saveRDS(
  traff_tbl_all_w_missing,
  traffic_output_rds,
  compress = TRUE
)

validate_file(
  final_model1_csv_file,
  "Final Model 1 CSV"
)

validate_file(
  traffic_output_rds,
  "Final Model 1 RDS"
)

# -----------------------------------------------------------------------------
# STATUS SUMMARY
# -----------------------------------------------------------------------------

status_summary <- traff_tbl_all_w_missing %>%
  dplyr::count(
    complete_day_status,
    name = "rows"
  ) %>%
  dplyr::arrange(
    complete_day_status
  )

message("")
message("============================================================")
message("MODULE 08 COMPLETE")
message("============================================================")
print(status_summary)
message(
  "Final rows: ",
  format(
    nrow(traff_tbl_all_w_missing),
    big.mark = ","
  )
)
message(
  "CSV output: ",
  final_model1_csv_file
)
message(
  "RDS output: ",
  traffic_output_rds
)
message("MODULE 08 FINISHED")
