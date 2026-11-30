# =============================================================================
# STAGE 4: MODEL SCORING AND OUTPUT PREPARATION
# MODULE 03
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 03 STARTED")


# =============================================================================
# HELPER FUNCTIONS
# =============================================================================


# -----------------------------------------------------------------------------
# REPLACE MISSING NUMERIC VALUES WITH ZERO
# -----------------------------------------------------------------------------

replace_missing_numeric_with_zero <- function(
  data
) {

  numeric_columns <- vapply(
    data,
    is.numeric,
    logical(1)
  )

  data[numeric_columns] <- lapply(
    data[numeric_columns],
    function(column_values) {

      column_values[
        is.na(column_values)
      ] <- 0

      column_values
    }
  )

  data
}


# -----------------------------------------------------------------------------
# CONVERT EXISTING DATE COLUMN
# -----------------------------------------------------------------------------

convert_existing_date_column <- function(
  values,
  column_name
) {

  if (inherits(values, "Date")) {

    return(
      base::as.Date(values)
    )
  }

  if (
    inherits(
      values,
      c(
        "POSIXct",
        "POSIXlt"
      )
    )
  ) {

    return(
      base::as.Date(values)
    )
  }

  if (is.numeric(values)) {

    return(
      base::as.Date(
        values,
        origin = "1970-01-01"
      )
    )
  }

  character_values <- trimws(
    as.character(values)
  )

  character_values[
    character_values %in% c(
      "",
      "NA",
      "N/A",
      "NULL",
      "null",
      "NaN"
    )
  ] <- NA_character_

  converted_datetime <- suppressWarnings(
    lubridate::ymd_hms(
      character_values,
      quiet = TRUE,
      tz = "UTC"
    )
  )

  converted_values <- base::as.Date(
    converted_datetime
  )

  date_only_values <- suppressWarnings(
    lubridate::ymd(
      character_values,
      quiet = TRUE
    )
  )

  converted_values <- dplyr::coalesce(
    converted_values,
    base::as.Date(date_only_values)
  )

  invalid_rows <- which(
    !is.na(character_values) &
      is.na(converted_values)
  )

  if (length(invalid_rows) > 0L) {

    invalid_examples <- head(
      unique(
        character_values[
          invalid_rows
        ]
      ),
      20L
    )

    stop(
      paste0(
        "Module 03 could not convert ",
        column_name,
        " to Date.\n",
        "Invalid row count: ",
        format(
          length(invalid_rows),
          big.mark = ",",
          scientific = FALSE
        ),
        "\n",
        "Example invalid values:\n",
        paste(
          invalid_examples,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  base::as.Date(
    converted_values
  )
}


# -----------------------------------------------------------------------------
# EXTRACT REQUIRED RECIPE PREDICTORS
# -----------------------------------------------------------------------------

get_required_recipe_predictors <- function(
  prepared_recipe
) {

  recipe_variable_information <-
    prepared_recipe$var_info

  if (
    is.null(recipe_variable_information) ||
      !is.data.frame(recipe_variable_information)
  ) {

    stop(
      paste0(
        "The approved Stage 2 recipe does not contain ",
        "valid var_info metadata."
      ),
      call. = FALSE
    )
  }

  required_predictors <-
    recipe_variable_information %>%
    dplyr::filter(
      role == "predictor"
    ) %>%
    dplyr::pull(
      variable
    ) %>%
    unique()

  required_predictors
}


# =============================================================================
# LOAD REQUIRED FEATURE DATASETS
# =============================================================================

traff_tbl_all <- readRDS(
  file.path(
    rds_dir,
    "traff_tbl_all.rds"
  )
)

traff_tbl_all_w_missing_trans <- readRDS(
  file.path(
    rds_dir,
    "traff_tbl_all_w_missing_trans.rds"
  )
)

traff_tbl_all_w_missing_no_trans <- readRDS(
  file.path(
    rds_dir,
    "traff_tbl_all_w_missing_no_trans.rds"
  )
)

avg_traffic_day <- readRDS(
  file.path(
    rds_dir,
    "avg_traffic_day.rds"
  )
)

transactions_master <- readRDS(
  file.path(
    rds_dir,
    "transactions_master.rds"
  )
)

merch_net_sales <- readRDS(
  file.path(
    rds_dir,
    "merch_net_sales.rds"
  )
)


# =============================================================================
# VALIDATE REQUIRED DATASETS
# =============================================================================

stopifnot(
  is.data.frame(traff_tbl_all),
  is.data.frame(traff_tbl_all_w_missing_trans),
  is.data.frame(traff_tbl_all_w_missing_no_trans),
  is.data.frame(avg_traffic_day),
  is.data.frame(transactions_master),
  is.data.frame(merch_net_sales),
  nrow(traff_tbl_all) > 0,
  nrow(traff_tbl_all_w_missing_trans) > 0,
  nrow(transactions_master) > 0,
  nrow(merch_net_sales) > 0
)

message("---------------------------------------")
message("MODULE 03 INPUT SUMMARY")
message("---------------------------------------")

message(
  "Non-counter feature rows: ",
  format(
    nrow(traff_tbl_all),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Counter rows with transactions: ",
  format(
    nrow(traff_tbl_all_w_missing_trans),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Counter rows with zero transactions: ",
  format(
    nrow(traff_tbl_all_w_missing_no_trans),
    big.mark = ",",
    scientific = FALSE
  )
)


# =============================================================================
# LOAD STAGE 2 MODEL ARTIFACTS
# =============================================================================

# Load the canonical standalone Stage 2 model RDS.
# This object must already contain its fitted XGBoost booster.
# Stage 4 must not replace the fitted booster with a separately loaded UBJ.

model_fit_xgboost <- readRDS(
  imputed_model_rds
)

traffic_recipe_prep <- readRDS(
  imputed_recipe_rds
)


# =============================================================================
# VALIDATE MODEL ARTIFACTS
# =============================================================================

if (!inherits(model_fit_xgboost, "model_fit")) {
  stop(
    paste0(
      "The shared Stage 2 RDS did not deserialize to a parsnip ",
      "model_fit object. Actual classes: ",
      paste(class(model_fit_xgboost), collapse = ", ")
    ),
    call. = FALSE
  )
}

if (
  !any(
    class(model_fit_xgboost$fit) %in%
      c("xgb.Booster", "_xgb.Booster")
  )
) {
  stop(
    paste0(
      "The shared Stage 2 RDS does not contain a fitted XGBoost ",
      "booster. Stage 4 will not load a UBJ fallback."
    ),
    call. = FALSE
  )
}

if (!inherits(traffic_recipe_prep, "recipe")) {
  stop(
    paste0(
      "The Stage 2 prepared recipe RDS did not deserialize to ",
      "a recipes recipe object. Actual classes: ",
      paste(class(traffic_recipe_prep), collapse = ", ")
    ),
    call. = FALSE
  )
}

message("Standalone Stage 2 model RDS loaded successfully.")
message("Fitted XGBoost booster is present inside the RDS.")
message("Stage 2 prepared recipe loaded successfully.")
message("No UBJ artifact is required for Stage 4 inference.")

message(
  "Loaded model classes: ",
  paste(class(model_fit_xgboost), collapse = ", ")
)

message(
  "Loaded booster classes: ",
  paste(class(model_fit_xgboost$fit), collapse = ", ")
)


# =============================================================================
# IDENTIFY REQUIRED RECIPE PREDICTORS
# =============================================================================

recipe_required_predictors <-
  get_required_recipe_predictors(
    traffic_recipe_prep
  )

message(
  "Prepared recipe predictor count: ",
  length(
    recipe_required_predictors
  )
)

message(
  "Prepared recipe requires production helper x: ",
  "x" %in% recipe_required_predictors
)


# =============================================================================
# MAKE IMPUTED TRAFFIC SCORING DATASET
# =============================================================================

traff_tbl_all <- traff_tbl_all %>%
  left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    )
  ) %>%
  left_join(
    transactions_master %>%
      rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )


# =============================================================================
# RESTORE PRODUCTION CARTESIAN-JOIN HELPER
# =============================================================================
#
# The approved Stage 2 recipe requires x because the production data retained
# the constant Cartesian-join helper column during recipe preparation.
# =============================================================================

if (
  "x" %in% recipe_required_predictors &&
    !"x" %in% names(traff_tbl_all)
) {

  traff_tbl_all <- traff_tbl_all %>%
    mutate(
      x = 1
    )

  message(
    paste0(
      "Restored required production recipe predictor ",
      "x with constant value 1."
    )
  )
}

if ("x" %in% names(traff_tbl_all)) {

  traff_tbl_all$x <- as.numeric(
    traff_tbl_all$x
  )

  invalid_x_count <- sum(
    is.na(traff_tbl_all$x) |
      traff_tbl_all$x != 1
  )

  if (invalid_x_count > 0L) {

    stop(
      paste0(
        "Production helper predictor x contains ",
        format(
          invalid_x_count,
          big.mark = ",",
          scientific = FALSE
        ),
        " values that are missing or not equal to 1."
      ),
      call. = FALSE
    )
  }
}


# =============================================================================
# REPLACE MISSING NUMERIC VALUES WITH ZERO
# =============================================================================

traff_tbl_all <-
  replace_missing_numeric_with_zero(
    traff_tbl_all
  )


# =============================================================================
# IDENTIFY ZERO-TRANSACTION ROWS
# =============================================================================

traff_tbl_all_zeros <- traff_tbl_all %>%
  filter(
    transactions_cnt == 0
  )


# =============================================================================
# ROWS TO SCORE
# =============================================================================

traff_tbl_all_to_score <- traff_tbl_all %>%
  anti_join(
    traff_tbl_all_zeros,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )

if (nrow(traff_tbl_all_to_score) == 0L) {

  stop(
    "Module 03 has no nonzero-transaction rows to score.",
    call. = FALSE
  )
}

message(
  "Rows excluded because transactions are zero: ",
  format(
    nrow(traff_tbl_all_zeros),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Rows to score: ",
  format(
    nrow(traff_tbl_all_to_score),
    big.mark = ",",
    scientific = FALSE
  )
)


# =============================================================================
# VALIDATE SCORING SCHEMA AGAINST APPROVED RECIPE
# =============================================================================

missing_recipe_predictors <- setdiff(
  recipe_required_predictors,
  names(traff_tbl_all_to_score)
)

if (length(missing_recipe_predictors) > 0L) {

  stop(
    paste0(
      "Module 03 scoring data is missing predictors required by ",
      "the approved Stage 2 recipe:\n",
      paste(
        missing_recipe_predictors,
        collapse = "\n"
      ),
      "\n\nAvailable scoring columns:\n",
      paste(
        names(traff_tbl_all_to_score),
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

if ("x" %in% recipe_required_predictors) {

  if (!"x" %in% names(traff_tbl_all_to_score)) {

    stop(
      "The approved Stage 2 recipe requires predictor x.",
      call. = FALSE
    )
  }

  if (!is.numeric(traff_tbl_all_to_score$x)) {

    stop(
      "Recipe predictor x is not numeric.",
      call. = FALSE
    )
  }

  if (!all(traff_tbl_all_to_score$x == 1)) {

    stop(
      "Recipe predictor x contains values other than 1.",
      call. = FALSE
    )
  }
}

message(
  paste0(
    "Scoring data contains all predictors required ",
    "by the approved Stage 2 recipe."
  )
)


# =============================================================================
# BAKE FEATURES FOR IMPUTATION
# =============================================================================
#
# Use the exact recipe prepared during Stage 2.
# Do not prepare, train, or alter a recipe during Stage 4 scoring.
# =============================================================================

traffic_recipe_impute <- tryCatch(
  {
    recipes::bake(
      traffic_recipe_prep,
      new_data = traff_tbl_all_to_score
    )
  },
  error = function(error_condition) {

    stop(
      paste0(
        "Module 03 failed while baking the approved Stage 2 recipe.\n",
        "Rows supplied to bake: ",
        format(
          nrow(traff_tbl_all_to_score),
          big.mark = ",",
          scientific = FALSE
        ),
        "\n",
        "Required recipe predictors: ",
        paste(
          recipe_required_predictors,
          collapse = ", "
        ),
        "\n",
        "Original bake error: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

if (!is.data.frame(traffic_recipe_impute)) {

  stop(
    "The baked Stage 2 recipe output is not a data frame.",
    call. = FALSE
  )
}

if (
  nrow(traffic_recipe_impute) !=
    nrow(traff_tbl_all_to_score)
) {

  stop(
    paste0(
      "Baked row count does not match scoring row count.\n",
      "Scoring rows: ",
      format(
        nrow(traff_tbl_all_to_score),
        big.mark = ",",
        scientific = FALSE
      ),
      "\n",
      "Baked rows: ",
      format(
        nrow(traffic_recipe_impute),
        big.mark = ",",
        scientific = FALSE
      )
    ),
    call. = FALSE
  )
}

if (nrow(traffic_recipe_impute) == 0L) {

  stop(
    "The baked recipe output contains zero rows.",
    call. = FALSE
  )
}

if (
  !"traffic_out" %in%
    names(traffic_recipe_impute)
) {

  stop(
    paste0(
      "The baked recipe output does not contain traffic_out. ",
      "The approved recipe or scoring schema is incompatible."
    ),
    call. = FALSE
  )
}

message(
  "Recipe bake completed for ",
  format(
    nrow(traffic_recipe_impute),
    big.mark = ",",
    scientific = FALSE
  ),
  " rows."
)


# =============================================================================
# TEST PORTABLE MODEL
# =============================================================================

test_row_count <- min(
  5L,
  nrow(traffic_recipe_impute)
)

model_test_prediction <- tryCatch(
  {
    model_fit_xgboost %>%
      predict(
        new_data = traffic_recipe_impute[
          seq_len(test_row_count),
          ,
          drop = FALSE
        ]
      )
  },
  error = function(error_condition) {

    stop(
      paste0(
        "Portable Stage 2 model test prediction failed.\n",
        "Original prediction error: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

stopifnot(
  is.data.frame(model_test_prediction),
  ".pred" %in%
    names(model_test_prediction),
  all(
    is.finite(
      model_test_prediction$.pred
    )
  )
)

message(
  "Portable model test passed for ",
  test_row_count,
  " rows."
)


# =============================================================================
# GENERATE IMPUTED TRAFFIC PREDICTIONS
# =============================================================================

prediction_result <- tryCatch(
  {
    model_fit_xgboost %>%
      predict(
        new_data = traffic_recipe_impute
      )
  },
  error = function(error_condition) {

    stop(
      paste0(
        "Stage 2 model scoring failed.\n",
        "Rows supplied to model: ",
        format(
          nrow(traffic_recipe_impute),
          big.mark = ",",
          scientific = FALSE
        ),
        "\n",
        "Original prediction error: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

if (
  !is.data.frame(prediction_result) ||
    !".pred" %in% names(prediction_result)
) {

  stop(
    "Stage 2 model prediction did not return a .pred column.",
    call. = FALSE
  )
}

if (
  nrow(prediction_result) !=
    nrow(traff_tbl_all_to_score)
) {

  stop(
    "Prediction row count does not match the scoring row count.",
    call. = FALSE
  )
}

if (
  any(
    !is.finite(
      prediction_result$.pred
    )
  )
) {

  stop(
    paste0(
      "Stage 2 model returned ",
      sum(
        !is.finite(
          prediction_result$.pred
        )
      ),
      " non-finite predictions."
    ),
    call. = FALSE
  )
}

train_prediction_xg_missing <-
  prediction_result %>%
  bind_cols(
    traff_tbl_all_to_score
  ) %>%
  mutate(
    traffic_out = exp(.pred) - 1
  ) %>%
  select(
    -.pred
  ) %>%
  mutate(
    complete_day_status = "imputed"
  )


# =============================================================================
# VALIDATE PREDICTIONS
# =============================================================================

stopifnot(
  is.data.frame(
    train_prediction_xg_missing
  ),
  nrow(
    train_prediction_xg_missing
  ) ==
    nrow(
      traff_tbl_all_to_score
    ),
  all(
    is.finite(
      train_prediction_xg_missing$traffic_out
    )
  ),
  all(
    train_prediction_xg_missing$complete_day_status ==
      "imputed"
  )
)

message(
  "Model scoring completed for ",
  format(
    nrow(train_prediction_xg_missing),
    big.mark = ",",
    scientific = FALSE
  ),
  " rows."
)


# =============================================================================
# NORMALIZE DATE COLUMNS
# =============================================================================
#
# Keep every [[column_name]] expression on one logical operator.
# The previous failure was caused by malformed [ [column_name] ] syntax.
# =============================================================================

date_cols <- c(
  "comp_date",
  "last_comp_date",
  "last_two_comp_date"
)

date_data_sets <- list(
  traff_tbl_all_w_missing_trans =
    traff_tbl_all_w_missing_trans,

  traff_tbl_all_w_missing_no_trans =
    traff_tbl_all_w_missing_no_trans,

  traff_tbl_all_zeros =
    traff_tbl_all_zeros,

  train_prediction_xg_missing =
    train_prediction_xg_missing
)


# -----------------------------------------------------------------------------
# VALIDATE DATE COLUMNS EXIST
# -----------------------------------------------------------------------------

for (
  data_set_name in names(date_data_sets)
) {

  missing_date_columns <- setdiff(
    date_cols,
    names(
      date_data_sets[[data_set_name]]
    )
  )

  if (length(missing_date_columns) > 0L) {

    stop(
      paste0(
        data_set_name,
        " is missing required date columns:\n",
        paste(
          missing_date_columns,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }
}


# -----------------------------------------------------------------------------
# CONVERT DATE COLUMNS
# -----------------------------------------------------------------------------

for (column_name in date_cols) {

  traff_tbl_all_w_missing_trans[[column_name]] <-
    convert_existing_date_column(
      traff_tbl_all_w_missing_trans[[column_name]],
      paste0(
        "traff_tbl_all_w_missing_trans$",
        column_name
      )
    )

  traff_tbl_all_w_missing_no_trans[[column_name]] <-
    convert_existing_date_column(
      traff_tbl_all_w_missing_no_trans[[column_name]],
      paste0(
        "traff_tbl_all_w_missing_no_trans$",
        column_name
      )
    )

  traff_tbl_all_zeros[[column_name]] <-
    convert_existing_date_column(
      traff_tbl_all_zeros[[column_name]],
      paste0(
        "traff_tbl_all_zeros$",
        column_name
      )
    )

  train_prediction_xg_missing[[column_name]] <-
    convert_existing_date_column(
      train_prediction_xg_missing[[column_name]],
      paste0(
        "train_prediction_xg_missing$",
        column_name
      )
    )
}


# -----------------------------------------------------------------------------
# CONFIRM DATE NORMALIZATION
# -----------------------------------------------------------------------------

date_data_sets <- list(
  traff_tbl_all_w_missing_trans =
    traff_tbl_all_w_missing_trans,

  traff_tbl_all_w_missing_no_trans =
    traff_tbl_all_w_missing_no_trans,

  traff_tbl_all_zeros =
    traff_tbl_all_zeros,

  train_prediction_xg_missing =
    train_prediction_xg_missing
)

for (
  data_set_name in names(date_data_sets)
) {

  for (column_name in date_cols) {

    normalized_column <-
      date_data_sets[[data_set_name]][[column_name]]

    if (!inherits(normalized_column, "Date")) {

      stop(
        paste0(
          data_set_name,
          "$",
          column_name,
          " is not a Date after normalization. ",
          "Found class: ",
          paste(
            class(normalized_column),
            collapse = ", "
          )
        ),
        call. = FALSE
      )
    }
  }
}

message("---------------------------------------")
message("DATE NORMALIZATION COMPLETE")
message("---------------------------------------")

message(
  "Normalized date columns: ",
  paste(
    date_cols,
    collapse = ", "
  )
)


# =============================================================================
# BUILD FINAL IMPUTED DATASET
# =============================================================================
#
# Combine:
#   1. Counter rows with transactions
#   2. Counter rows with zero transactions
#   3. Non-counter rows with zero transactions
#   4. Newly modeled non-counter rows
# =============================================================================

traff_tbl_complete_missing_imputed <-
  traff_tbl_all_w_missing_trans %>%
  left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    )
  ) %>%
  left_join(
    transactions_master %>%
      rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%
  bind_rows(
    traff_tbl_all_w_missing_no_trans %>%
      left_join(
        avg_traffic_day,
        by = c(
          "banner",
          "channel",
          "trans_date"
        )
      ) %>%
      left_join(
        transactions_master %>%
          rename(
            total_sales = sales
          ),
        by = c(
          "ssc_store_number",
          "trans_date"
        )
      )
  ) %>%
  bind_rows(
    traff_tbl_all_zeros
  ) %>%
  bind_rows(
    train_prediction_xg_missing
  )


# =============================================================================
# REPLACE SALES AND TRANSACTIONS WITH MERCH NET
# =============================================================================

traff_tbl_complete_missing_imputed <-
  traff_tbl_complete_missing_imputed %>%
  select(
    -any_of(
      "merch_sales"
    )
  ) %>%
  left_join(
    merch_net_sales,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%
  mutate(
    transactions_cnt =
      merch_transactions_cnt,

    sales =
      merch_sales
  ) %>%
  select(
    -merch_transactions_cnt,
    -merch_sales
  ) %>%
  mutate(
    transactions_cnt = ifelse(
      is.na(transactions_cnt),
      0,
      transactions_cnt
    ),

    sales = ifelse(
      is.na(sales),
      0,
      sales
    )
  )


# =============================================================================
# VALIDATE FINAL DATASET
# =============================================================================

expected_final_rows <-
  nrow(
    traff_tbl_all_w_missing_trans
  ) +
  nrow(
    traff_tbl_all_w_missing_no_trans
  ) +
  nrow(
    traff_tbl_all_zeros
  ) +
  nrow(
    train_prediction_xg_missing
  )

required_final_columns <- c(
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "transactions_cnt",
  "sales",
  "complete_day_status"
)

missing_final_columns <- setdiff(
  required_final_columns,
  names(
    traff_tbl_complete_missing_imputed
  )
)

if (length(missing_final_columns) > 0L) {

  stop(
    paste0(
      "Final imputed dataset is missing required columns:\n",
      paste(
        missing_final_columns,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

if (
  nrow(
    traff_tbl_complete_missing_imputed
  ) == 0L
) {

  stop(
    "Final imputed dataset contains zero rows.",
    call. = FALSE
  )
}

if (
  nrow(
    traff_tbl_complete_missing_imputed
  ) != expected_final_rows
) {

  stop(
    paste0(
      "Final row count does not match the expected combined row count.\n",
      "Expected: ",
      format(
        expected_final_rows,
        big.mark = ",",
        scientific = FALSE
      ),
      "\n",
      "Found: ",
      format(
        nrow(
          traff_tbl_complete_missing_imputed
        ),
        big.mark = ",",
        scientific = FALSE
      )
    ),
    call. = FALSE
  )
}

if (
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$traffic_out
    )
  )
) {

  stop(
    paste0(
      "Final imputed dataset contains ",
      sum(
        !is.finite(
          traff_tbl_complete_missing_imputed$traffic_out
        )
      ),
      " non-finite traffic values."
    ),
    call. = FALSE
  )
}

message("---------------------------------------")
message("MODULE 03 FINAL DATASET")
message("---------------------------------------")

message(
  "Counter rows with transactions: ",
  format(
    nrow(
      traff_tbl_all_w_missing_trans
    ),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Counter rows with zero transactions: ",
  format(
    nrow(
      traff_tbl_all_w_missing_no_trans
    ),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Non-counter zero-transaction rows: ",
  format(
    nrow(
      traff_tbl_all_zeros
    ),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Non-counter modeled rows: ",
  format(
    nrow(
      train_prediction_xg_missing
    ),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Final combined rows: ",
  format(
    nrow(
      traff_tbl_complete_missing_imputed
    ),
    big.mark = ",",
    scientific = FALSE
  )
)


# =============================================================================
# SAVE REQUIRED OUTPUTS
# =============================================================================

final_imputed_rds <- file.path(
  rds_dir,
  "traff_tbl_complete_missing_imputed.rds"
)

stage2_scored_non_counter_rds <- file.path(
  rds_dir,
  "stage2_scored_non_counter_rows.rds"
)

saveRDS(
  traff_tbl_complete_missing_imputed,
  final_imputed_rds
)

# This is an execution-specific checkpoint for Module 05 reconciliation.
# It is not a permanent business report.
saveRDS(
  train_prediction_xg_missing,
  stage2_scored_non_counter_rds
)


# -----------------------------------------------------------------------------
# PRESERVE PRODUCTION CSV OUTPUT STRUCTURE
# -----------------------------------------------------------------------------
#
# Production uses write.csv() with default row.names = TRUE.
# -----------------------------------------------------------------------------

write.csv(
  traff_tbl_complete_missing_imputed,
  imputed_output_file
)


# =============================================================================
# CONFIRM REQUIRED OUTPUTS
# =============================================================================

module_03_files <- c(
  final_imputed_rds,
  stage2_scored_non_counter_rds,
  imputed_output_file
)

missing_module_03_files <- module_03_files[
  !file.exists(
    module_03_files
  )
]

if (length(missing_module_03_files) > 0L) {

  stop(
    paste0(
      "Module 03 did not create required output files:\n",
      paste(
        missing_module_03_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

empty_module_03_files <- module_03_files[
  file.info(
    module_03_files
  )$size <= 0
]

if (length(empty_module_03_files) > 0L) {

  stop(
    paste0(
      "Module 03 created empty output files:\n",
      paste(
        empty_module_03_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

message("---------------------------------------")
message("MODULE 03 OUTPUT FILES")
message("---------------------------------------")

for (module_file in module_03_files) {

  message(
    basename(module_file),
    ": ",
    format(
      file.info(module_file)$size,
      big.mark = ",",
      scientific = FALSE
    ),
    " bytes"
  )
}


# =============================================================================
# CLEAN TEMPORARY OBJECTS
# =============================================================================

rm(
  model_test_prediction,
  prediction_result,
  traffic_recipe_impute,
  date_data_sets
)

gc()

message(
  "Imputed traffic RDS: ",
  final_imputed_rds
)

message(
  "Stage 2 scored non-counter checkpoint: ",
  stage2_scored_non_counter_rds
)

message(
  "Imputed traffic CSV: ",
  imputed_output_file
)

message("---------------------------------------")
message("MODULE 03 COMPLETE")
message("---------------------------------------")
