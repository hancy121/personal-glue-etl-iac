# ==================================================
# STAGE 3: DAILY MISSING-DAYS IMPUTATION
# MODULE 08: MISSING-DAY SCORING AND FINAL OUTPUT
# ==================================================

source(
  "03_daily_missing_days/modules/00_configuration.R",
  local = TRUE
)

message("MODULE 08 STARTED")


# ==================================================
# 1. INPUT FILES
# ==================================================

missing_data_file <- file.path(
  STAGE3_RDS_DIR,
  "traff_tbl_missing.rds"
)

complete_data_file <- file.path(
  STAGE3_RDS_DIR,
  "traff_tbl_complete.rds"
)

zero_transaction_file <- file.path(
  STAGE3_RDS_DIR,
  "traff_tbl_zero_trans.rds"
)

model_rds_file <- file.path(
  STAGE3_RDS_DIR,
  "official_missing_days_model_merch_Q4_2026.rds"
)

model_ubj_file <- file.path(
  STAGE3_RDS_DIR,
  "official_missing_days_model_merch_Q4_2026.ubj"
)

# Use the training-prepared recipe.
prepared_recipe_file <- SCRIPT1_RECIPE_RDS

input_files <- c(
  missing_data_file,
  complete_data_file,
  zero_transaction_file,
  model_rds_file,
  prepared_recipe_file
)


# ==================================================
# 2. VALIDATE INPUT FILES
# ==================================================

missing_input_files <- input_files[
  !file.exists(
    input_files
  )
]

if (length(missing_input_files) > 0) {
  stop(
    paste0(
      "Module 08 inputs are missing:\n",
      paste(
        missing_input_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

empty_input_files <- input_files[
  file.info(
    input_files
  )$size <= 0
]

if (length(empty_input_files) > 0) {
  stop(
    paste0(
      "Module 08 inputs are empty:\n",
      paste(
        empty_input_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# ==================================================
# 3. LOAD SCORING POPULATIONS
# ==================================================

traff_tbl_missing <- readRDS(
  missing_data_file
)

traff_tbl_complete <- readRDS(
  complete_data_file
)

traff_tbl_zero_trans <- readRDS(
  zero_transaction_file
)

if (!is.data.frame(traff_tbl_missing)) {
  stop(
    "The missing-day dataset is invalid.",
    call. = FALSE
  )
}

if (!is.data.frame(traff_tbl_complete)) {
  stop(
    "The complete-day dataset is invalid.",
    call. = FALSE
  )
}

if (!is.data.frame(traff_tbl_zero_trans)) {
  stop(
    "The complete-zero dataset is invalid.",
    call. = FALSE
  )
}

if (nrow(traff_tbl_missing) == 0) {
  stop(
    "The missing-day dataset contains no rows.",
    call. = FALSE
  )
}


# ==================================================
# 4. LOAD APPROVED MODEL FROM RDS
# ==================================================

message("")
message("Loading production model from RDS...")

model_fit_xgboost <- readRDS(
  model_rds_file
)

# Validate the parsnip model_fit wrapper.
if (!inherits(model_fit_xgboost, "model_fit")) {
  stop(
    "The Missing Days RDS model is not a valid model_fit object.",
    call. = FALSE
  )
}

# Validate the XGBoost booster stored inside the RDS wrapper.
if (
  !any(
    class(model_fit_xgboost$fit) %in%
      c(
        "xgb.Booster",
        "_xgb.Booster"
      )
  )
) {
  stop(
    paste0(
      "The RDS model wrapper was loaded, but its internal ",
      "XGBoost booster is invalid.
",
      "Internal fit class: ",
      paste(class(model_fit_xgboost$fit), collapse = ", ")
    ),
    call. = FALSE
  )
}

message("RDS model loaded successfully.")
message("Model wrapper class:")
print(class(model_fit_xgboost))
message("Internal booster class:")
print(class(model_fit_xgboost$fit))

# ==================================================
# 5. LOAD PREPARED STAGE 1 RECIPE
# ==================================================

traffic_recipe_prep_missing <- readRDS(
  prepared_recipe_file
)

if (!inherits(traffic_recipe_prep_missing, "recipe")) {
  stop(
    "The prepared Missing Days recipe is invalid.",
    call. = FALSE
  )
}

message(
  "Prepared Stage 1 recipe loaded: ",
  prepared_recipe_file
)


# ==================================================
# 6. DIAGNOSTIC: SCORING CATEGORICAL VALUES
# ==================================================

if (
  "sub_channel" %in%
    names(traff_tbl_missing)
) {

  scoring_sub_channels <- sort(
    unique(
      as.character(
        traff_tbl_missing$sub_channel
      )
    )
  )

  message("")
  message("Scoring sub_channel values:")

  print(
    scoring_sub_channels
  )
}


# ==================================================
# 7. BAKE MISSING-DAY ROWS
# ==================================================

# Do not prepare a new recipe from today's missing rows.
# Baking with the approved Stage 1 prepared recipe keeps
# the feature schema aligned with model training.

traffic_recipe_train_missing <- tryCatch(
  {
    recipes::bake(
      traffic_recipe_prep_missing,
      new_data = traff_tbl_missing
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The approved Stage 1 recipe could not bake ",
        "the missing-day scoring population.\n",
        "Recipe error: ",
        conditionMessage(error_condition)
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
    paste0(
      "Missing-day recipe row alignment failed.\n",
      "Input rows: ",
      nrow(traff_tbl_missing),
      "\nBaked rows: ",
      nrow(traffic_recipe_train_missing)
    ),
    call. = FALSE
  )
}


# ==================================================
# 8. DIAGNOSTIC: BAKED MODEL FEATURES
# ==================================================

sub_channel_columns <- names(
  traffic_recipe_train_missing
)[
  grepl(
    "^sub_channel",
    names(
      traffic_recipe_train_missing
    )
  )
]

message("")
message("========================================")
message("BAKED MODEL FEATURE DIAGNOSTIC")
message("========================================")

message("Baked sub_channel columns:")

print(
  sub_channel_columns
)

baked_columns_file <- file.path(
  STAGE3_OUTPUT_DIR,
  "baked_model_columns.txt"
)

writeLines(
  names(
    traffic_recipe_train_missing
  ),
  baked_columns_file
)

message(
  "Baked columns saved to: ",
  baked_columns_file
)


# ==================================================
# 9. DIAGNOSTIC: MODEL FEATURE NAMES
# ==================================================

model_feature_names <-
  model_fit_xgboost$fit$feature_names

if (is.null(model_feature_names)) {

  message(
    "The XGBoost booster did not expose feature_names."
  )

} else {

  model_sub_channel_features <-
    model_feature_names[
      grepl(
        "^sub_channel",
        model_feature_names
      )
    ]

  message("Model sub_channel features:")

  print(
    model_sub_channel_features
  )

  model_columns_file <- file.path(
    STAGE3_OUTPUT_DIR,
    "model_expected_columns.txt"
  )

  writeLines(
    model_feature_names,
    model_columns_file
  )

  message(
    "Model columns saved to: ",
    model_columns_file
  )
}


# ==================================================
# 10. VALIDATE FEATURE COMPATIBILITY
# ==================================================

if (!is.null(model_feature_names)) {

  # The recipe output can include the outcome column.
  baked_predictor_names <- setdiff(
    names(
      traffic_recipe_train_missing
    ),
    "traffic_out"
  )

  missing_model_columns <- setdiff(
    model_feature_names,
    baked_predictor_names
  )

  extra_baked_columns <- setdiff(
    baked_predictor_names,
    model_feature_names
  )

  message(
    "Model features expected: ",
    length(model_feature_names)
  )

  message(
    "Baked predictors available: ",
    length(baked_predictor_names)
  )

  message(
    "Missing model features: ",
    length(missing_model_columns)
  )

  if (length(missing_model_columns) > 0) {

    print(
      missing_model_columns
    )

    stop(
      paste0(
        "The baked scoring data is missing model features: ",
        paste(
          missing_model_columns,
          collapse = ", "
        ),
        "\nAvailable sub_channel features: ",
        paste(
          sub_channel_columns,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  message(
    "Additional baked features: ",
    length(extra_baked_columns)
  )

  if (length(extra_baked_columns) > 0) {
    print(
      extra_baked_columns
    )
  }
}


# ==================================================
# 11. TEST MODEL ON SMALL SAMPLE
# ==================================================

test_row_count <- min(
  5L,
  nrow(
    traffic_recipe_train_missing
  )
)

model_test_prediction <- tryCatch(
  {
    predict(
      model_fit_xgboost,
      new_data =
        traffic_recipe_train_missing[
          seq_len(test_row_count),
          ,
          drop = FALSE
        ]
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The approved model failed its test prediction.\n",
        "Prediction error: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (
  !is.data.frame(model_test_prediction)
  ||
  !".pred" %in%
    names(model_test_prediction)
  ||
  any(
    !is.finite(
      model_test_prediction$.pred
    )
  )
) {
  stop(
    "The model test prediction was invalid.",
    call. = FALSE
  )
}

message(
  "Model prediction test passed for ",
  test_row_count,
  " rows."
)


# ==================================================
# 12. SCORE ALL MISSING DAYS
# ==================================================

missing_day_predictions <- tryCatch(
  {
    predict(
      model_fit_xgboost,
      new_data =
        traffic_recipe_train_missing
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The Missing Days model could not score ",
        "the full missing-day population.\n",
        "Prediction error: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (
  !is.data.frame(missing_day_predictions)
  ||
  !".pred" %in%
    names(missing_day_predictions)
  ||
  nrow(missing_day_predictions) !=
    nrow(traff_tbl_missing)
  ||
  any(
    !is.finite(
      missing_day_predictions$.pred
    )
  )
) {
  stop(
    "The Missing Days model returned invalid predictions.",
    call. = FALSE
  )
}


# ==================================================
# 13. BACK-TRANSFORM PREDICTIONS
# ==================================================

# Production transformation:
#
# traffic_out = exp(.pred) - 1
#
# expm1(.pred) is mathematically equivalent.

train_prediction_xg_missing <-
  missing_day_predictions %>%
  bind_cols(
    traff_tbl_missing
  ) %>%
  mutate(
    traffic_out =
      expm1(.pred)
  ) %>%
  select(
    -.pred
  ) %>%
  mutate(
    complete_day_status =
      "missing"
  )

if (
  any(
    !is.finite(
      train_prediction_xg_missing$
        traffic_out
    )
  )
) {
  stop(
    "The transformed missing-day predictions are invalid.",
    call. = FALSE
  )
}


# ==================================================
# 14. REJOIN ALL RECORDS
# ==================================================

traff_tbl_all_w_missing <-
  traff_tbl_complete %>%
  mutate(
    complete_day_status =
      "complete"
  ) %>%
  rbind(
    traff_tbl_zero_trans %>%
      mutate(
        complete_day_status =
          "complete_zero"
      )
  ) %>%
  rbind(
    train_prediction_xg_missing
  )


# ==================================================
# 15. VALIDATE FINAL OUTPUT
# ==================================================

expected_final_rows <-
  nrow(traff_tbl_complete) +
  nrow(traff_tbl_zero_trans) +
  nrow(train_prediction_xg_missing)

if (
  nrow(traff_tbl_all_w_missing) !=
    expected_final_rows
) {
  stop(
    paste0(
      "Final row count does not match the three ",
      "input groups.\n",
      "Expected rows: ",
      expected_final_rows,
      "\nFinal rows: ",
      nrow(traff_tbl_all_w_missing)
    ),
    call. = FALSE
  )
}

if (
  any(
    !traff_tbl_all_w_missing$
      complete_day_status %in%
      c(
        "complete",
        "complete_zero",
        "missing"
      )
  )
) {
  stop(
    "Final Stage 3 output contains invalid statuses.",
    call. = FALSE
  )
}

if (
  any(
    is.na(
      traff_tbl_all_w_missing$
        traffic_out
    )
  )
) {
  stop(
    "Final Stage 3 output contains missing traffic.",
    call. = FALSE
  )
}


# ==================================================
# 16. SAVE FINAL OUTPUTS
# ==================================================

write.csv(
  traff_tbl_all_w_missing,
  STAGE3_OUTPUT_CSV
)

saveRDS(
  traff_tbl_all_w_missing,
  STAGE3_OUTPUT_RDS
)

output_files <- c(
  STAGE3_OUTPUT_CSV,
  STAGE3_OUTPUT_RDS
)

missing_output_files <- output_files[
  !file.exists(
    output_files
  )
]

if (length(missing_output_files) > 0) {
  stop(
    paste0(
      "Module 08 failed to save outputs:\n",
      paste(
        missing_output_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

empty_output_files <- output_files[
  file.info(
    output_files
  )$size <= 0
]

if (length(empty_output_files) > 0) {
  stop(
    paste0(
      "Module 08 saved empty outputs:\n",
      paste(
        empty_output_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# ==================================================
# 17. FINAL SUMMARY
# ==================================================

message("")
message("========================================")
message("MODULE 08 COMPLETE")
message("========================================")

message(
  "Final rows: ",
  format(
    nrow(
      traff_tbl_all_w_missing
    ),
    big.mark = ","
  )
)

message(
  "Complete rows: ",
  format(
    nrow(
      traff_tbl_complete
    ),
    big.mark = ","
  )
)

message(
  "Complete-zero rows: ",
  format(
    nrow(
      traff_tbl_zero_trans
    ),
    big.mark = ","
  )
)

message(
  "Missing rows scored: ",
  format(
    nrow(
      train_prediction_xg_missing
    ),
    big.mark = ","
  )
)

message(
  "CSV output: ",
  STAGE3_OUTPUT_CSV
)

message(
  "RDS output: ",
  STAGE3_OUTPUT_RDS
)

print("Finished")
