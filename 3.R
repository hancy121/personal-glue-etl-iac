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
  is.data.frame(
    traff_tbl_all
  ),
  is.data.frame(
    traff_tbl_all_w_missing_trans
  ),
  is.data.frame(
    traff_tbl_all_w_missing_no_trans
  ),
  is.data.frame(
    avg_traffic_day
  ),
  is.data.frame(
    transactions_master
  ),
  is.data.frame(
    merch_net_sales
  ),
  nrow(
    traff_tbl_all
  ) > 0,
  nrow(
    traff_tbl_all_w_missing_trans
  ) > 0,
  nrow(
    transactions_master
  ) > 0,
  nrow(
    merch_net_sales
  ) > 0
)

message("---------------------------------------")
message("MODULE 03 INPUT SUMMARY")
message("---------------------------------------")

message(
  "Non-counter feature rows: ",
  format(
    nrow(
      traff_tbl_all
    ),
    big.mark = ",",
    scientific = FALSE
  )
)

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


# =============================================================================
# LOAD SELECTED MODEL AND MATCHING PREPARED RECIPE
# =============================================================================

if (!exists("model_source")) {
  stop(
    "model_source is missing. Check 00_packages_and_configuration.R.",
    call. = FALSE
  )
}

if (!exists("imputed_model_json") || !file.exists(imputed_model_json)) {
  stop(
    paste0(
      "Selected Model 2 JSON was not found: ",
      if (exists("imputed_model_json")) imputed_model_json else "not configured"
    ),
    call. = FALSE
  )
}

if (!exists("imputed_model_rds") ||
    !nzchar(imputed_model_rds) ||
    !file.exists(imputed_model_rds)) {
  stop(
    paste0(
      "Prepared recipe RDS was not found. Configure STAGE4_RECIPE_RDS ",
      "with the mounted path to imputed_traffic_recipe_prep.rds. ",
      "The JSON model does not contain the preprocessing recipe."
    ),
    call. = FALSE
  )
}

# This is the separately saved fitted recipe shown in the S3 folder:
# imputed_traffic_recipe_prep.rds
traffic_recipe_prep <- readRDS(imputed_model_rds)

if (!inherits(traffic_recipe_prep, "recipe")) {
  stop(
    paste0(
      "The recipe file did not contain a recipes object. Classes: ",
      paste(class(traffic_recipe_prep), collapse = ", ")
    ),
    call. = FALSE
  )
}

if (!isTRUE(traffic_recipe_prep$trained)) {
  stop(
    "The loaded recipe is not fitted (trained = TRUE).",
    call. = FALSE
  )
}

message("Selected Model 2 source: ", model_source)
message("Prepared recipe loaded: ", basename(imputed_model_rds))

# Load the selected XGBoost JSON model.
model_fit_xgboost <- xgboost::xgb.load(imputed_model_json)

if (
  !inherits(model_fit_xgboost, "xgb.Booster") &&
  !inherits(model_fit_xgboost, "_xgb.Booster")
) {
  stop(
    paste0(
      "Selected JSON did not load as an XGBoost booster. Classes: ",
      paste(class(model_fit_xgboost), collapse = ", ")
    ),
    call. = FALSE
  )
}

message("Selected JSON booster loaded: ", basename(imputed_model_json))

# =============================================================================
# MAKE IMPUTED TRAFFIC SCORING DATASET
# EXACT PRODUCTION LOGIC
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

numeric_cols <- sapply(
  traff_tbl_all,
  is.numeric
)

traff_tbl_all[numeric_cols][
  is.na(
    traff_tbl_all[numeric_cols]
  )
] <- 0


# =============================================================================
# IDENTIFY ZERO-TRANSACTION ROWS
# EXACT PRODUCTION LOGIC
# =============================================================================

traff_tbl_all_zeros <- traff_tbl_all %>%
  filter(
    transactions_cnt == 0
  )


# =============================================================================
# ROWS TO SCORE
# EXACT PRODUCTION LOGIC
# =============================================================================

traff_tbl_all_to_score <- traff_tbl_all %>%
  anti_join(
    traff_tbl_all_zeros,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )

if (
  nrow(
    traff_tbl_all_to_score
  ) == 0L
) {
  stop(
    "Module 03 has no nonzero-transaction rows to score.",
    call. = FALSE
  )
}

message(
  "Rows excluded because transactions are zero: ",
  format(
    nrow(
      traff_tbl_all_zeros
    ),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Rows to score: ",
  format(
    nrow(
      traff_tbl_all_to_score
    ),
    big.mark = ",",
    scientific = FALSE
  )
)


# =============================================================================
# BAKE EXACT PREPARED PRODUCTION RECIPE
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
        "Selected recipe bake failed.\n",
        "Rows supplied: ",
        format(
          nrow(
            traff_tbl_all_to_score
          ),
          big.mark = ",",
          scientific = FALSE
        ),
        "\n",
        "Original error: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

if (!is.data.frame(
  traffic_recipe_impute
)) {
  stop(
    "The selected recipe did not return a data frame.",
    call. = FALSE
  )
}

if (
  nrow(
    traffic_recipe_impute
  ) !=
  nrow(
    traff_tbl_all_to_score
  )
) {
  stop(
    paste0(
      "Baked row count does not match scoring row count.\n",
      "Scoring rows: ",
      nrow(
        traff_tbl_all_to_score
      ),
      "\n",
      "Baked rows: ",
      nrow(
        traffic_recipe_impute
      )
    ),
    call. = FALSE
  )
}

message(
  "Selected recipe baked for ",
  format(
    nrow(
      traffic_recipe_impute
    ),
    big.mark = ",",
    scientific = FALSE
  ),
  " rows."
)


# =============================================================================
# PREPARE JSON BOOSTER INPUT
# =============================================================================

# Recipe baking retains the transformed outcome when it exists.
# The JSON booster must receive predictor columns only.

xgboost_predictor_data <- traffic_recipe_impute %>%
  select(
    -any_of(
      "traffic_out"
    )
  )

non_numeric_predictors <- names(
  xgboost_predictor_data
)[
  !vapply(
    xgboost_predictor_data,
    is.numeric,
    logical(1)
  )
]

if (
  length(
    non_numeric_predictors
  ) > 0L
) {
  stop(
    paste0(
      "The baked recipe contains nonnumeric columns:\n",
      paste(
        non_numeric_predictors,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

xgboost_predictor_matrix <- as.matrix(
  xgboost_predictor_data
)

storage.mode(
  xgboost_predictor_matrix
) <- "double"

if (
  nrow(
    xgboost_predictor_matrix
  ) !=
  nrow(
    traff_tbl_all_to_score
  )
) {
  stop(
    "XGBoost predictor row count does not match scoring data.",
    call. = FALSE
  )
}

if (
  ncol(
    xgboost_predictor_matrix
  ) == 0L
) {
  stop(
    "The selected recipe produced zero predictor columns.",
    call. = FALSE
  )
}

if (
  any(
    !is.finite(
      xgboost_predictor_matrix
    )
  )
) {
  stop(
    paste0(
      "The baked predictor matrix contains ",
      sum(
        !is.finite(
          xgboost_predictor_matrix
        )
      ),
      " non-finite values."
    ),
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE AND ORDER JSON MODEL FEATURES
# =============================================================================

model_feature_names <- model_fit_xgboost$feature_names

if (
  !is.null(
    model_feature_names
  ) &&
  length(
    model_feature_names
  ) > 0L
) {

  missing_model_features <- setdiff(
    model_feature_names,
    colnames(
      xgboost_predictor_matrix
    )
  )

  if (
    length(
      missing_model_features
    ) > 0L
  ) {
    stop(
      paste0(
        "The selected recipe is missing JSON model features:\n",
        paste(
          missing_model_features,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  extra_recipe_features <- setdiff(
    colnames(
      xgboost_predictor_matrix
    ),
    model_feature_names
  )

  if (
    length(
      extra_recipe_features
    ) > 0L
  ) {
    stop(
      paste0(
        "The selected recipe produced extra JSON model features:\n",
        paste(
          extra_recipe_features,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  xgboost_predictor_matrix <-
    xgboost_predictor_matrix[
      ,
      model_feature_names,
      drop = FALSE
    ]
}

message(
  "Selected JSON scoring matrix: ",
  format(
    nrow(
      xgboost_predictor_matrix
    ),
    big.mark = ",",
    scientific = FALSE
  ),
  " rows and ",
  ncol(
    xgboost_predictor_matrix
  ),
  " predictors."
)


# =============================================================================
# GENERATE IMPUTED TRAFFIC PREDICTIONS
# =============================================================================

prediction_result <- tryCatch(
  {
    predict(
      model_fit_xgboost,
      newdata = xgboost_predictor_matrix
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Selected JSON model scoring failed.\n",
        "Rows: ",
        nrow(
          xgboost_predictor_matrix
        ),
        "\n",
        "Predictors: ",
        ncol(
          xgboost_predictor_matrix
        ),
        "\n",
        "Original error: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

if (
  length(
    prediction_result
  ) !=
  nrow(
    traff_tbl_all_to_score
  )
) {
  stop(
    paste0(
      "Prediction count does not match scoring row count.\n",
      "Predictions: ",
      length(
        prediction_result
      ),
      "\n",
      "Scoring rows: ",
      nrow(
        traff_tbl_all_to_score
      )
    ),
    call. = FALSE
  )
}

if (
  any(
    !is.finite(
      prediction_result
    )
  )
) {
  stop(
    paste0(
      "The selected JSON model returned ",
      sum(
        !is.finite(
          prediction_result
        )
      ),
      " non-finite predictions."
    ),
    call. = FALSE
  )
}

train_prediction_xg_missing <-
  tibble::tibble(
    .pred = as.numeric(
      prediction_result
    )
  ) %>%
  bind_cols(
    traff_tbl_all_to_score
  ) %>%
  mutate(
    traffic_out = exp(
      .pred
    ) - 1
  ) %>%
  select(
    -.pred
  ) %>%
  mutate(
    complete_day_status = "imputed"
  )

message(
  "Model scoring completed for ",
  format(
    nrow(
      train_prediction_xg_missing
    ),
    big.mark = ",",
    scientific = FALSE
  ),
  " rows."
)


# =============================================================================
# NORMALIZE DATE COLUMNS
# EXACT PRODUCTION LOGIC
# =============================================================================

date_cols <- c(
  "comp_date",
  "last_comp_date",
  "last_two_comp_date"
)

traff_tbl_all_w_missing_trans[
  date_cols
] <- lapply(
  traff_tbl_all_w_missing_trans[
    date_cols
  ],
  as.Date
)

traff_tbl_all_w_missing_no_trans[
  date_cols
] <- lapply(
  traff_tbl_all_w_missing_no_trans[
    date_cols
  ],
  as.Date
)

traff_tbl_all_zeros[
  date_cols
] <- lapply(
  traff_tbl_all_zeros[
    date_cols
  ],
  as.Date
)

train_prediction_xg_missing[
  date_cols
] <- lapply(
  train_prediction_xg_missing[
    date_cols
  ],
  as.Date
)


# =============================================================================
# BUILD FINAL IMPUTED DATASET
# EXACT PRODUCTION LOGIC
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
# EXACT PRODUCTION LOGIC
# =============================================================================

traff_tbl_complete_missing_imputed <-
  traff_tbl_complete_missing_imputed %>%
  select(
    -merch_sales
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
      is.na(
        transactions_cnt
      ),
      0,
      transactions_cnt
    ),
    sales = ifelse(
      is.na(
        sales
      ),
      0,
      sales
    )
  )


# =============================================================================
# VALIDATE FINAL DATASET
# =============================================================================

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

if (
  length(
    missing_final_columns
  ) > 0L
) {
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

saveRDS(
  train_prediction_xg_missing,
  stage2_scored_non_counter_rds
)


# =============================================================================
# PRESERVE PRODUCTION CSV OUTPUT STRUCTURE
# =============================================================================

# Production uses write.csv() with default row.names = TRUE.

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

stopifnot(
  all(
    file.exists(
      module_03_files
    )
  ),
  all(
    file.info(
      module_03_files
    )$size > 0
  )
)

message("---------------------------------------")
message("MODULE 03 OUTPUT FILES")
message("---------------------------------------")

for (
  module_file in module_03_files
) {
  message(
    basename(
      module_file
    ),
    ": ",
    format(
      file.info(
        module_file
      )$size,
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
  prediction_result,
  traffic_recipe_impute,
  xgboost_predictor_data,
  xgboost_predictor_matrix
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
