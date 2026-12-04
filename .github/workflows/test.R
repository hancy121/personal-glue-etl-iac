# =============================================================================
# MODEL ACCURACY REPORT
# File: model_accuracy.R
#
# Purpose:
#   Evaluate the saved Stage 2 imputed-traffic model against actual counter
#   traffic for the latest available month, then generate brand-level metrics.
#
# Outputs:
#   model_accuracy_YYYY_MM.csv        - requested brand-level report
#   model_accuracy_detail_YYYY_MM.csv - row-level actual/predicted results
#
# Environment-variable overrides:
#   STAGE3_FILE, MODEL_FILE, RECIPE_FILE, OUTPUT_DIR
#   EVALUATION_YEAR, EVALUATION_MONTH (optional; defaults to latest eligible month)
#   BALANCED_BIAS_TOLERANCE_PCT (default: 1.0)
# =============================================================================


# -----------------------------------------------------------------------------
# 1. PACKAGES
# -----------------------------------------------------------------------------

required_packages <- c("dplyr", "readr", "lubridate", "recipes", "parsnip")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org",
    dependencies = c("Depends", "Imports", "LinkingTo")
  )
}

still_missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(still_missing) > 0L) {
  stop(
    "Required packages are unavailable: ",
    paste(still_missing, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(lubridate)
  library(recipes)
  library(parsnip)
})


# -----------------------------------------------------------------------------
# 2. CONFIGURATION
# -----------------------------------------------------------------------------

get_env_or_default <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (!nzchar(trimws(value))) default else value
}

STAGE3_FILE <- get_env_or_default(
  "STAGE3_FILE",
  paste0(
    "/home/ec2-user/SageMaker/stage4-notebooks/data/",
    "stage3_output/traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
  )
)

MODEL_FILE <- get_env_or_default(
  "MODEL_FILE",
  paste0(
    "/home/ec2-user/SageMaker/stage4-notebooks/data/",
    "stage2_output/model/",
    "official_imputed_model_Q4_2025_update_1.2.26.rds"
  )
)

RECIPE_FILE <- get_env_or_default(
  "RECIPE_FILE",
  paste0(
    "/home/ec2-user/SageMaker/stage4-notebooks/data/",
    "stage2_output/model/imputed_traffic_recipe_prep.rds"
  )
)

OUTPUT_DIR <- get_env_or_default(
  "OUTPUT_DIR",
  paste0(
    "/home/ec2-user/SageMaker/stage4-notebooks/",
    "notebooks/model_accuracy_output"
  )
)

# If both variables are supplied, evaluate that exact month.
# Otherwise, automatically select the latest month with eligible actual rows.
EVALUATION_YEAR <- suppressWarnings(
  as.integer(Sys.getenv("EVALUATION_YEAR", unset = ""))
)
EVALUATION_MONTH <- suppressWarnings(
  as.integer(Sys.getenv("EVALUATION_MONTH", unset = ""))
)

# A total bias within +/-1% is classified as Balanced.
BALANCED_BIAS_TOLERANCE_PCT <- suppressWarnings(
  as.numeric(Sys.getenv("BALANCED_BIAS_TOLERANCE_PCT", unset = "1.0"))
)

if (
  length(BALANCED_BIAS_TOLERANCE_PCT) != 1L ||
  is.na(BALANCED_BIAS_TOLERANCE_PCT) ||
  BALANCED_BIAS_TOLERANCE_PCT < 0
) {
  stop("BALANCED_BIAS_TOLERANCE_PCT must be a non-negative number.")
}

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

required_files <- c(STAGE3_FILE, MODEL_FILE, RECIPE_FILE)
missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0L) {
  stop(
    "Required input files were not found:\n",
    paste(missing_files, collapse = "\n"),
    call. = FALSE
  )
}

message("Reading Stage 3 data: ", STAGE3_FILE)


# -----------------------------------------------------------------------------
# 3. LOAD AND VALIDATE INPUT DATA
# -----------------------------------------------------------------------------

stage3_data <- readr::read_csv(
  STAGE3_FILE,
  show_col_types = FALSE,
  guess_max = 100000
)

required_columns <- c(
  "banner",
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "complete_day_status",
  "transactions_cnt"
)

missing_columns <- setdiff(required_columns, names(stage3_data))

if (length(missing_columns) > 0L) {
  stop(
    "Stage 3 data is missing required columns: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

stage3_data <- stage3_data %>%
  mutate(
    banner = trimws(as.character(banner)),
    ssc_store_number = trimws(as.character(ssc_store_number)),
    trans_date = as.Date(trans_date),
    traffic_out = suppressWarnings(as.numeric(traffic_out)),
    transactions_cnt = suppressWarnings(as.numeric(transactions_cnt)),
    status_normalized = tolower(trimws(as.character(complete_day_status))),
    status_normalized = gsub(
      "[[:space:]-]+",
      "_",
      status_normalized
    )
  )

if (anyNA(stage3_data$trans_date)) {
  stop("Stage 3 data contains invalid or missing trans_date values.")
}

if (anyNA(stage3_data$banner) || any(stage3_data$banner == "")) {
  stop("Stage 3 data contains blank banner values.")
}

if (
  anyNA(stage3_data$ssc_store_number) ||
  any(stage3_data$ssc_store_number == "")
) {
  stop("Stage 3 data contains blank store identifiers.")
}


# -----------------------------------------------------------------------------
# 4. SELECT EVALUATION MONTH
# -----------------------------------------------------------------------------

eligible_actual_rows <- stage3_data %>%
  filter(
    status_normalized == "complete",
    is.finite(traffic_out),
    traffic_out > 0,
    is.finite(transactions_cnt),
    transactions_cnt >= 0
  ) %>%
  mutate(
    calendar_year = lubridate::year(trans_date),
    calendar_month = lubridate::month(trans_date)
  )

if (nrow(eligible_actual_rows) == 0L) {
  stop(
    "No eligible actual counter-traffic rows were found. ",
    "Expected complete status, positive traffic_out, and valid transactions_cnt."
  )
}

if (xor(is.na(EVALUATION_YEAR), is.na(EVALUATION_MONTH))) {
  stop(
    "Set both EVALUATION_YEAR and EVALUATION_MONTH, or leave both unset."
  )
}

if (is.na(EVALUATION_YEAR) && is.na(EVALUATION_MONTH)) {
  latest_period <- eligible_actual_rows %>%
    distinct(calendar_year, calendar_month) %>%
    arrange(desc(calendar_year), desc(calendar_month)) %>%
    slice(1)

  EVALUATION_YEAR <- latest_period$calendar_year[[1]]
  EVALUATION_MONTH <- latest_period$calendar_month[[1]]
}

if (
  EVALUATION_MONTH < 1L ||
  EVALUATION_MONTH > 12L
) {
  stop("EVALUATION_MONTH must be between 1 and 12.")
}

evaluation_actual <- eligible_actual_rows %>%
  filter(
    calendar_year == EVALUATION_YEAR,
    calendar_month == EVALUATION_MONTH
  )

if (nrow(evaluation_actual) == 0L) {
  stop(
    "No eligible actual rows found for ",
    EVALUATION_YEAR, "-", sprintf("%02d", EVALUATION_MONTH),
    "."
  )
}

duplicate_keys <- evaluation_actual %>%
  count(banner, ssc_store_number, trans_date, name = "row_count") %>%
  filter(row_count > 1L)

if (nrow(duplicate_keys) > 0L) {
  stop(
    "Duplicate brand/store/date records found in the evaluation month. ",
    "Resolve duplicates before calculating accuracy."
  )
}

message(
  "Evaluation period: ",
  EVALUATION_YEAR, "-", sprintf("%02d", EVALUATION_MONTH)
)
message("Actual store-day rows: ", format(nrow(evaluation_actual), big.mark = ","))
message(
  "Stores tested: ",
  format(n_distinct(evaluation_actual$ssc_store_number), big.mark = ",")
)


# -----------------------------------------------------------------------------
# 5. LOAD MODEL AND MATCHING RECIPE
# -----------------------------------------------------------------------------

message("Loading model: ", MODEL_FILE)
model_fit <- readRDS(MODEL_FILE)

message("Loading recipe: ", RECIPE_FILE)
recipe_prep <- readRDS(RECIPE_FILE)

if (!inherits(recipe_prep, "recipe")) {
  stop(
    "RECIPE_FILE does not contain a recipes recipe object. Found class: ",
    paste(class(recipe_prep), collapse = ", ")
  )
}


# -----------------------------------------------------------------------------
# 6. PREPARE ACTUAL ROWS AND GENERATE PREDICTIONS
# -----------------------------------------------------------------------------

evaluation_baked <- tryCatch(
  recipes::bake(
    recipe_prep,
    new_data = evaluation_actual
  ),
  error = function(e) {
    stop(
      "Recipe bake failed. The Stage 3 input may not contain all model ",
      "predictor columns. Original error: ",
      conditionMessage(e),
      call. = FALSE
    )
  }
)

if (nrow(evaluation_baked) != nrow(evaluation_actual)) {
  stop(
    "Recipe bake changed the number of rows. Actual rows: ",
    nrow(evaluation_actual),
    "; baked rows: ",
    nrow(evaluation_baked)
  )
}

prediction_result <- tryCatch(
  predict(model_fit, new_data = evaluation_baked),
  error = function(e) {
    stop(
      "Model prediction failed. Check that MODEL_FILE is compatible with ",
      "RECIPE_FILE. Original error: ",
      conditionMessage(e),
      call. = FALSE
    )
  }
)

if (!".pred" %in% names(prediction_result)) {
  stop("Model prediction output does not contain the expected .pred column.")
}

if (
  nrow(prediction_result) != nrow(evaluation_actual) ||
  any(!is.finite(prediction_result$.pred))
) {
  stop("Model returned missing, non-finite, or mismatched predictions.")
}

# The existing model-accuracy code uses expm1(), meaning the model predicts
# log1p(traffic). Keep this inverse transformation consistent with that model.
accuracy_detail <- evaluation_actual %>%
  transmute(
    Brand = banner,
    Store = ssc_store_number,
    Date = trans_date,
    Actual_Traffic = traffic_out
  ) %>%
  mutate(
    Predicted_Traffic = expm1(prediction_result$.pred),
    Error = Predicted_Traffic - Actual_Traffic,
    Absolute_Error = abs(Error),
    Squared_Error = Error^2
  )

if (any(!is.finite(accuracy_detail$Predicted_Traffic))) {
  stop("Inverse-transformed predictions contain non-finite values.")
}


# -----------------------------------------------------------------------------
# 7. CALCULATE BRAND-LEVEL MODEL ACCURACY
# -----------------------------------------------------------------------------

brand_accuracy <- accuracy_detail %>%
  group_by(Brand) %>%
  summarise(
    Total_Stores_Tested = n_distinct(Store),
    Total_Store_Days_Tested = n(),

    Actual_Traffic = sum(Actual_Traffic, na.rm = TRUE),
    Predicted_Traffic = sum(Predicted_Traffic, na.rm = TRUE),

    MAE = mean(Absolute_Error, na.rm = TRUE),
    RMSE = sqrt(mean(Squared_Error, na.rm = TRUE)),

    WAPE = ifelse(
      sum(Actual_Traffic, na.rm = TRUE) > 0,
      sum(Absolute_Error, na.rm = TRUE) /
        sum(Actual_Traffic, na.rm = TRUE) * 100,
      NA_real_
    ),

    Over_Under_Predict_Pct = ifelse(
      sum(Actual_Traffic, na.rm = TRUE) > 0,
      (
        sum(Predicted_Traffic, na.rm = TRUE) -
          sum(Actual_Traffic, na.rm = TRUE)
      ) / sum(Actual_Traffic, na.rm = TRUE) * 100,
      NA_real_
    ),

    .groups = "drop"
  ) %>%
  mutate(
    Bias_Direction = case_when(
      is.na(Over_Under_Predict_Pct) ~ "Not Available",
      Over_Under_Predict_Pct > BALANCED_BIAS_TOLERANCE_PCT ~ "Over-predicting",
      Over_Under_Predict_Pct < -BALANCED_BIAS_TOLERANCE_PCT ~ "Under-predicting",
      TRUE ~ "Balanced"
    ),
    across(
      c(
        Actual_Traffic,
        Predicted_Traffic,
        MAE,
        RMSE,
        WAPE,
        Over_Under_Predict_Pct
      ),
      ~ round(.x, 2)
    )
  ) %>%
  arrange(Brand) %>%
  select(
    Brand,
    Total_Stores_Tested,
    Total_Store_Days_Tested,
    Actual_Traffic,
    Predicted_Traffic,
    MAE,
    RMSE,
    WAPE,
    Over_Under_Predict_Pct,
    Bias_Direction
  )


# -----------------------------------------------------------------------------
# 8. SAVE REPORTS
# -----------------------------------------------------------------------------

evaluation_period <- paste0(
  EVALUATION_YEAR,
  "_",
  sprintf("%02d", EVALUATION_MONTH)
)

summary_file <- file.path(
  OUTPUT_DIR,
  paste0("model_accuracy_", evaluation_period, ".csv")
)

detail_file <- file.path(
  OUTPUT_DIR,
  paste0("model_accuracy_detail_", evaluation_period, ".csv")
)

readr::write_csv(brand_accuracy, summary_file)
readr::write_csv(accuracy_detail, detail_file)

message("")
message("MODEL ACCURACY REPORT COMPLETED")
message("Evaluation period: ", evaluation_period)
message("Brand report: ", summary_file)
message("Detail report: ", detail_file)
message("Brands reported: ", nrow(brand_accuracy))
print(brand_accuracy, n = Inf, width = Inf)
