readr::write_csv(
  traff_tbl_all_w_missing_trans,
  "/home/ec2-user/SageMaker/stage4-notebooks/data/stage4_model2_accuracy_features.csv"
)







# ============================================================
# CELL 1: PACKAGES, PATHS AND INPUT LOADING
# ============================================================

required_packages <- c(
  "dplyr",
  "tidyr",
  "readr",
  "lubridate",
  "recipes",
  "parsnip",
  "xgboost"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(
    missing_packages,
    repos = "https://cloud.r-project.org",
    dependencies = c("Depends", "Imports", "LinkingTo")
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(recipes)
  library(parsnip)
  library(xgboost)
})

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------

BASE_DIR <- "/home/ec2-user/SageMaker/stage4-notebooks"

FEATURE_DATA_FILE <- file.path(
  BASE_DIR,
  "data",
  "stage4_model2_accuracy_features.csv"
)

MODEL_FILE <- file.path(
  BASE_DIR,
  "data",
  "stage2_output",
  "model",
  "official_imputed_model_Q4_2025_update_1.2.26.rds"
)

RECIPE_FILE <- file.path(
  BASE_DIR,
  "data",
  "stage2_output",
  "model",
  "imputed_traffic_recipe_prep.rds"
)

OUTPUT_DIR <- file.path(
  BASE_DIR,
  "notebooks",
  "model_accuracy_output"
)

dir.create(
  OUTPUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# CHECK FILES
# ------------------------------------------------------------

required_files <- c(
  FEATURE_DATA_FILE,
  MODEL_FILE,
  RECIPE_FILE
)

missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  stop(
    "Missing required files:\n",
    paste(missing_files, collapse = "\n"),
    call. = FALSE
  )
}

# ------------------------------------------------------------
# LOAD MODEL AND RECIPE
# ------------------------------------------------------------

model_fit <- readRDS(MODEL_FILE)
recipe_prep <- readRDS(RECIPE_FILE)

# ------------------------------------------------------------
# LOAD STAGE 4 FEATURE-ENGINEERED DATA
# ------------------------------------------------------------

stage4_features <- read_csv(
  FEATURE_DATA_FILE,
  show_col_types = FALSE
) %>%
  mutate(
    trans_date = as.Date(trans_date)
  )

cat("CELL 1 COMPLETE\n")
cat("Feature rows:", nrow(stage4_features), "\n")
cat("Model loaded:", file.exists(MODEL_FILE), "\n")
cat("Recipe loaded:", file.exists(RECIPE_FILE), "\n")
cat("Output directory:", OUTPUT_DIR, "\n")










# ============================================================
# CELL 2: STAGE 4 MODEL 2 ACCURACY TEST
# ============================================================

# ------------------------------------------------------------
# 1. VALIDATE REQUIRED COLUMNS
# ------------------------------------------------------------

required_columns <- c(
  "ssc_store_number",
  "trans_date",
  "complete_day_status",
  "traffic_out",
  "transactions_cnt",
  "banner"
)

missing_columns <- setdiff(
  required_columns,
  names(stage4_features)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns in feature dataset: ",
    paste(missing_columns, collapse = ", ")
  )
}

# ------------------------------------------------------------
# 2. FIND REQUIRED RECIPE PREDICTORS
# ------------------------------------------------------------

recipe_variables <- recipes::summary(recipe_prep)

required_predictors <- recipe_variables %>%
  filter(role == "predictor") %>%
  pull(variable) %>%
  unique()

missing_predictors <- setdiff(
  required_predictors,
  names(stage4_features)
)

if (length(missing_predictors) > 0) {
  stop(
    "Feature dataset does not contain all Model 2 recipe inputs.\n",
    "Missing predictors:\n",
    paste(missing_predictors, collapse = ", ")
  )
}

cat("All required Model 2 input columns are available.\n")

# ------------------------------------------------------------
# 3. SELECT ACTUAL TRAFFIC RECORDS
# ------------------------------------------------------------

evaluation_data <- stage4_features %>%
  mutate(
    status_normalized = tolower(
      trimws(as.character(complete_day_status))
    )
  ) %>%
  filter(
    status_normalized == "complete",
    is.finite(traffic_out),
    traffic_out > 0,
    is.finite(transactions_cnt),
    transactions_cnt > 0
  )

if (nrow(evaluation_data) == 0) {
  stop("No eligible actual traffic records found.")
}

# ------------------------------------------------------------
# 4. SELECT LATEST AVAILABLE MONTH
# ------------------------------------------------------------

available_months <- evaluation_data %>%
  mutate(
    evaluation_year = year(trans_date),
    evaluation_month = month(trans_date)
  ) %>%
  count(
    evaluation_year,
    evaluation_month,
    name = "Actual_Rows"
  ) %>%
  arrange(
    desc(evaluation_year),
    desc(evaluation_month)
  )

print(available_months, n = 12)

EVALUATION_YEAR <- available_months$evaluation_year[1]
EVALUATION_MONTH <- available_months$evaluation_month[1]

evaluation_actual <- evaluation_data %>%
  filter(
    year(trans_date) == EVALUATION_YEAR,
    month(trans_date) == EVALUATION_MONTH
  )

cat(
  "\nEvaluation period:",
  EVALUATION_YEAR,
  sprintf("%02d", EVALUATION_MONTH),
  "\n"
)

cat("Actual rows:", nrow(evaluation_actual), "\n")
cat(
  "Actual stores:",
  n_distinct(evaluation_actual$ssc_store_number),
  "\n"
)

# ------------------------------------------------------------
# 5. CHECK DUPLICATE STORE-DATE RECORDS
# ------------------------------------------------------------

duplicate_keys <- evaluation_actual %>%
  count(ssc_store_number, trans_date) %>%
  filter(n > 1)

if (nrow(duplicate_keys) > 0) {
  stop(
    "Duplicate store-date records found: ",
    nrow(duplicate_keys)
  )
}

# ------------------------------------------------------------
# 6. APPLY SAVED MODEL 2 RECIPE
# ------------------------------------------------------------

evaluation_baked <- recipes::bake(
  recipe_prep,
  new_data = evaluation_actual
)

if (nrow(evaluation_baked) != nrow(evaluation_actual)) {
  stop("Recipe bake changed the number of evaluation rows.")
}

# ------------------------------------------------------------
# 7. PREDICT USING MODEL 2
# ------------------------------------------------------------

prediction_result <- predict(
  model_fit,
  new_data = evaluation_baked
)

if (
  !".pred" %in% names(prediction_result) ||
  any(!is.finite(prediction_result$.pred))
) {
  stop("Model 2 generated invalid predictions.")
}

# Reverse log transformation used during training
accuracy_detail <- evaluation_actual %>%
  transmute(
    ssc_store_number,
    trans_date,
    banner,
    transactions_cnt,
    actual_traffic = traffic_out
  ) %>%
  bind_cols(prediction_result) %>%
  mutate(
    predicted_traffic = pmax(expm1(.pred), 0),
    error = predicted_traffic - actual_traffic,
    absolute_error = abs(error),
    squared_error = error^2,
    absolute_percentage_error =
      absolute_error / actual_traffic * 100,
    prediction_direction = case_when(
      error < 0 ~ "UNDER",
      error > 0 ~ "OVER",
      TRUE ~ "EXACT"
    )
  ) %>%
  select(-.pred)

# ------------------------------------------------------------
# 8. ACCURACY METRICS
# ------------------------------------------------------------

calculate_accuracy <- function(data) {

  actual_total <- sum(data$actual_traffic, na.rm = TRUE)

  predicted_total <- sum(data$predicted_traffic, na.rm = TRUE)

  absolute_error_total <- sum(data$absolute_error, na.rm = TRUE)

  if (actual_total <= 0) {
    stop("Actual traffic total must be positive.")
  }

  tibble(
    Rows = nrow(data),

    Stores = n_distinct(data$ssc_store_number),

    Actual_Traffic = round(actual_total, 2),

    Predicted_Traffic = round(predicted_total, 2),

    Traffic_Difference = round(
      predicted_total - actual_total, 2
    ),

    MAE = round(
      mean(data$absolute_error, na.rm = TRUE), 2
    ),

    RMSE = round(
      sqrt(mean(data$squared_error, na.rm = TRUE)), 2
    ),

    WAPE_Percent = round(
      absolute_error_total / actual_total * 100, 2
    ),

    Bias_Percent = round(
      (predicted_total - actual_total) /
        actual_total * 100, 2
    ),

    Within_10_Percent = round(
      mean(
        data$absolute_percentage_error <= 10,
        na.rm = TRUE
      ) * 100, 2
    ),

    Within_25_Percent = round(
      mean(
        data$absolute_percentage_error <= 25,
        na.rm = TRUE
      ) * 100, 2
    )
  )
}

# ------------------------------------------------------------
# 9. OVERALL ACCURACY
# ------------------------------------------------------------

overall_accuracy <- calculate_accuracy(
  accuracy_detail
) %>%
  mutate(
    Level = "OVERALL",
    Segment = "ALL",
    .before = 1
  )

# ------------------------------------------------------------
# 10. BRAND-LEVEL ACCURACY
# ------------------------------------------------------------

brand_accuracy <- accuracy_detail %>%
  group_by(banner) %>%
  group_modify(
    ~ calculate_accuracy(.x)
  ) %>%
  ungroup() %>%
  rename(Segment = banner) %>%
  mutate(
    Level = "BRAND",
    .before = 1
  )

accuracy_summary <- bind_rows(
  overall_accuracy,
  brand_accuracy
)

print(accuracy_summary, n = Inf, width = Inf)

# ------------------------------------------------------------
# 11. SAVE REPORTS
# ------------------------------------------------------------

evaluation_period <- paste0(
  EVALUATION_YEAR,
  "_",
  sprintf("%02d", EVALUATION_MONTH)
)

summary_file <- file.path(
  OUTPUT_DIR,
  paste0(
    "stage4_model2_accuracy_",
    evaluation_period,
    "_summary.csv"
  )
)

detail_file <- file.path(
  OUTPUT_DIR,
  paste0(
    "stage4_model2_accuracy_",
    evaluation_period,
    "_detail.csv"
  )
)

write_csv(accuracy_summary, summary_file)
write_csv(accuracy_detail, detail_file)

cat("\nSTAGE 4 MODEL 2 ACCURACY TEST COMPLETE\n")
cat("Evaluation period:", evaluation_period, "\n")
cat("Summary:", summary_file, "\n")
cat("Detail:", detail_file, "\n")













