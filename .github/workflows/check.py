conda run -n R Rscript -e 'd <- read.csv("reports/stage4_monthly_traffic_validation.csv"); print(d[d$actual_rows == 0, c("brand","month","actual_rows","predicted_rows","complete_zero_rows","missing_store_days")], row.names=FALSE)'




cd ~/SageMaker/stage4-notebooks/stage4_validations

cat > scripts/04_model_accuracy.R <<'EOF'
# =============================================================================
# STAGE 4 - MONTHLY MODEL ACCURACY VALIDATION
# Requires genuine holdout predictions with known actual traffic.
# =============================================================================

source("scripts/00_validation_config.R", local = TRUE)
source("scripts/00_validation_helpers.R", local = TRUE)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(lubridate)
})

message("Starting monthly model accuracy validation...")

# ---------------------------------------------------------------------------
# 1. Locate holdout prediction data
# ---------------------------------------------------------------------------

holdout_file <- Sys.getenv(
  "STAGE4_HOLDOUT_FILE",
  unset = file.path(
    getwd(),
    "data",
    "input",
    "stage4_holdout_predictions.csv"
  )
)

if (!file.exists(holdout_file)) {
  stop(
    paste0(
      "Genuine holdout prediction file not found: ",
      holdout_file,
      "\nExpected columns: ssc_store_number, trans_date, ",
      "actual_traffic, predicted_traffic, banner.\n",
      "Do not calculate model accuracy using imputed production rows."
    )
  )
}

# ---------------------------------------------------------------------------
# 2. Read and validate data
# ---------------------------------------------------------------------------

holdout <- read_csv(holdout_file, show_col_types = FALSE)

# Support banner or brand as the brand column
if (!"brand" %in% names(holdout) && "banner" %in% names(holdout)) {
  holdout <- holdout %>% rename(brand = banner)
}

required_columns <- c(
  "brand",
  "ssc_store_number",
  "trans_date",
  "actual_traffic",
  "predicted_traffic"
)

missing_columns <- setdiff(required_columns, names(holdout))

if (length(missing_columns) > 0) {
  stop(
    paste(
      "Missing required holdout columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

holdout <- holdout %>%
  mutate(
    brand = as.character(brand),
    ssc_store_number = as.character(ssc_store_number),
    trans_date = as.Date(trans_date),
    actual_traffic = as.numeric(actual_traffic),
    predicted_traffic = as.numeric(predicted_traffic),
    month = floor_date(trans_date, "month")
  ) %>%
  filter(
    !is.na(brand),
    !is.na(ssc_store_number),
    !is.na(trans_date),
    is.finite(actual_traffic),
    is.finite(predicted_traffic)
  )

if (nrow(holdout) == 0) {
  stop("No valid holdout observations remain after data cleaning.")
}

# Prevent duplicate store-day observations from distorting metrics.
duplicates <- holdout %>%
  count(brand, ssc_store_number, trans_date) %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  stop(
    paste(
      "Duplicate brand/store/date observations found:",
      nrow(duplicates),
      "Resolve duplicates before calculating accuracy."
    )
  )
}

# ---------------------------------------------------------------------------
# 3. Calculate monthly accuracy metrics
# ---------------------------------------------------------------------------

accuracy_report <- holdout %>%
  mutate(
    error = predicted_traffic - actual_traffic,
    absolute_error = abs(error),
    squared_error = error^2
  ) %>%
  group_by(brand, month) %>%
  summarise(
    stores_tested = n_distinct(ssc_store_number),
    store_days_tested = n_distinct(
      paste(ssc_store_number, trans_date)
    ),

    actual_traffic = sum(actual_traffic, na.rm = TRUE),
    predicted_traffic = sum(predicted_traffic, na.rm = TRUE),

    mae = mean(absolute_error, na.rm = TRUE),
    rmse = sqrt(mean(squared_error, na.rm = TRUE)),

    wape_pct = ifelse(
      sum(abs(actual_traffic), na.rm = TRUE) > 0,
      sum(absolute_error, na.rm = TRUE) /
        sum(abs(actual_traffic), na.rm = TRUE) * 100,
      NA_real_
    ),

    over_under_predict_pct = ifelse(
      sum(actual_traffic, na.rm = TRUE) != 0,
      (
        sum(predicted_traffic, na.rm = TRUE) -
          sum(actual_traffic, na.rm = TRUE)
      ) /
        sum(actual_traffic, na.rm = TRUE) * 100,
      NA_real_
    ),

    .groups = "drop"
  ) %>%
  arrange(month, brand) %>%
  select(
    brand,
    month,
    stores_tested,
    store_days_tested,
    actual_traffic,
    predicted_traffic,
    mae,
    rmse,
    wape_pct,
    over_under_predict_pct
  )

# ---------------------------------------------------------------------------
# 4. Save report
# ---------------------------------------------------------------------------

dir.create("reports", showWarnings = FALSE, recursive = TRUE)

output_file <- file.path(
  "reports",
  "stage4_monthly_model_accuracy.csv"
)

write_csv(accuracy_report, output_file)

message("Monthly model accuracy report created: ", output_file)
message("Holdout observations evaluated: ", nrow(holdout))
message("Brand-month combinations: ", nrow(accuracy_report))

print(accuracy_report)

message("Monthly model accuracy validation completed.")
EOF








wc -l scripts/04_model_accuracy.R

ls -lh data/input/stage4_holdout_predictions.csv

conda run -n R Rscript scripts/04_model_accuracy.R
