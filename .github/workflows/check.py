cd ~/SageMaker/stage4-notebooks/stage4_validations

cat > scripts/03_monthly_traffic.R <<'EOF'
# =============================================================================
# STAGE 4 - MONTHLY TRAFFIC VALIDATION
# =============================================================================

source("scripts/00_validation_config.R", local = TRUE)
source("scripts/00_validation_helpers.R", local = TRUE)

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(readr)
  library(stringr)
})

message("Starting monthly traffic validation...")

# Load Stage 4 data
base <- load_stage4_base()

# Locate the final imputed traffic dataset
find_traffic_data <- function(x) {
  if (is.data.frame(x) &&
      all(c("ssc_store_number", "trans_date", "traffic_out",
            "complete_day_status") %in% names(x))) {
    return(x)
  }

  if (is.list(x)) {
    for (item in x) {
      result <- find_traffic_data(item)
      if (!is.null(result)) return(result)
    }
  }

  NULL
}

traffic <- find_traffic_data(base)

if (is.null(traffic)) {
  stop("Could not locate the final Stage 4 traffic dataset.")
}

required_columns <- c(
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "complete_day_status",
  "banner"
)

missing_columns <- setdiff(required_columns, names(traffic))

if (length(missing_columns) > 0) {
  stop(paste("Missing columns:", paste(missing_columns, collapse = ", ")))
}

traffic <- traffic %>%
  mutate(
    trans_date = as.Date(trans_date),
    month = floor_date(trans_date, "month"),
    brand = as.character(banner),
    status = tolower(as.character(complete_day_status)),
    traffic_out = as.numeric(traffic_out)
  ) %>%
  filter(
    !is.na(trans_date),
    !is.na(brand),
    !is.na(ssc_store_number)
  )

if (nrow(traffic) == 0) {
  stop("No valid traffic records found.")
}

# Classify records
traffic <- traffic %>%
  mutate(
    is_predicted = str_detect(status, "imput|predict"),
    is_zero = str_detect(status, "zero")
  )

# Monthly summary
monthly_report <- traffic %>%
  group_by(brand, month) %>%
  summarise(
    total_stores = n_distinct(ssc_store_number),
    received_stores = n_distinct(ssc_store_number),

    total_store_days =
      total_stores * days_in_month(first(month)),

    actual_rows = sum(!is_predicted & !is_zero, na.rm = TRUE),
    predicted_rows = sum(is_predicted, na.rm = TRUE),
    complete_zero_rows = sum(is_zero, na.rm = TRUE),

    actual_traffic = sum(
      traffic_out[!is_predicted & !is_zero],
      na.rm = TRUE
    ),

    predicted_traffic = sum(
      traffic_out[is_predicted],
      na.rm = TRUE
    ),

    total_traffic = sum(traffic_out, na.rm = TRUE),

    average_traffic = ifelse(
      received_stores > 0,
      total_traffic / received_stores,
      NA_real_
    ),

    missing_store_days = pmax(
      total_store_days - n_distinct(
        paste(ssc_store_number, trans_date)
      ),
      0
    ),

    .groups = "drop"
  ) %>%
  select(
    brand,
    month,
    total_stores,
    received_stores,
    total_store_days,
    actual_rows,
    predicted_rows,
    complete_zero_rows,
    actual_traffic,
    predicted_traffic,
    total_traffic,
    average_traffic,
    missing_store_days
  ) %>%
  arrange(month, brand)

# Save report
dir.create("reports", showWarnings = FALSE, recursive = TRUE)

output_file <- file.path(
  "reports",
  "stage4_monthly_traffic_validation.csv"
)

write_csv(monthly_report, output_file)

message("Monthly traffic report created: ", output_file)
print(monthly_report)
message("Monthly traffic validation completed.")
EOF
