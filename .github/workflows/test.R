# =============================================================================
# WEEKLY VALIDATION
# STAGE 3 BUSINESS-READY VALIDATION
# AWS SAGEMAKER
# =============================================================================

options(warn = 1, stringsAsFactors = FALSE)

WEEKLY_VALIDATION_VERSION <- "WEEKLY_VALIDATION_V7"

required_packages <- c("data.table", "jsonlite")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
]
if (length(missing_packages) > 0L) {
  stop(
    paste0("Required R package(s) are not installed: ", paste(missing_packages, collapse = ", ")),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

# =============================================================================
# CONFIGURATION
# =============================================================================

configuration_file <- Sys.getenv(
  "STAGE3_CONFIGURATION_FILE",
  unset = "00_packages_and_configuration_for_validations.R"
)
if (!file.exists(configuration_file)) {
  stop(paste0("Weekly validation configuration file was not found:\n", configuration_file), call. = FALSE)
}
source(configuration_file, local = TRUE)

message("")
message("========================================")
message("WEEKLY VALIDATION STARTED")
message("VERSION: ", WEEKLY_VALIDATION_VERSION)
message("========================================")

PASS_STORE_COVERAGE <- 0.95
FAIL_STORE_COVERAGE <- 0.90
MAX_PREDICTED_SHARE <- 0.20
EXTREME_TRAFFIC_LIMIT <- 2000

allowed_statuses <- c("complete", "complete_zero", "missing", "imputed", "predicted")
required_business_brands <- c("KAY", "ZALES", "JARED", "BANTER BY PIERCING PAGODA")
brand_map <- c(
  "K" = "KAY", "KAY" = "KAY",
  "Z" = "ZALES", "ZALES" = "ZALES",
  "J" = "JARED", "JARED" = "JARED",
  "P" = "PAGODA", "PAGODA" = "PAGODA",
  "B" = "BANTER", "BANTER" = "BANTER"
)

# =============================================================================
# HELPERS
# =============================================================================

validate_columns <- function(data, required_columns, object_name) {
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      paste0(object_name, " is missing required column(s): ", paste(missing_columns, collapse = ", ")),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

standardize_date <- function(values, column_name = "date") {
  if (inherits(values, "IDate")) return(values)
  if (inherits(values, "Date")) return(as.IDate(values))
  original_values <- trimws(as.character(values))
  original_values[original_values %in% c("", "NA", "N/A", "NULL", "null", "None", "NONE")] <- NA_character_
  parsed_values <- suppressWarnings(as.IDate(substr(original_values, 1L, 10L), format = "%Y-%m-%d"))
  invalid_values <- unique(original_values[!is.na(original_values) & is.na(parsed_values)])
  if (length(invalid_values) > 0L) {
    stop(
      paste0("Invalid date value(s) in ", column_name, ": ", paste(head(invalid_values, 20L), collapse = ", ")),
      call. = FALSE
    )
  }
  parsed_values
}

standardize_brand <- function(values) {
  values <- toupper(trimws(as.character(values)))
  mapped_values <- unname(brand_map[values])
  fifelse(!is.na(mapped_values), mapped_values, values)
}

business_brand <- function(source_brand, store_number = NA_character_) {
  source_brand <- toupper(trimws(as.character(source_brand)))
  store_number <- trimws(as.character(store_number))
  fcase(
    source_brand %in% c("PAGODA", "BANTER"), "BANTER BY PIERCING PAGODA",
    is.na(source_brand) | source_brand == "", paste0("UNMAPPED - ", store_number),
    default = source_brand
  )
}

status_from_vector <- function(status_values) {
  status_values <- toupper(trimws(as.character(status_values)))
  if (any(status_values == "FAIL", na.rm = TRUE)) return("FAIL")
  if (any(status_values == "REVIEW", na.rm = TRUE)) return("REVIEW")
  "PASS"
}

format_percent_value <- function(value) {
  if (length(value) == 0L || is.na(value) || !is.finite(value)) return("UNAVAILABLE")
  paste0(format(round(value, 2), nsmall = 2, trim = TRUE), "%")
}

write_rds_safely <- function(object, output_path) {
  temporary_path <- paste0(output_path, ".tmp")
  if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE)
  saveRDS(object, temporary_path, compress = TRUE)
  if (!file.exists(temporary_path) || is.na(file.info(temporary_path)$size) || file.info(temporary_path)$size <= 0) {
    stop(paste0("Failed to create temporary RDS output:\n", temporary_path), call. = FALSE)
  }
  if (file.exists(output_path)) unlink(output_path, force = TRUE)
  if (!file.rename(temporary_path, output_path)) {
    stop(paste0("Failed to create final RDS output:\n", output_path), call. = FALSE)
  }
}

write_csv_safely <- function(data, output_path) {
  temporary_path <- paste0(output_path, ".tmp")
  if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE)
  fwrite(data, temporary_path)
  if (!file.exists(temporary_path) || is.na(file.info(temporary_path)$size) || file.info(temporary_path)$size <= 0) {
    stop(paste0("Failed to create temporary CSV output:\n", temporary_path), call. = FALSE)
  }
  if (file.exists(output_path)) unlink(output_path, force = TRUE)
  if (!file.rename(temporary_path, output_path)) {
    stop(paste0("Failed to create final CSV output:\n", output_path), call. = FALSE)
  }
}

write_json_safely <- function(object, output_path) {
  temporary_path <- paste0(output_path, ".tmp")
  if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE)
  jsonlite::write_json(object, temporary_path, pretty = TRUE, auto_unbox = TRUE, na = "null")
  if (!file.exists(temporary_path) || is.na(file.info(temporary_path)$size) || file.info(temporary_path)$size <= 0) {
    stop(paste0("Failed to create temporary JSON output:\n", temporary_path), call. = FALSE)
  }
  if (file.exists(output_path)) unlink(output_path, force = TRUE)
  if (!file.rename(temporary_path, output_path)) {
    stop(paste0("Failed to create final JSON output:\n", output_path), call. = FALSE)
  }
}

# =============================================================================
# FILES
# =============================================================================

required_configuration_variables <- c("rds_dir", "validation_dir", "stage3_output_file")
missing_configuration_variables <- required_configuration_variables[
  !vapply(required_configuration_variables, exists, logical(1), inherits = TRUE)
]
if (length(missing_configuration_variables) > 0L) {
  stop(
    paste0("Missing weekly validation configuration variable(s): ", paste(missing_configuration_variables, collapse = ", ")),
    call. = FALSE
  )
}

dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)

calendar_file <- file.path(rds_dir, "time_dimension_tbl.rds")
traffic_locations_file <- file.path(rds_dir, "traff_locs_tbl.rds")
daily_validation_file <- file.path(validation_dir, "daily_validation_result.rds")

required_files <- c(stage3_output_file, calendar_file, traffic_locations_file, daily_validation_file)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0L) {
  stop(paste0("Weekly validation input file(s) are missing:\n", paste(missing_files, collapse = "\n")), call. = FALSE)
}

weekly_validation_result_file <- file.path(validation_dir, "weekly_validation_result.rds")
weekly_validation_status_file <- file.path(validation_dir, "weekly_validation_status.json")
weekly_date_completeness_file <- file.path(validation_dir, "weekly_date_completeness.csv")
weekly_brand_summary_file <- file.path(validation_dir, "weekly_brand_summary.csv")
weekly_brand_daily_file <- file.path(validation_dir, "weekly_brand_daily_status.csv")
weekly_daily_trend_file <- file.path(validation_dir, "weekly_daily_trend.csv")
weekly_missing_store_file <- file.path(validation_dir, "weekly_missing_store_detail.csv")
weekly_missing_final_store_file <- file.path(validation_dir, "weekly_missing_final_store_detail.csv")
weekly_output_quality_file <- file.path(validation_dir, "weekly_output_quality.csv")
weekly_daily_coverage_file <- file.path(validation_dir, "weekly_daily_coverage.csv")
weekly_checks_file <- file.path(validation_dir, "weekly_validation_checks.csv")
weekly_executive_file <- file.path(validation_dir, "weekly_validation_executive.csv")

# =============================================================================
# LOAD INPUTS
# =============================================================================

stage3 <- fread(stage3_output_file, showProgress = FALSE)
time_dimension_tbl <- as.data.table(readRDS(calendar_file))
traff_locs_tbl <- as.data.table(readRDS(traffic_locations_file))
daily_validation_result <- readRDS(daily_validation_file)

if (!is.list(daily_validation_result)) stop("Daily validation result is not a list.", call. = FALSE)

required_daily_objects <- c(
  "date_completeness", "brand_history", "missing_store_detail",
  "pipeline_status", "latest_publishable_date"
)
missing_daily_objects <- setdiff(required_daily_objects, names(daily_validation_result))
if (length(missing_daily_objects) > 0L) {
  stop(
    paste0("Daily validation result is missing object(s): ", paste(missing_daily_objects, collapse = ", ")),
    call. = FALSE
  )
}

raw_date_history <- as.data.table(daily_validation_result$date_completeness)
raw_brand_history <- as.data.table(daily_validation_result$brand_history)
raw_missing_store_detail <- as.data.table(daily_validation_result$missing_store_detail)

validate_columns(
  raw_brand_history,
  c(
    "trans_date", "Source", "Source_Brand", "Business_Brand", "Mapping_Status",
    "Expected_Stores", "Received_Stores", "Missing_Stores", "Coverage_Percent",
    "Raw_Traffic", "Date_Is_Mature", "Issue_Type", "Status", "Business_Answer"
  ),
  "Daily brand history"
)
validate_columns(
  raw_missing_store_detail,
  c(
    "trans_date", "Source", "Source_Brand", "Business_Brand", "ssc_store_number",
    "Date_Is_Mature", "Date_Coverage_Percent", "Issue_Type", "Status",
    "Business_Impact", "Required_Action"
  ),
  "Daily missing store detail"
)

validate_columns(
  stage3,
  c(
    "record", "ssc_store_number", "trans_date", "fiscal_year", "fiscal_week",
    "banner", "traffic_out", "complete_day_status"
  ),
  "Stage 3 output"
)
validate_columns(
  time_dimension_tbl,
  c("trans_date", "fiscal_year", "fiscal_week", "fiscal_day"),
  "Fiscal calendar"
)
validate_columns(
  traff_locs_tbl,
  c("ssc_store_number", "banner", "min_date", "store_open_date", "store_close_date"),
  "Traffic location table"
)

# =============================================================================
# STANDARDIZE INPUTS
# =============================================================================

stage3[, `:=`(
  record = suppressWarnings(as.integer(record)),
  ssc_store_number = trimws(as.character(ssc_store_number)),
  trans_date = standardize_date(trans_date, "stage3$trans_date"),
  fiscal_year = suppressWarnings(as.integer(fiscal_year)),
  fiscal_week = trimws(as.character(fiscal_week)),
  banner = toupper(trimws(as.character(banner))),
  traffic_out = suppressWarnings(as.numeric(traffic_out)),
  complete_day_status = tolower(trimws(as.character(complete_day_status)))
)]
stage3[, Source_Brand := standardize_brand(banner)]
stage3[, Business_Brand := business_brand(Source_Brand, ssc_store_number)]
stage3[, Mapping_Status := fifelse(grepl("^UNMAPPED - ", Business_Brand), "UNMAPPED", "MAPPED")]
stage3 <- stage3[
  !is.na(trans_date) & !is.na(ssc_store_number) & ssc_store_number != ""
]

# Location master is authoritative when Stage 3 banner is blank.
traff_locs_tbl[, `:=`(
  ssc_store_number = trimws(as.character(ssc_store_number)),
  Source_Brand = standardize_brand(banner),
  min_date = standardize_date(min_date, "traff_locs_tbl$min_date"),
  store_open_date = standardize_date(store_open_date, "traff_locs_tbl$store_open_date"),
  store_close_date = standardize_date(store_close_date, "traff_locs_tbl$store_close_date")
)]
traff_locs_tbl[, Source := fcase(
  startsWith(ssc_store_number, "D."), "D.",
  startsWith(ssc_store_number, "A."), "A.",
  default = "UNKNOWN"
)]
traff_locs_tbl[, Business_Brand := business_brand(Source_Brand, ssc_store_number)]
traff_locs_tbl[, Mapping_Status := fifelse(grepl("^UNMAPPED - ", Business_Brand), "UNMAPPED", "MAPPED")]
traff_locs_tbl <- traff_locs_tbl[
  !is.na(ssc_store_number) & ssc_store_number != "" & Source != "UNKNOWN"
]
if (traff_locs_tbl[, anyDuplicated(ssc_store_number)] > 0L) {
  stop("Traffic location table contains duplicate store keys.", call. = FALSE)
}

stage3[
  traff_locs_tbl[, .(
    ssc_store_number,
    Location_Source_Brand = Source_Brand,
    Location_Business_Brand = Business_Brand,
    Location_Mapping_Status = Mapping_Status
  )],
  on = "ssc_store_number",
  `:=`(
    Source_Brand = fifelse(
      !is.na(i.Location_Source_Brand) & i.Location_Source_Brand != "",
      i.Location_Source_Brand,
      Source_Brand
    ),
    Business_Brand = fifelse(
      !is.na(i.Location_Business_Brand) & i.Location_Business_Brand != "",
      i.Location_Business_Brand,
      Business_Brand
    ),
    Mapping_Status = fifelse(
      !is.na(i.Location_Mapping_Status),
      i.Location_Mapping_Status,
      Mapping_Status
    )
  )
]

time_dimension_tbl[, `:=`(
  trans_date = standardize_date(trans_date, "time_dimension_tbl$trans_date"),
  fiscal_year = suppressWarnings(as.integer(fiscal_year)),
  fiscal_week = trimws(as.character(fiscal_week)),
  fiscal_day = trimws(as.character(fiscal_day))
)]
time_dimension_tbl <- unique(
  time_dimension_tbl[!is.na(trans_date), .(trans_date, fiscal_year, fiscal_week, fiscal_day)],
  by = "trans_date"
)

raw_date_history[, trans_date := standardize_date(trans_date, "daily date history")]
raw_brand_history[, `:=`(
  trans_date = standardize_date(trans_date, "daily brand history"),
  Source = trimws(as.character(Source)),
  Source_Brand = standardize_brand(Source_Brand),
  Business_Brand = toupper(trimws(as.character(Business_Brand))),
  Mapping_Status = toupper(trimws(as.character(Mapping_Status))),
  Issue_Type = toupper(trimws(as.character(Issue_Type))),
  Status = toupper(trimws(as.character(Status)))
)]
raw_missing_store_detail[, `:=`(
  trans_date = standardize_date(trans_date, "daily missing store detail"),
  Source = trimws(as.character(Source)),
  Source_Brand = standardize_brand(Source_Brand),
  Business_Brand = toupper(trimws(as.character(Business_Brand))),
  ssc_store_number = trimws(as.character(ssc_store_number)),
  Issue_Type = toupper(trimws(as.character(Issue_Type))),
  Status = toupper(trimws(as.character(Status)))
)]

# =============================================================================
# REPORT PERIOD
# =============================================================================

report_date <- as.IDate(as.character(daily_validation_result$latest_publishable_date))
if (length(report_date) != 1L || is.na(report_date)) {
  stop("Daily validation did not provide a valid latest publishable date.", call. = FALSE)
}

report_period <- unique(
  time_dimension_tbl[trans_date == report_date, .(fiscal_year, fiscal_week)]
)
if (nrow(report_period) != 1L) stop("Could not identify one fiscal week.", call. = FALSE)

REPORT_FY <- report_period$fiscal_year[[1L]]
REPORT_WEEK <- report_period$fiscal_week[[1L]]
full_week_calendar <- unique(
  time_dimension_tbl[
    fiscal_year == REPORT_FY & fiscal_week == REPORT_WEEK & !is.na(trans_date),
    .(trans_date, fiscal_day)
  ],
  by = "trans_date"
)
setorder(full_week_calendar, trans_date)

WEEK_START <- min(full_week_calendar$trans_date)
WEEK_END <- max(full_week_calendar$trans_date)
WEEK_THROUGH <- min(report_date, WEEK_END)
week_end_reached <- report_date >= WEEK_END
expected_report_dates <- full_week_calendar[trans_date <= WEEK_THROUGH]

week_data <- stage3[
  fiscal_year == REPORT_FY & fiscal_week == REPORT_WEEK &
    trans_date >= WEEK_START & trans_date <= WEEK_THROUGH
]
if (nrow(week_data) == 0L) stop("No Stage 3 rows were found for the selected fiscal week.", call. = FALSE)

raw_week_date_coverage <- raw_date_history[
  trans_date >= WEEK_START & trans_date <= WEEK_THROUGH
]
raw_week_brand_coverage <- raw_brand_history[
  trans_date >= WEEK_START & trans_date <= WEEK_THROUGH
]
raw_week_missing_stores <- raw_missing_store_detail[
  trans_date >= WEEK_START & trans_date <= WEEK_THROUGH & Date_Is_Mature == TRUE
]

# =============================================================================
# EXPECTED STORE-DAYS AND COVERAGE
# =============================================================================

calendar_dates <- copy(expected_report_dates[, .(trans_date)])
calendar_dates[, Cross_Join_Key := 1L]
expected_location_base <- traff_locs_tbl[, .(
  ssc_store_number,
  Source,
  Source_Brand,
  Business_Brand,
  Mapping_Status,
  min_date,
  store_open_date,
  store_close_date,
  Cross_Join_Key = 1L
)]
expected_store_days <- merge(
  expected_location_base,
  calendar_dates,
  by = "Cross_Join_Key",
  allow.cartesian = TRUE
)
expected_store_days[, Cross_Join_Key := NULL]
expected_store_days <- expected_store_days[
  !is.na(min_date) & min_date <= trans_date &
    (is.na(store_open_date) | store_open_date <= trans_date) &
    (is.na(store_close_date) | store_close_date >= trans_date)
]
expected_store_days <- unique(
  expected_store_days[, .(
    trans_date,
    ssc_store_number,
    Source,
    Source_Brand,
    Business_Brand,
    Mapping_Status
  )],
  by = c("trans_date", "ssc_store_number")
)

final_store_days <- unique(
  week_data[, .(trans_date, ssc_store_number)],
  by = c("trans_date", "ssc_store_number")
)
final_expected_store_days <- merge(
  expected_store_days,
  final_store_days,
  by = c("trans_date", "ssc_store_number"),
  all = FALSE
)
missing_final_store_days <- expected_store_days[
  !final_store_days,
  on = c("trans_date", "ssc_store_number")
]

raw_expected_store_days <- sum(raw_week_date_coverage$Expected_Stores, na.rm = TRUE)
raw_received_store_days <- sum(raw_week_date_coverage$Received_Stores, na.rm = TRUE)
raw_missing_store_days <- max(raw_expected_store_days - raw_received_store_days, 0L)
raw_store_day_coverage_percent <- if (raw_expected_store_days > 0L) {
  round(100 * raw_received_store_days / raw_expected_store_days, 2)
} else {
  NA_real_
}

final_expected_store_day_count <- nrow(expected_store_days)
final_received_store_day_count <- nrow(final_expected_store_days)
final_missing_store_day_count <- nrow(missing_final_store_days)
final_store_day_coverage_percent <- if (final_expected_store_day_count > 0L) {
  round(100 * final_received_store_day_count / final_expected_store_day_count, 2)
} else {
  NA_real_
}

# =============================================================================
# DATE COMPLETENESS AND DAILY TREND
# =============================================================================

received_date_summary <- week_data[, .(
  Final_Rows = .N,
  Final_Stores = uniqueN(ssc_store_number),
  Actual_Rows = sum(complete_day_status == "complete", na.rm = TRUE),
  Predicted_Rows = sum(complete_day_status %in% c("missing", "imputed", "predicted"), na.rm = TRUE),
  Complete_Zero_Rows = sum(complete_day_status == "complete_zero", na.rm = TRUE),
  Actual_Traffic = round(sum(traffic_out[complete_day_status == "complete"], na.rm = TRUE), 0),
  Predicted_Traffic = round(sum(traffic_out[complete_day_status %in% c("missing", "imputed", "predicted")], na.rm = TRUE), 0),
  Final_Traffic = round(sum(traffic_out, na.rm = TRUE), 0)
), by = trans_date]

weekly_date_completeness <- merge(
  expected_report_dates,
  received_date_summary,
  by = "trans_date",
  all.x = TRUE,
  sort = TRUE
)
weekly_date_completeness[is.na(Final_Rows), `:=`(
  Final_Rows = 0L,
  Final_Stores = 0L,
  Actual_Rows = 0L,
  Predicted_Rows = 0L,
  Complete_Zero_Rows = 0L,
  Actual_Traffic = 0,
  Predicted_Traffic = 0,
  Final_Traffic = 0
)]
weekly_date_completeness[, Predicted_Share_Percent := fifelse(
  Final_Rows > 0L,
  round(100 * Predicted_Rows / Final_Rows, 2),
  NA_real_
)]
weekly_date_completeness[, Status := fifelse(Final_Rows > 0L, "PASS", "FAIL")]

weekly_daily_coverage <- raw_week_date_coverage[, .(
  Business_Date = as.Date(trans_date),
  Fiscal_Day = expected_report_dates[match(trans_date, expected_report_dates$trans_date), fiscal_day],
  Expected_Stores,
  Received_Stores,
  Missing_Stores,
  Coverage_Percent = round(Coverage_Percent, 2),
  Status
)]
setorder(weekly_daily_coverage, Business_Date)

weekly_daily_trend <- merge(
  weekly_date_completeness[, .(
    Business_Date = as.Date(trans_date),
    Fiscal_Day = fiscal_day,
    Actual_Rows,
    Predicted_Rows,
    Complete_Zero_Rows,
    Actual_Traffic,
    Predicted_Traffic,
    Final_Traffic,
    Predicted_Share_Percent,
    Output_Status = Status
  )],
  weekly_daily_coverage[, .(
    Business_Date,
    Expected_Stores,
    Stores_Received = Received_Stores,
    Missing_Stores,
    Coverage_Percent,
    Source_Status = Status
  )],
  by = "Business_Date",
  all.x = TRUE
)
setorder(weekly_daily_trend, Business_Date)

# =============================================================================
# WEEKLY BRAND SUMMARY
# =============================================================================

summarize_weekly_traffic <- function(data) {
  actual_flag <- data$complete_day_status == "complete"
  predicted_flag <- data$complete_day_status %in% c("missing", "imputed", "predicted")
  zero_flag <- data$complete_day_status == "complete_zero"
  actual_traffic <- sum(data$traffic_out[actual_flag], na.rm = TRUE)
  predicted_traffic <- sum(data$traffic_out[predicted_flag], na.rm = TRUE)
  final_traffic <- sum(data$traffic_out, na.rm = TRUE)

  data.table(
    Stores = uniqueN(data$ssc_store_number),
    Store_Days = nrow(data),
    Actual_Rows = sum(actual_flag, na.rm = TRUE),
    Predicted_Rows = sum(predicted_flag, na.rm = TRUE),
    Complete_Zero_Rows = sum(zero_flag, na.rm = TRUE),
    Actual_Traffic = round(actual_traffic, 0),
    Predicted_Traffic = round(predicted_traffic, 0),
    Final_Traffic = round(final_traffic, 0),
    Reconciliation_Gap = round(final_traffic - actual_traffic - predicted_traffic, 0),
    Predicted_Share_Percent = if (nrow(data) > 0L) {
      round(100 * sum(predicted_flag, na.rm = TRUE) / nrow(data), 2)
    } else {
      NA_real_
    }
  )
}

weekly_by_brand <- week_data[, summarize_weekly_traffic(.SD), by = .(
  Business_Brand,
  Mapping_Status
)]

# Distinct store counts for the selected week.
expected_stores_by_brand <- expected_store_days[, .(
  Total_Stores = uniqueN(ssc_store_number)
), by = .(Business_Brand, Mapping_Status)]

received_stores_by_brand <- final_expected_store_days[, .(
  Received_Stores = uniqueN(ssc_store_number)
), by = .(Business_Brand, Mapping_Status)]

coverage_by_brand <- raw_week_brand_coverage[, .(
  Expected_Store_Days = sum(Expected_Stores, na.rm = TRUE),
  Received_Store_Days = sum(Received_Stores, na.rm = TRUE),
  Missing_Store_Days = sum(Missing_Stores, na.rm = TRUE),
  Coverage_Percent = if (sum(Expected_Stores, na.rm = TRUE) > 0L) {
    round(100 * sum(Received_Stores, na.rm = TRUE) / sum(Expected_Stores, na.rm = TRUE), 2)
  } else {
    NA_real_
  },
  Source_Status = status_from_vector(Status)
), by = .(Business_Brand, Mapping_Status)]

weekly_summary <- merge(
  weekly_by_brand,
  coverage_by_brand,
  by = c("Business_Brand", "Mapping_Status"),
  all.x = TRUE
)

weekly_summary <- merge(
  weekly_summary,
  expected_stores_by_brand,
  by = c("Business_Brand", "Mapping_Status"),
  all.x = TRUE
)

weekly_summary <- merge(
  weekly_summary,
  received_stores_by_brand,
  by = c("Business_Brand", "Mapping_Status"),
  all.x = TRUE
)

weekly_summary[, `:=`(
  Total_Stores = fifelse(is.na(Total_Stores), 0L, as.integer(Total_Stores)),
  Received_Stores = fifelse(is.na(Received_Stores), 0L, as.integer(Received_Stores))
)]

weekly_summary[, Status := fifelse(
  Mapping_Status == "UNMAPPED",
  "REVIEW",
  fifelse(Source_Status == "FAIL", "FAIL", fifelse(Source_Status == "REVIEW", "REVIEW", "PASS"))
)]
weekly_summary[, Business_Note := fifelse(
  Mapping_Status == "UNMAPPED",
  paste0(Business_Brand, " has weekly traffic but lacks an enterprise business classification."),
  fifelse(
    Business_Brand == "BANTER BY PIERCING PAGODA",
    "The Stage 3 source stores this population under the legacy PAGODA banner value.",
    "Weekly source coverage and final traffic were evaluated."
  )
)]

all_brands <- summarize_weekly_traffic(week_data)
all_business_status <- if (any(weekly_summary$Status == "FAIL", na.rm = TRUE)) {
  "FAIL"
} else if (any(weekly_summary$Status == "REVIEW", na.rm = TRUE)) {
  "REVIEW"
} else {
  "PASS"
}
all_brands[, `:=`(
  Business_Brand = "ALL BRANDS",
  Mapping_Status = "MAPPED",
  Total_Stores = uniqueN(expected_store_days$ssc_store_number),
  Received_Stores = uniqueN(final_expected_store_days$ssc_store_number),
  Expected_Store_Days = raw_expected_store_days,
  Received_Store_Days = raw_received_store_days,
  Missing_Store_Days = raw_missing_store_days,
  Coverage_Percent = raw_store_day_coverage_percent,
  Source_Status = ifelse(
    is.na(raw_store_day_coverage_percent),
    "FAIL",
    ifelse(
      raw_store_day_coverage_percent < FAIL_STORE_COVERAGE * 100,
      "FAIL",
      ifelse(raw_store_day_coverage_percent < PASS_STORE_COVERAGE * 100, "REVIEW", "PASS")
    )
  ),
  Status = all_business_status,
  Business_Note = "Combined weekly traffic across all evaluated business populations."
)]
setcolorder(all_brands, names(weekly_summary))
weekly_summary <- rbindlist(list(all_brands, weekly_summary), use.names = TRUE, fill = TRUE)

weekly_summary[, `:=`(
  Fiscal_Year = REPORT_FY,
  Fiscal_Week = REPORT_WEEK,
  Week_Start = WEEK_START,
  Week_Through = WEEK_THROUGH,
  Official_Week_End = WEEK_END
)]

brand_order <- c(
  "ALL BRANDS", "KAY", "ZALES", "JARED", "BANTER BY PIERCING PAGODA"
)
weekly_summary[, Brand_Order := match(Business_Brand, brand_order)]
weekly_summary[is.na(Brand_Order), Brand_Order := length(brand_order) + 1L]
setorder(weekly_summary, Brand_Order, Business_Brand)
weekly_summary[, Brand_Order := NULL]

setcolorder(weekly_summary, c(
  "Fiscal_Year", "Fiscal_Week", "Week_Start", "Week_Through", "Official_Week_End",
  "Business_Brand", "Mapping_Status", "Stores", "Store_Days",
  "Total_Stores", "Received_Stores",
  "Expected_Store_Days", "Received_Store_Days", "Missing_Store_Days",
  "Coverage_Percent", "Actual_Rows", "Predicted_Rows", "Complete_Zero_Rows",
  "Actual_Traffic", "Predicted_Traffic", "Final_Traffic", "Reconciliation_Gap",
  "Predicted_Share_Percent", "Status", "Business_Note"
))

# Business-facing daily brand status. No artificial BANTER row is created.
brand_daily_status <- raw_week_brand_coverage[, .(
  Business_Date = as.Date(trans_date),
  Fiscal_Day = expected_report_dates[match(trans_date, expected_report_dates$trans_date), fiscal_day],
  Source,
  Source_Brand,
  Business_Brand,
  Mapping_Status,
  Expected_Stores,
  Received_Stores,
  Missing_Stores,
  Coverage_Percent = round(Coverage_Percent, 2),
  Raw_Traffic = round(Raw_Traffic, 0),
  Status,
  Business_Answer
)]
setorder(brand_daily_status, Business_Date, Business_Brand, Source)

weekly_missing_store_detail <- copy(raw_week_missing_stores)
if (nrow(weekly_missing_store_detail) > 0L) {
  setorder(weekly_missing_store_detail, trans_date, Business_Brand, ssc_store_number)
}

# =============================================================================
# QUALITY CHECKS AND STATUS
# =============================================================================

duplicate_store_dates <- week_data[, .N, by = .(ssc_store_number, trans_date)][N > 1L]
duplicate_records <- week_data[, .N, by = record][N > 1L]
missing_traffic_rows <- week_data[is.na(traffic_out) | !is.finite(traffic_out)]
negative_traffic_rows <- week_data[traffic_out < 0]
unknown_status_rows <- week_data[is.na(complete_day_status) | !complete_day_status %in% allowed_statuses]
unresolved_prediction_rows <- week_data[
  complete_day_status %in% c("missing", "imputed", "predicted") &
    (is.na(traffic_out) | !is.finite(traffic_out))
]
extreme_traffic_rows <- week_data[traffic_out > EXTREME_TRAFFIC_LIMIT]

missing_week_dates <- weekly_date_completeness[Status == "FAIL"]
entire_date_failure_count <- raw_week_date_coverage[
  Issue_Type %in% c("ENTIRE_DATE_MISSING", "SYSTEMIC_INGESTION_FAILURE"), .N
]
entire_brand_failure_count <- raw_week_brand_coverage[
  Issue_Type %in% c("ENTIRE_BRAND_MISSING", "BRAND_COVERAGE_FAILURE"), .N
]
isolated_store_exception_count <- uniqueN(
  raw_week_missing_stores[Issue_Type == "INDIVIDUAL_STORE_MISSING", ssc_store_number]
)
configured_business_brands <- sort(unique(
  raw_week_brand_coverage[Mapping_Status == "MAPPED", Business_Brand]
))
missing_required_brands <- setdiff(required_business_brands, configured_business_brands)
unmapped_stores <- sort(unique(
  weekly_summary[Mapping_Status == "UNMAPPED", Business_Brand]
))

predicted_rows_total <- sum(
  week_data$complete_day_status %in% c("missing", "imputed", "predicted"),
  na.rm = TRUE
)
predicted_share <- predicted_rows_total / nrow(week_data)

date_status <- if (nrow(missing_week_dates) > 0L) "FAIL" else "PASS"
raw_coverage_status <- if (is.na(raw_store_day_coverage_percent)) {
  "FAIL"
} else if (raw_store_day_coverage_percent < FAIL_STORE_COVERAGE * 100) {
  "FAIL"
} else if (raw_store_day_coverage_percent < PASS_STORE_COVERAGE * 100) {
  "REVIEW"
} else {
  "PASS"
}
final_coverage_status <- if (
  is.na(final_store_day_coverage_percent) ||
    final_store_day_coverage_percent < PASS_STORE_COVERAGE * 100
) {
  "FAIL"
} else {
  "PASS"
}
source_failure_status <- if (
  entire_date_failure_count > 0L || entire_brand_failure_count > 0L
) {
  "FAIL"
} else if (
  raw_coverage_status == "REVIEW" ||
    isolated_store_exception_count > 0L ||
    length(missing_required_brands) > 0L
) {
  "REVIEW"
} else {
  "PASS"
}
output_quality_status <- if (
  nrow(duplicate_store_dates) > 0L ||
    nrow(duplicate_records) > 0L ||
    nrow(missing_traffic_rows) > 0L ||
    nrow(negative_traffic_rows) > 0L ||
    nrow(unknown_status_rows) > 0L ||
    nrow(unresolved_prediction_rows) > 0L ||
    nrow(missing_final_store_days) > 0L
) {
  "FAIL"
} else if (nrow(extreme_traffic_rows) > 0L) {
  "REVIEW"
} else {
  "PASS"
}
prediction_share_status <- if (is.na(predicted_share)) {
  "FAIL"
} else if (predicted_share > MAX_PREDICTED_SHARE) {
  "REVIEW"
} else {
  "PASS"
}

checks <- data.table(
  Validation_Check = c(
    "Expected fiscal dates present",
    "Raw counter store-day coverage",
    "Final Stage 3 store-day coverage",
    "Date or brand source failures",
    "Persistent store exceptions",
    "Required business population",
    "Unmapped stores",
    "Pipeline output integrity",
    "Predicted traffic share",
    "Extreme traffic values"
  ),
  Status = c(
    date_status,
    raw_coverage_status,
    final_coverage_status,
    source_failure_status,
    ifelse(isolated_store_exception_count > 0L, "REVIEW", "PASS"),
    ifelse(length(missing_required_brands) > 0L, "REVIEW", "PASS"),
    ifelse(length(unmapped_stores) > 0L, "REVIEW", "PASS"),
    output_quality_status,
    prediction_share_status,
    ifelse(nrow(extreme_traffic_rows) > 0L, "REVIEW", "PASS")
  ),
  Result = c(
    paste0(nrow(missing_week_dates), " expected fiscal date(s) are missing."),
    paste0(raw_received_store_days, " of ", raw_expected_store_days, " raw store-days were received; ", format_percent_value(raw_store_day_coverage_percent), " coverage."),
    paste0(final_received_store_day_count, " of ", final_expected_store_day_count, " expected store-days are present in final output; ", format_percent_value(final_store_day_coverage_percent), " coverage."),
    paste0(entire_date_failure_count, " date-level failure(s) and ", entire_brand_failure_count, " brand-level failure(s)."),
    paste0(isolated_store_exception_count, " persistent store exception(s)."),
    ifelse(length(missing_required_brands) == 0L, "All required business populations are represented.", paste0("Missing population(s): ", paste(missing_required_brands, collapse = ", "), ".")),
    ifelse(length(unmapped_stores) == 0L, "No unmapped stores found.", paste0("Unmapped population(s): ", paste(unmapped_stores, collapse = ", "), ".")),
    paste0("Duplicate store-dates: ", nrow(duplicate_store_dates), "; duplicate records: ", nrow(duplicate_records), "; missing traffic: ", nrow(missing_traffic_rows), "; negative traffic: ", nrow(negative_traffic_rows), "; unknown statuses: ", nrow(unknown_status_rows), "."),
    paste0(round(predicted_share * 100, 2), "% of weekly final rows were modeled."),
    paste0(nrow(extreme_traffic_rows), " row(s) exceeded ", EXTREME_TRAFFIC_LIMIT, " traffic.")
  ),
  Business_Meaning = c(
    "Confirms every fiscal date through the report date exists in Stage 3.",
    "Measures physical-counter completeness before modeling.",
    "Confirms expected store-days are represented in final Stage 3 output.",
    "Identifies broad source-feed outages by date or business population.",
    "Shows isolated stores that repeatedly did not report.",
    "Confirms each required business population exists.",
    "Shows stores with traffic but missing enterprise business classification.",
    "Checks duplicates, missing traffic, negative traffic, and unresolved model output.",
    "Shows weekly dependence on model-generated traffic.",
    "Flags unusually large traffic values for review."
  )
)

overall_status <- status_from_vector(checks$Status)
publish_recommendation <- if (overall_status == "PASS") {
  paste0("Weekly Stage 3 traffic is ready for business use through ", WEEK_THROUGH, ".")
} else if (overall_status == "REVIEW") {
  paste0("Weekly Stage 3 traffic is available through ", WEEK_THROUGH, ", but review the listed exceptions.")
} else {
  paste0("Do not use weekly Stage 3 traffic through ", WEEK_THROUGH, " until failed controls are resolved.")
}

total_actual_traffic <- round(sum(
  week_data$traffic_out[week_data$complete_day_status == "complete"],
  na.rm = TRUE
), 0)
total_predicted_traffic <- round(sum(
  week_data$traffic_out[
    week_data$complete_day_status %in% c("missing", "imputed", "predicted")
  ],
  na.rm = TRUE
), 0)
total_final_traffic <- round(sum(week_data$traffic_out, na.rm = TRUE), 0)

executive <- data.table(
  Metric = c(
    "Overall Status", "Recommended Action", "Fiscal Year", "Fiscal Week",
    "Week Start", "Week Through", "Official Week End", "Official Week Complete",
    "Expected Fiscal Dates", "Missing Fiscal Dates",
    "Raw Expected Store-Days", "Raw Received Store-Days", "Raw Store-Day Coverage",
    "Final Expected Store-Days", "Final Received Store-Days", "Final Store-Day Coverage",
    "Actual Counter Rows", "Model-Predicted Rows", "Complete-Zero Rows",
    "Predicted Row Share", "Actual Weekly Traffic", "Predicted Weekly Traffic",
    "Final Weekly Traffic", "Unmapped Stores", "Persistent Store Exceptions"
  ),
  Result = c(
    overall_status, publish_recommendation, as.character(REPORT_FY), as.character(REPORT_WEEK),
    as.character(WEEK_START), as.character(WEEK_THROUGH), as.character(WEEK_END), as.character(week_end_reached),
    as.character(nrow(expected_report_dates)), as.character(nrow(missing_week_dates)),
    as.character(raw_expected_store_days), as.character(raw_received_store_days), format_percent_value(raw_store_day_coverage_percent),
    as.character(final_expected_store_day_count), as.character(final_received_store_day_count), format_percent_value(final_store_day_coverage_percent),
    as.character(sum(week_data$complete_day_status == "complete", na.rm = TRUE)),
    as.character(predicted_rows_total),
    as.character(sum(week_data$complete_day_status == "complete_zero", na.rm = TRUE)),
    paste0(round(predicted_share * 100, 2), "%"),
    format(total_actual_traffic, big.mark = ",", scientific = FALSE),
    format(total_predicted_traffic, big.mark = ",", scientific = FALSE),
    format(total_final_traffic, big.mark = ",", scientific = FALSE),
    ifelse(length(unmapped_stores) == 0L, "NONE", paste(unmapped_stores, collapse = ", ")),
    as.character(isolated_store_exception_count)
  )
)

output_quality <- data.table(
  Fiscal_Year = REPORT_FY,
  Fiscal_Week = REPORT_WEEK,
  Week_Start = WEEK_START,
  Week_Through = WEEK_THROUGH,
  Official_Week_End = WEEK_END,
  Official_Week_Complete = week_end_reached,
  Final_Rows = nrow(week_data),
  Unique_Stores = uniqueN(week_data$ssc_store_number),
  Raw_Expected_Store_Days = raw_expected_store_days,
  Raw_Received_Store_Days = raw_received_store_days,
  Raw_Missing_Store_Days = raw_missing_store_days,
  Raw_Store_Day_Coverage_Percent = raw_store_day_coverage_percent,
  Final_Expected_Store_Days = final_expected_store_day_count,
  Final_Received_Store_Days = final_received_store_day_count,
  Final_Missing_Store_Days = final_missing_store_day_count,
  Final_Store_Day_Coverage_Percent = final_store_day_coverage_percent,
  Duplicate_Store_Dates = nrow(duplicate_store_dates),
  Duplicate_Record_Identifiers = nrow(duplicate_records),
  Missing_Traffic_Rows = nrow(missing_traffic_rows),
  Negative_Traffic_Rows = nrow(negative_traffic_rows),
  Unknown_Status_Rows = nrow(unknown_status_rows),
  Unresolved_Prediction_Rows = nrow(unresolved_prediction_rows),
  Extreme_Traffic_Rows = nrow(extreme_traffic_rows),
  Predicted_Share_Percent = round(predicted_share * 100, 2),
  Actual_Weekly_Traffic = total_actual_traffic,
  Predicted_Weekly_Traffic = total_predicted_traffic,
  Total_Final_Weekly_Traffic = total_final_traffic,
  Status = output_quality_status
)

# =============================================================================
# RESULT AND OUTPUTS
# =============================================================================

result <- list(
  validation_version = WEEKLY_VALIDATION_VERSION,
  executive = executive,
  checks = checks,
  weekly_summary = weekly_summary,
  daily_trend = weekly_daily_trend,
  date_completeness = weekly_date_completeness,
  raw_date_coverage = raw_week_date_coverage,
  brand_daily_status = brand_daily_status,
  daily_coverage = weekly_daily_coverage,
  missing_store_detail = weekly_missing_store_detail,
  missing_final_store_days = missing_final_store_days,
  output_quality = output_quality,
  overall_status = overall_status,
  publish_recommendation = publish_recommendation,
  report_date = report_date,
  report_date_source = "DAILY VALIDATION LATEST COMPLETED PUBLISHABLE DATE",
  fiscal_year = REPORT_FY,
  fiscal_week = REPORT_WEEK,
  week_start = WEEK_START,
  week_through = WEEK_THROUGH,
  week_end = WEEK_END,
  week_end_reached = week_end_reached,
  raw_expected_store_days = raw_expected_store_days,
  raw_received_store_days = raw_received_store_days,
  raw_missing_store_days = raw_missing_store_days,
  raw_store_day_coverage_percent = raw_store_day_coverage_percent,
  final_expected_store_days = final_expected_store_day_count,
  final_received_store_days = final_received_store_day_count,
  final_missing_store_days = final_missing_store_day_count,
  final_store_day_coverage_percent = final_store_day_coverage_percent,
  missing_required_brands = missing_required_brands,
  unmapped_stores = unmapped_stores,
  isolated_store_exception_count = isolated_store_exception_count,
  brand_reporting_note = paste0(
    "Stage 3 source PAGODA is reported as Banter by Piercing Pagoda. ",
    "No artificial BANTER population is created."
  )
)

write_rds_safely(result, weekly_validation_result_file)
write_csv_safely(weekly_date_completeness, weekly_date_completeness_file)
write_csv_safely(weekly_summary, weekly_brand_summary_file)
write_csv_safely(brand_daily_status, weekly_brand_daily_file)
write_csv_safely(weekly_daily_trend, weekly_daily_trend_file)
write_csv_safely(weekly_missing_store_detail, weekly_missing_store_file)
write_csv_safely(missing_final_store_days, weekly_missing_final_store_file)
write_csv_safely(output_quality, weekly_output_quality_file)
write_csv_safely(weekly_daily_coverage, weekly_daily_coverage_file)
write_csv_safely(checks, weekly_checks_file)
write_csv_safely(executive, weekly_executive_file)

status_payload <- list(
  stage = "STAGE3",
  report_type = "WEEKLY",
  validation_version = WEEKLY_VALIDATION_VERSION,
  report_through_date = as.character(WEEK_THROUGH),
  fiscal_year = REPORT_FY,
  fiscal_week = as.character(REPORT_WEEK),
  week_start = as.character(WEEK_START),
  week_through = as.character(WEEK_THROUGH),
  official_week_end = as.character(WEEK_END),
  official_week_complete = week_end_reached,
  overall_status = overall_status,
  publish_recommendation = publish_recommendation,
  raw_expected_store_day_count = raw_expected_store_days,
  raw_received_store_day_count = raw_received_store_days,
  raw_store_day_coverage_percent = raw_store_day_coverage_percent,
  final_expected_store_day_count = final_expected_store_day_count,
  final_received_store_day_count = final_received_store_day_count,
  final_store_day_coverage_percent = final_store_day_coverage_percent,
  missing_required_brands = missing_required_brands,
  unmapped_stores = unmapped_stores,
  predicted_share_percent = round(predicted_share * 100, 2),
  actual_weekly_traffic = total_actual_traffic,
  predicted_weekly_traffic = total_predicted_traffic,
  total_final_weekly_traffic = total_final_traffic,
  failed_checks = checks[Status == "FAIL", Validation_Check],
  review_checks = checks[Status == "REVIEW", Validation_Check]
)
write_json_safely(status_payload, weekly_validation_status_file)

required_outputs <- c(
  weekly_validation_result_file,
  weekly_validation_status_file,
  weekly_date_completeness_file,
  weekly_brand_summary_file,
  weekly_brand_daily_file,
  weekly_daily_trend_file,
  weekly_missing_store_file,
  weekly_missing_final_store_file,
  weekly_output_quality_file,
  weekly_daily_coverage_file,
  weekly_checks_file,
  weekly_executive_file
)
missing_outputs <- required_outputs[!file.exists(required_outputs)]
if (length(missing_outputs) > 0L) {
  stop(paste0("Required weekly validation output(s) were not created:\n", paste(missing_outputs, collapse = "\n")), call. = FALSE)
}

message("")
message("========================================")
message("WEEKLY VALIDATION COMPLETE")
message("========================================")
message("Version: ", WEEKLY_VALIDATION_VERSION)
message("Fiscal period: FY", REPORT_FY, " week ", REPORT_WEEK)
message("Week start: ", WEEK_START)
message("Weekly report through: ", WEEK_THROUGH)
message("Official week end: ", WEEK_END)
message("Official week complete: ", week_end_reached)
message("Overall status: ", overall_status)
message("Raw store-day coverage: ", format_percent_value(raw_store_day_coverage_percent))
message("Final store-day coverage: ", format_percent_value(final_store_day_coverage_percent))
message("Actual weekly traffic: ", total_actual_traffic)
message("Predicted weekly traffic: ", total_predicted_traffic)
message("Final weekly traffic: ", total_final_traffic)
message("Business label for source PAGODA: BANTER BY PIERCING PAGODA")
message("Unmapped stores: ", ifelse(length(unmapped_stores) == 0L, "NONE", paste(unmapped_stores, collapse = ", ")))
message("Weekly validation result: ", weekly_validation_result_file)
message("Weekly validation JSON: ", weekly_validation_status_file)
print(checks)
message("WEEKLY VALIDATION MODULE COMPLETE")
