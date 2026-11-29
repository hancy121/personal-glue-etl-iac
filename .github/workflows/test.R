# =============================================================================
# MONTHLY FEATURE DRIFT
# STAGE 3 VALIDATION PIPELINE
# AWS SAGEMAKER
# =============================================================================

options(
  warn = 1,
  stringsAsFactors = FALSE
)


# =============================================================================
# REQUIRED PACKAGES
# =============================================================================

required_packages <- c(
  "data.table",
  "jsonlite"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )
]

if (length(missing_packages) > 0L) {
  stop(
    paste0(
      "Monthly feature drift cannot start because required R package(s) ",
      "are not installed: ",
      paste(
        missing_packages,
        collapse = ", "
      ),
      "."
    ),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})


# =============================================================================
# LOAD CONFIGURATION
# =============================================================================

configuration_file <- Sys.getenv(
  "STAGE3_CONFIGURATION_FILE",
  unset = "00_packages_and_configuration_for_validations.R"
)

if (!file.exists(configuration_file)) {
  stop(
    paste0(
      "Monthly feature-drift configuration file was not found:\n",
      normalizePath(
        configuration_file,
        winslash = "/",
        mustWork = FALSE
      )
    ),
    call. = FALSE
  )
}

source(
  configuration_file,
  local = TRUE
)

message("")
message("========================================")
message("MONTHLY FEATURE DRIFT STARTED")
message("========================================")

message(
  "Configuration file: ",
  normalizePath(
    configuration_file,
    winslash = "/",
    mustWork = FALSE
  )
)

message(
  "R version: ",
  R.version.string
)

message(
  "data.table version: ",
  as.character(
    packageVersion("data.table")
  )
)

message(
  "jsonlite version: ",
  as.character(
    packageVersion("jsonlite")
  )
)


# =============================================================================
# FEATURE-DRIFT SETTINGS
# =============================================================================

MIN_FINITE_VALUES <- 1L

CANDIDATE_FEATURES <- c(
  "sales",
  "transactions_cnt",
  "trans_ratio",
  "lag7_traff",
  "avg_traffic_date",
  "avg_traffic_dow"
)


# =============================================================================
# VALIDATE CONFIGURATION
# =============================================================================

required_configuration_variables <- c(
  "rds_dir",
  "validation_dir",
  "stage3_output_file"
)

missing_configuration_variables <-
  required_configuration_variables[
    !vapply(
      required_configuration_variables,
      exists,
      logical(1),
      inherits = TRUE
    )
  ]

if (length(missing_configuration_variables) > 0L) {
  stop(
    paste0(
      "Missing monthly feature-drift configuration variable(s): ",
      paste(
        missing_configuration_variables,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

dir.create(
  validation_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!dir.exists(validation_dir)) {
  stop(
    paste0(
      "Unable to create validation directory:\n",
      validation_dir
    ),
    call. = FALSE
  )
}


# =============================================================================
# INPUT FILES
# =============================================================================

STAGE3_FILE <- stage3_output_file

CALENDAR_FILE <- file.path(
  rds_dir,
  "time_dimension_tbl.rds"
)

DAILY_VALIDATION_RESULT_FILE <- file.path(
  validation_dir,
  "daily_validation_result.rds"
)

required_files <- c(
  STAGE3_FILE,
  CALENDAR_FILE,
  DAILY_VALIDATION_RESULT_FILE
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0L) {
  stop(
    paste0(
      "Monthly feature-drift input file(s) are missing:\n",
      paste(
        missing_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

required_file_information <- file.info(
  required_files
)

invalid_files <- required_files[
  is.na(required_file_information$size) |
    required_file_information$size <= 0
]

if (length(invalid_files) > 0L) {
  stop(
    paste0(
      "Monthly feature-drift input file(s) are empty or unreadable:\n",
      paste(
        invalid_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# TEMPORARY OUTPUT FILES
# =============================================================================

MONTHLY_FEATURE_DRIFT_RESULT_FILE <- file.path(
  validation_dir,
  "monthly_feature_drift_result.rds"
)

MONTHLY_FEATURE_DRIFT_STATUS_FILE <- file.path(
  validation_dir,
  "monthly_feature_drift_status.json"
)

MONTHLY_FEATURE_DRIFT_CSV_FILE <- file.path(
  validation_dir,
  "monthly_feature_drift.csv"
)


# =============================================================================
# HELPERS
# =============================================================================

standardize_date <- function(
  values,
  column_name = "date"
) {
  if (inherits(values, "IDate")) {
    return(values)
  }

  if (inherits(values, "Date")) {
    return(
      as.IDate(values)
    )
  }

  original_values <- trimws(
    as.character(values)
  )

  missing_markers <- c(
    "",
    "NA",
    "N/A",
    "NULL",
    "null",
    "None",
    "NONE"
  )

  original_values[
    original_values %in%
      missing_markers
  ] <- NA_character_

  cleaned_values <- substr(
    original_values,
    1L,
    10L
  )

  parsed_values <- suppressWarnings(
    as.IDate(
      cleaned_values,
      format = "%Y-%m-%d"
    )
  )

  invalid_values <- unique(
    original_values[
      !is.na(original_values) &
        is.na(parsed_values)
    ]
  )

  if (length(invalid_values) > 0L) {
    stop(
      paste0(
        "Invalid date value(s) found in ",
        column_name,
        ": ",
        paste(
          head(
            invalid_values,
            20L
          ),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  parsed_values
}


write_rds_safely <- function(
  object,
  output_path
) {
  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  saveRDS(
    object,
    temporary_path,
    compress = TRUE
  )

  temporary_information <- file.info(
    temporary_path
  )

  if (
    !file.exists(temporary_path) ||
      is.na(temporary_information$size) ||
      temporary_information$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary RDS output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (!file.rename(
    temporary_path,
    output_path
  )) {
    unlink(
      temporary_path,
      force = TRUE
    )

    stop(
      paste0(
        "Failed to create final RDS output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  invisible(output_path)
}


write_csv_safely <- function(
  data,
  output_path
) {
  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  fwrite(
    data,
    temporary_path
  )

  temporary_information <- file.info(
    temporary_path
  )

  if (
    !file.exists(temporary_path) ||
      is.na(temporary_information$size) ||
      temporary_information$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary CSV output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (!file.rename(
    temporary_path,
    output_path
  )) {
    unlink(
      temporary_path,
      force = TRUE
    )

    stop(
      paste0(
        "Failed to create final CSV output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  invisible(output_path)
}


write_json_safely <- function(
  object,
  output_path
) {
  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  jsonlite::write_json(
    object,
    path = temporary_path,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null"
  )

  temporary_information <- file.info(
    temporary_path
  )

  if (
    !file.exists(temporary_path) ||
      is.na(temporary_information$size) ||
      temporary_information$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary JSON output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (!file.rename(
    temporary_path,
    output_path
  )) {
    unlink(
      temporary_path,
      force = TRUE
    )

    stop(
      paste0(
        "Failed to create final JSON output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  invisible(output_path)
}


# =============================================================================
# LOAD DATA
# =============================================================================

message(
  "Reading Stage 3 output: ",
  STAGE3_FILE
)

stage3 <- fread(
  STAGE3_FILE,
  showProgress = FALSE
)

time_dimension_tbl <- tryCatch(
  as.data.table(
    readRDS(
      CALENDAR_FILE
    )
  ),
  error = function(error_condition) {
    stop(
      paste0(
        "Unable to read fiscal calendar:\n",
        CALENDAR_FILE,
        "\nReason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

daily_validation_result <- tryCatch(
  readRDS(
    DAILY_VALIDATION_RESULT_FILE
  ),
  error = function(error_condition) {
    stop(
      paste0(
        "Unable to read daily validation result:\n",
        DAILY_VALIDATION_RESULT_FILE,
        "\nReason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (nrow(stage3) <= 0L) {
  stop(
    "The Stage 3 output contains no rows.",
    call. = FALSE
  )
}

if (nrow(time_dimension_tbl) <= 0L) {
  stop(
    "The fiscal calendar contains no rows.",
    call. = FALSE
  )
}

if (!is.list(daily_validation_result)) {
  stop(
    "The daily validation result is not a list.",
    call. = FALSE
  )
}

if (
  !"latest_publishable_date" %in%
    names(daily_validation_result)
) {
  stop(
    paste0(
      "Daily validation result does not contain ",
      "latest_publishable_date."
    ),
    call. = FALSE
  )
}


# =============================================================================
# REMOVE OPTIONAL CSV ROW-NAME COLUMN
# =============================================================================

possible_row_name_columns <- intersect(
  names(stage3),
  c(
    "",
    "V1",
    "X"
  )
)

for (column_name in possible_row_name_columns) {
  column_values <- suppressWarnings(
    as.integer(
      stage3[[column_name]]
    )
  )

  if (
    length(column_values) == nrow(stage3) &&
      !anyNA(column_values) &&
      identical(
        column_values,
        seq_len(
          nrow(stage3)
        )
      )
  ) {
    stage3[
      ,
      (column_name) := NULL
    ]
  }
}


# =============================================================================
# VALIDATE REQUIRED COLUMNS
# =============================================================================

required_stage3_columns <- c(
  "ssc_store_number",
  "banner",
  "trans_date",
  "fiscal_year",
  "fiscal_month"
)

missing_stage3_columns <- setdiff(
  required_stage3_columns,
  names(stage3)
)

if (length(missing_stage3_columns) > 0L) {
  stop(
    paste0(
      "Stage 3 output is missing required column(s): ",
      paste(
        missing_stage3_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

required_calendar_columns <- c(
  "trans_date",
  "fiscal_year",
  "fiscal_month"
)

missing_calendar_columns <- setdiff(
  required_calendar_columns,
  names(time_dimension_tbl)
)

if (length(missing_calendar_columns) > 0L) {
  stop(
    paste0(
      "Fiscal calendar is missing required column(s): ",
      paste(
        missing_calendar_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# STANDARDIZE STAGE 3 DATA
# =============================================================================

stage3[
  ,
  `:=`(
    ssc_store_number = trimws(as.character(ssc_store_number)),
    banner = toupper(trimws(as.character(banner))),
    trans_date = standardize_date(
      trans_date,
      "stage3$trans_date"
    ),

    fiscal_year = suppressWarnings(
      as.integer(
        fiscal_year
      )
    ),

    fiscal_month = trimws(
      as.character(
        fiscal_month
      )
    )
  )
]

# Use the same business-facing banner mapping as the monthly business report.
brand_map <- c(
  "K" = "KAY", "KAY" = "KAY",
  "Z" = "ZALES", "ZALES" = "ZALES",
  "J" = "JARED", "JARED" = "JARED",
  "P" = "BANTER BY PIERCING PAGODA",
  "PAGODA" = "BANTER BY PIERCING PAGODA",
  "B" = "BANTER BY PIERCING PAGODA",
  "BANTER" = "BANTER BY PIERCING PAGODA"
)

stage3[, Brand := unname(brand_map[banner])]
stage3[is.na(Brand) | Brand == "", Brand := "UNMAPPED"]

stage3 <- stage3[
  !is.na(trans_date) &
    !is.na(fiscal_year) &
    !is.na(fiscal_month) &
    fiscal_month != ""
]

if (nrow(stage3) <= 0L) {
  stop(
    paste0(
      "No usable Stage 3 records remain after ",
      "standardizing fiscal periods."
    ),
    call. = FALSE
  )
}


# =============================================================================
# STANDARDIZE FISCAL CALENDAR
# =============================================================================

time_dimension_tbl[
  ,
  `:=`(
    trans_date = standardize_date(
      trans_date,
      "time_dimension_tbl$trans_date"
    ),

    fiscal_year = suppressWarnings(
      as.integer(
        fiscal_year
      )
    ),

    fiscal_month = trimws(
      as.character(
        fiscal_month
      )
    )
  )
]

duplicate_calendar_dates <- time_dimension_tbl[
  !is.na(trans_date),
  .N,
  by = trans_date
][
  N > 1L
]

if (nrow(duplicate_calendar_dates) > 0L) {
  stop(
    paste0(
      "Fiscal calendar contains ",
      nrow(duplicate_calendar_dates),
      " duplicate date(s)."
    ),
    call. = FALSE
  )
}

time_dimension_tbl <- unique(
  time_dimension_tbl[
    !is.na(trans_date) &
      !is.na(fiscal_year) &
      !is.na(fiscal_month) &
      fiscal_month != "",
    .(
      trans_date,
      fiscal_year,
      fiscal_month
    )
  ],
  by = "trans_date"
)


# =============================================================================
# DETERMINE REPORT-THROUGH DATE
# =============================================================================

REPORT_DATE <- as.IDate(
  as.character(
    daily_validation_result$
      latest_publishable_date
  )
)

if (
  length(REPORT_DATE) != 1L ||
    is.na(REPORT_DATE)
) {
  stop(
    paste0(
      "Daily validation did not identify a valid ",
      "latest publishable traffic date."
    ),
    call. = FALSE
  )
}

REPORT_DATE_SOURCE <-
  "DAILY VALIDATION LATEST PUBLISHABLE DATE"

latest_stage3_date <- stage3[
  !is.na(trans_date),
  max(
    trans_date,
    na.rm = TRUE
  )
]

latest_stage3_date <- as.IDate(
  latest_stage3_date
)

if (
  length(latest_stage3_date) != 1L ||
    is.na(latest_stage3_date)
) {
  stop(
    "Stage 3 output does not contain a valid latest date.",
    call. = FALSE
  )
}

if (REPORT_DATE > latest_stage3_date) {
  stop(
    paste0(
      "The latest publishable date ",
      as.character(REPORT_DATE),
      " is later than the latest date in Stage 3 output ",
      as.character(latest_stage3_date),
      "."
    ),
    call. = FALSE
  )
}

if (
  !REPORT_DATE %in%
    time_dimension_tbl$trans_date
) {
  stop(
    paste0(
      "The monthly feature-drift report-through date ",
      as.character(REPORT_DATE),
      " is not present in the fiscal calendar."
    ),
    call. = FALSE
  )
}


# =============================================================================
# IDENTIFY REPORTING FISCAL MONTH
# =============================================================================

report_period <- unique(
  time_dimension_tbl[
    trans_date == REPORT_DATE,
    .(
      fiscal_year,
      fiscal_month
    )
  ]
)

if (nrow(report_period) != 1L) {
  stop(
    paste0(
      "Could not identify one fiscal period for ",
      as.character(REPORT_DATE),
      ". Matches found: ",
      nrow(report_period)
    ),
    call. = FALSE
  )
}

REPORT_FY <-
  report_period$fiscal_year[[1L]]

REPORT_MONTH <-
  report_period$fiscal_month[[1L]]

month_calendar <- unique(
  time_dimension_tbl[
    fiscal_year == REPORT_FY &
      fiscal_month == REPORT_MONTH,
    .(
      trans_date
    )
  ],
  by = "trans_date"
)

setorder(
  month_calendar,
  trans_date
)

if (nrow(month_calendar) <= 0L) {
  stop(
    "No fiscal calendar dates were found for the reporting month.",
    call. = FALSE
  )
}

MONTH_START <- min(
  month_calendar$trans_date
)

MONTH_END <- max(
  month_calendar$trans_date
)

MONTH_THROUGH <- min(
  REPORT_DATE,
  MONTH_END
)

month_end_reached <- (
  REPORT_DATE >= MONTH_END
)


# =============================================================================
# CREATE CURRENT-MONTH POPULATION
# =============================================================================

current_month <- stage3[
  fiscal_year == REPORT_FY &
    fiscal_month == REPORT_MONTH &
    trans_date >= MONTH_START &
    trans_date <= MONTH_THROUGH
]

if (nrow(current_month) <= 0L) {
  stop(
    paste0(
      "No Stage 3 data was found for FY",
      REPORT_FY,
      " fiscal month ",
      REPORT_MONTH,
      " from ",
      as.character(MONTH_START),
      " through ",
      as.character(MONTH_THROUGH),
      "."
    ),
    call. = FALSE
  )
}

current_month_dates <- sort(
  unique(
    current_month$trans_date
  )
)

expected_month_dates <- month_calendar[
  trans_date <= MONTH_THROUGH,
  trans_date
]

missing_month_dates <- setdiff(
  expected_month_dates,
  current_month_dates
)


# =============================================================================
# FIND FEATURES AVAILABLE IN STAGE 3 DATA
# =============================================================================

FEATURES <- CANDIDATE_FEATURES[
  CANDIDATE_FEATURES %in% names(stage3)
]

excluded_features <- setdiff(
  CANDIDATE_FEATURES,
  FEATURES
)

if (length(FEATURES) == 0L) {
  stop(
    "No candidate feature columns were found in the Stage 3 output.",
    call. = FALSE
  )
}


# =============================================================================
# PERIOD SUMMARY
# =============================================================================

message("")
message("MONTHLY FEATURE DRIFT PERIOD")

message(
  "Report through date: ",
  as.character(REPORT_DATE)
)

message(
  "Report date source: ",
  REPORT_DATE_SOURCE
)

message(
  "Fiscal period: FY",
  REPORT_FY,
  " ",
  REPORT_MONTH
)

message(
  "Month period evaluated: ",
  as.character(MONTH_START),
  " through ",
  as.character(MONTH_THROUGH)
)

message(
  "Official fiscal month end: ",
  as.character(MONTH_END)
)

message(
  "Official month complete: ",
  month_end_reached
)

message(
  "Current-month rows: ",
  format(
    nrow(current_month),
    big.mark = ","
  )
)

message(
  "Features compared: ",
  paste(
    FEATURES,
    collapse = ", "
  )
)

if (length(excluded_features) > 0L) {
  message(
    "Excluded candidate features: ",
    paste(
      excluded_features,
      collapse = ", "
    )
  )
}


# =============================================================================
# IDENTIFY COMPARISON PERIODS
# =============================================================================

period_calendar <- unique(
  time_dimension_tbl[
    ,
    .(
      fiscal_year,
      fiscal_month,
      trans_date
    )
  ]
)

period_calendar <- period_calendar[
  ,
  .(
    Period_Start = min(trans_date),
    Period_End = max(trans_date),
    Calendar_Dates = list(sort(unique(trans_date)))
  ),
  by = .(fiscal_year, fiscal_month)
]

setorder(period_calendar, Period_Start)
period_calendar[, Period_Index := .I]

current_period_index <- period_calendar[
  fiscal_year == REPORT_FY & fiscal_month == REPORT_MONTH,
  Period_Index
]

if (length(current_period_index) != 1L) {
  stop("Unable to locate the current fiscal month in the period calendar.", call. = FALSE)
}

# Periods are selected by fiscal-calendar order, not calendar-month arithmetic.
required_period_indexes <- c(
  current_period_index - 13L,
  current_period_index - 12L,
  current_period_index - 1L,
  current_period_index
)

if (min(required_period_indexes) < 1L) {
  stop(
    "The fiscal calendar does not contain enough history for both monthly comparisons.",
    call. = FALSE
  )
}

period_lookup <- period_calendar[
  match(required_period_indexes, Period_Index)
]

setnames(
  period_lookup,
  c("fiscal_year", "fiscal_month"),
  c("Fiscal_Year", "Fiscal_Month")
)

last_year_previous_period <- period_lookup[1L]
last_year_current_period <- period_lookup[2L]
previous_period <- period_lookup[3L]
current_period <- period_lookup[4L]

elapsed_days <- length(expected_month_dates)

get_period_data <- function(period_row, elapsed_day_count, period_label) {
  period_dates <- period_row$Calendar_Dates[[1L]]
  if (length(period_dates) < elapsed_day_count) {
    stop(
      paste0("Not enough fiscal calendar dates in ", period_label, " for an equivalent ", elapsed_day_count, "-day comparison."),
      call. = FALSE
    )
  }

  selected_dates <- period_dates[seq_len(elapsed_day_count)]
  result <- stage3[trans_date %in% selected_dates]

  if (nrow(result) == 0L) {
    warning(paste0("No Stage 3 rows found for ", period_label, "."), call. = FALSE)
  }
  result
}

last_year_previous_month <- get_period_data(last_year_previous_period, elapsed_days, "last year's previous fiscal month")
last_year_current_month <- get_period_data(last_year_current_period, elapsed_days, "last year's current fiscal month")
previous_month <- get_period_data(previous_period, elapsed_days, "previous fiscal month")
current_month <- stage3[trans_date %in% expected_month_dates]

period_label <- function(period_row) {
  paste0("FY", period_row$Fiscal_Year[[1L]], " ", period_row$Fiscal_Month[[1L]])
}

message("")
message("FEATURE DRIFT COMPARISON PERIODS")
message("Current month: ", period_label(current_period))
message("Previous month: ", period_label(previous_period))
message("Last-year current month: ", period_label(last_year_current_period))
message("Last-year previous month: ", period_label(last_year_previous_period))
message("Elapsed fiscal days compared per period: ", elapsed_days)
message("Report through date: ", as.character(REPORT_DATE))
message("Features compared: ", paste(FEATURES, collapse = ", "))

if (length(excluded_features) > 0L) {
  message("Excluded candidate features: ", paste(excluded_features, collapse = ", "))
}

# =============================================================================
# CALCULATE MEDIAN-BASED FEATURE MOVEMENT BY BRAND
# =============================================================================

summarize_feature <- function(data, feature_name) {
  values <- suppressWarnings(as.numeric(data[[feature_name]]))
  finite_values <- values[is.finite(values)]

  list(
    median = if (length(finite_values) >= MIN_FINITE_VALUES) median(finite_values) else NA_real_,
    finite_rows = length(finite_values)
  )
}

calculate_change_percent <- function(current_value, previous_value) {
  if (
    length(current_value) != 1L ||
    length(previous_value) != 1L ||
    !is.finite(current_value) ||
    !is.finite(previous_value) ||
    previous_value == 0
  ) {
    return(NA_real_)
  }

  ((current_value - previous_value) / abs(previous_value)) * 100
}

# Friendly labels are display names only; source feature names remain unchanged.
feature_labels <- c(
  sales = "Sales",
  transactions_cnt = "Transaction Count",
  trans_ratio = "Transaction Ratio",
  lag7_traff = "Traffic 7 Days Earlier",
  avg_traffic_date = "Average Traffic per Date",
  avg_traffic_dow = "Average Traffic by Day of Week"
)

brands_in_scope <- sort(unique(c(
  current_month$Brand,
  previous_month$Brand,
  last_year_current_month$Brand,
  last_year_previous_month$Brand
)))
brands_in_scope <- brands_in_scope[!is.na(brands_in_scope) & brands_in_scope != ""]

feature_drift <- rbindlist(
  lapply(
    brands_in_scope,
    function(brand_name) {
      current_brand <- current_month[Brand == brand_name]
      previous_brand <- previous_month[Brand == brand_name]
      last_year_current_brand <- last_year_current_month[Brand == brand_name]
      last_year_previous_brand <- last_year_previous_month[Brand == brand_name]

      rbindlist(
        lapply(
          FEATURES,
          function(feature_name) {
            current_stats <- summarize_feature(current_brand, feature_name)
            previous_stats <- summarize_feature(previous_brand, feature_name)
            last_year_current_stats <- summarize_feature(last_year_current_brand, feature_name)
            last_year_previous_stats <- summarize_feature(last_year_previous_brand, feature_name)

            current_mom_change <- calculate_change_percent(
              current_stats$median,
              previous_stats$median
            )

            last_year_mom_change <- calculate_change_percent(
              last_year_current_stats$median,
              last_year_previous_stats$median
            )

            drift_difference <- if (
              is.finite(current_mom_change) &&
              is.finite(last_year_mom_change)
            ) {
              current_mom_change - last_year_mom_change
            } else {
              NA_real_
            }

            data.table(
              Brand = brand_name,
              Feature = unname(feature_labels[feature_name]),
              Current_Month_Median = round(current_stats$median, 2),
              Previous_Month_Median = round(previous_stats$median, 2),
              Last_Year_Current_Month_Median = round(last_year_current_stats$median, 2),
              Last_Year_Previous_Month_Median = round(last_year_previous_stats$median, 2),
              Current_Month_Change_Percent = round(current_mom_change, 2),
              Last_Year_Change_Percent = round(last_year_mom_change, 2),
              Difference_vs_Last_Year_pp = round(drift_difference, 2)
            )
          }
        ),
        use.names = TRUE,
        fill = TRUE
      )
    }
  ),
  use.names = TRUE,
  fill = TRUE
)

setorder(feature_drift, Brand, Feature)

# This report is descriptive; it does not assign PASS / REVIEW / FAIL.
overall_feature_drift_status <- "INFORMATIONAL"
publish_recommendation <- paste0(
  "Median-based feature movement compared by brand for ",
  elapsed_days,
  " elapsed fiscal days through ",
  as.character(MONTH_THROUGH),
  "."
)


# =============================================================================
# CREATE RESULT OBJECT
# =============================================================================

feature_count <- uniqueN(feature_drift$Feature)

monthly_feature_drift_result <- list(
  stage =
    "STAGE3",

  validation_type =
    "MONTHLY_FEATURE_DRIFT",

  report_date =
    REPORT_DATE,

  report_date_source =
    REPORT_DATE_SOURCE,

  latest_stage3_date =
    latest_stage3_date,

  fiscal_year =
    REPORT_FY,

  fiscal_month =
    REPORT_MONTH,

  month_start =
    MONTH_START,

  month_through =
    MONTH_THROUGH,

  month_end =
    MONTH_END,

  month_end_reached =
    month_end_reached,

  expected_date_count =
    length(expected_month_dates),

  received_date_count =
    length(current_month_dates),

  missing_date_count =
    length(missing_month_dates),

  missing_dates = sort(
    as.IDate(
      missing_month_dates
    )
  ),

  current_month_rows =
    nrow(current_month),

  previous_month_rows =
    nrow(previous_month),

  last_year_current_month_rows =
    nrow(last_year_current_month),

  last_year_previous_month_rows =
    nrow(last_year_previous_month),

  elapsed_days_compared =
    elapsed_days,

  previous_fiscal_year =
    previous_period$Fiscal_Year[[1L]],

  previous_fiscal_month =
    previous_period$Fiscal_Month[[1L]],

  last_year_current_fiscal_year =
    last_year_current_period$Fiscal_Year[[1L]],

  last_year_current_fiscal_month =
    last_year_current_period$Fiscal_Month[[1L]],

  last_year_previous_fiscal_year =
    last_year_previous_period$Fiscal_Year[[1L]],

  last_year_previous_fiscal_month =
    last_year_previous_period$Fiscal_Month[[1L]],

  features_checked =
    FEATURES,

  excluded_features =
    excluded_features,

  feature_drift =
    feature_drift,

  overall_status =
    overall_feature_drift_status,

  publish_recommendation =
    publish_recommendation,

  comparison_method =
    "MEDIAN_MONTH_OVER_MONTH_AND_PRIOR_YEAR_COMPARISON"
)


# =============================================================================
# SAVE RDS AND CSV OUTPUTS
# =============================================================================

write_rds_safely(
  monthly_feature_drift_result,
  MONTHLY_FEATURE_DRIFT_RESULT_FILE
)

write_csv_safely(
  feature_drift,
  MONTHLY_FEATURE_DRIFT_CSV_FILE
)


# =============================================================================
# SAVE MACHINE-READABLE JSON
# =============================================================================

status_payload <- list(
  stage =
    "STAGE3",

  validation_type =
    "MONTHLY_FEATURE_DRIFT",

  report_through_date =
    as.character(
      REPORT_DATE
    ),

  report_date_source =
    REPORT_DATE_SOURCE,

  latest_stage3_date =
    as.character(
      latest_stage3_date
    ),

  fiscal_year =
    REPORT_FY,

  fiscal_month =
    as.character(
      REPORT_MONTH
    ),

  month_start =
    as.character(
      MONTH_START
    ),

  month_through =
    as.character(
      MONTH_THROUGH
    ),

  official_month_end =
    as.character(
      MONTH_END
    ),

  official_month_complete =
    month_end_reached,

  overall_status =
    overall_feature_drift_status,

  publish_recommendation =
    publish_recommendation,

  expected_date_count =
    length(expected_month_dates),

  received_date_count =
    length(current_month_dates),

  missing_date_count =
    length(missing_month_dates),

  missing_dates = as.character(
    sort(
      as.IDate(
        missing_month_dates
      )
    )
  ),

  current_month_rows =
    nrow(current_month),

  previous_month_rows =
    nrow(previous_month),

  last_year_current_month_rows =
    nrow(last_year_current_month),

  last_year_previous_month_rows =
    nrow(last_year_previous_month),

  elapsed_days_compared =
    elapsed_days,

  features_checked_count =
    nrow(feature_drift),

  excluded_features =
    excluded_features,

  comparison_method =
    "MEDIAN_MONTH_OVER_MONTH_AND_PRIOR_YEAR_COMPARISON"
)

write_json_safely(
  status_payload,
  MONTHLY_FEATURE_DRIFT_STATUS_FILE
)


# =============================================================================
# VERIFY OUTPUTS
# =============================================================================

required_outputs <- c(
  MONTHLY_FEATURE_DRIFT_RESULT_FILE,
  MONTHLY_FEATURE_DRIFT_STATUS_FILE,
  MONTHLY_FEATURE_DRIFT_CSV_FILE
)

missing_outputs <- required_outputs[
  !file.exists(required_outputs)
]

if (length(missing_outputs) > 0L) {
  stop(
    paste0(
      "Monthly feature-drift output(s) were not created:\n",
      paste(
        missing_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

output_information <- file.info(
  required_outputs
)

empty_outputs <- required_outputs[
  is.na(output_information$size) |
    output_information$size <= 0
]

if (length(empty_outputs) > 0L) {
  stop(
    paste0(
      "Monthly feature-drift output(s) are empty:\n",
      paste(
        empty_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# FINAL SUMMARY
# =============================================================================

message("")
message("==================================================")
message("MONTHLY FEATURE DRIFT COMPLETE")
message("==================================================")

message(
  "Fiscal period: FY",
  REPORT_FY,
  " ",
  REPORT_MONTH
)

message(
  "Period evaluated: ",
  as.character(
    MONTH_START
  ),
  " through ",
  as.character(
    MONTH_THROUGH
  )
)

message(
  "Official fiscal month end: ",
  as.character(
    MONTH_END
  )
)

message(
  "Official month complete: ",
  month_end_reached
)

message(
  "Report date source: ",
  REPORT_DATE_SOURCE
)

message(
  "Missing fiscal dates through report date: ",
  length(
    missing_month_dates
  )
)

message(
  "Features checked: ",
  feature_count
)

message(
  "Comparison method: median-based month-over-month with prior-year comparison"
)

message("")
print(feature_drift)

message("")
message(
  "Result RDS: ",
  MONTHLY_FEATURE_DRIFT_RESULT_FILE
)

message(
  "Status JSON: ",
  MONTHLY_FEATURE_DRIFT_STATUS_FILE
)

message(
  "Result CSV: ",
  MONTHLY_FEATURE_DRIFT_CSV_FILE
)

message("MONTHLY FEATURE DRIFT MODULE COMPLETE")
