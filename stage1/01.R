
# ============================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 01: DATA IMPORT AND PREPROCESSING
# ============================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 01 STARTED")


# ============================================================
# 1. INPUT FILE PATHS
# ============================================================

traffic_history_file <- file.path(
  data_dir,
  "full_traffic_history_storehours.csv"
)

location_file <- file.path(
  data_dir,
  "location_tbl.csv"
)

calendar_file <- file.path(
  data_dir,
  "time_dimension_tbl.csv"
)

sales_transactions_file <- file.path(
  data_dir,
  "full_sales_and_transactions_merch_positive.csv"
)

import_files <- c(
  traffic_history_file,
  location_file,
  calendar_file,
  sales_transactions_file
)

missing_files <- import_files[
  !file.exists(import_files)
]

if (length(missing_files) > 0L) {
  stop(
    paste0(
      "Required input files are missing:\n",
      paste(missing_files, collapse = "\n")
    ),
    call. = FALSE
  )
}

empty_files <- import_files[
  is.na(file.info(import_files)$size) |
    file.info(import_files)$size <= 0
]

if (length(empty_files) > 0L) {
  stop(
    paste0(
      "Input files are empty or unreadable:\n",
      paste(empty_files, collapse = "\n")
    ),
    call. = FALSE
  )
}


# ============================================================
# 2. COMMON DATE PARSING FUNCTION
# ============================================================

parse_calendar_date <- function(
    date_values,
    column_name,
    required = FALSE
) {

  original_values <- trimws(
    as.character(date_values)
  )

  blank_values <- is.na(original_values) |
    original_values == ""

  parsed_values <- suppressWarnings(
    as.Date(
      lubridate::parse_date_time(
        original_values,
        orders = c(
          "ymd HMS",
          "ymd HM",
          "ymd",
          "mdy HMS",
          "mdy HM",
          "mdy"
        ),
        quiet = TRUE
      )
    )
  )

  invalid_values <- !blank_values &
    is.na(parsed_values)

  if (any(invalid_values)) {

    invalid_examples <- unique(
      original_values[invalid_values]
    )

    stop(
      paste0(
        "Date parsing failed for column: ",
        column_name,
        "\nInvalid rows: ",
        sum(invalid_values),
        "\nExamples: ",
        paste(
          utils::head(invalid_examples, 10L),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  if (isTRUE(required) && anyNA(parsed_values)) {
    stop(
      paste0(
        "Required date column ",
        column_name,
        " contains ",
        sum(is.na(parsed_values)),
        " missing values."
      ),
      call. = FALSE
    )
  }

  parsed_values
}


# ============================================================
# 3. TRAFFIC HISTORY
# ============================================================

message("Importing traffic history...")

full_traffic_history <- readr::read_csv(
  traffic_history_file,
  col_types = readr::cols(
    Date = readr::col_date(format = "%Y-%m-%d")
  ),
  show_col_types = FALSE
) %>%
  dplyr::distinct()

required_traffic_columns <- c(
  "Location",
  "Date",
  "Traffic_In",
  "Traffic_Out",
  "Sales__USD_",
  "Sales_Transactions"
)

missing_traffic_columns <- setdiff(
  required_traffic_columns,
  names(full_traffic_history)
)

if (length(missing_traffic_columns) > 0L) {
  stop(
    paste0(
      "Traffic history is missing columns: ",
      paste(missing_traffic_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

full_traffic_history <- full_traffic_history %>%
  dplyr::group_by(
    Location,
    Date
  ) %>%
  dplyr::summarize(
    Traffic_In = sum(Traffic_In, na.rm = TRUE),
    Traffic_Out = sum(Traffic_Out, na.rm = TRUE),
    Sales__USD_ = sum(Sales__USD_, na.rm = TRUE),
    Sales_Transactions = sum(
      Sales_Transactions,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  janitor::clean_names() %>%
  dplyr::mutate(
    store = stringr::str_remove_all(
      location,
      "[A-Z]"
    ) %>%
      as.numeric() %>%
      as.character(),

    source = ifelse(
      stringr::str_detect(location, "Z"),
      "D.",
      "A."
    ),

    ssc_store_number = stringr::str_c(
      source,
      store,
      sep = ""
    )
  ) %>%
  dplyr::select(
    ssc_store_number,
    dplyr::everything()
  ) %>%
  dplyr::filter(
    !is.na(location)
  ) %>%
  dplyr::group_by(
    ssc_store_number,
    date
  ) %>%
  dplyr::summarize(
    traffic_in = sum(traffic_in, na.rm = TRUE),
    traffic_out = sum(traffic_out, na.rm = TRUE),
    sales_usd = sum(sales_usd, na.rm = TRUE),
    sales_transactions = sum(
      sales_transactions,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

if (
  nrow(full_traffic_history) == 0L ||
  anyNA(full_traffic_history$date)
) {
  stop(
    "Traffic history contains no usable rows or invalid dates.",
    call. = FALSE
  )
}


# ============================================================
# 4. LOCATION DATA
# ============================================================

message("Importing location data...")

location_tbl <- readr::read_csv(
  location_file,
  show_col_types = FALSE
) %>%
  janitor::clean_names()

if (!"signet_store_no" %in% names(location_tbl)) {
  stop(
    "Location data is missing the signet_store_no column.",
    call. = FALSE
  )
}

location_tbl <- location_tbl %>%
  dplyr::rename(
    ssc_store_number = signet_store_no
  )

if (
  nrow(location_tbl) == 0L ||
  !"ssc_store_number" %in% names(location_tbl)
) {
  stop(
    "Location data is empty or missing ssc_store_number.",
    call. = FALSE
  )
}


# ============================================================
# 5. CALENDAR DATA
# ============================================================

message("Importing calendar data...")

time_dimension_raw <- readr::read_csv(
  calendar_file,
  col_types = readr::cols(
    trans_date = readr::col_character(),
    year_begin = readr::col_character(),
    year_end = readr::col_character(),
    season_begin = readr::col_character(),
    season_end = readr::col_character(),
    quarter_begin = readr::col_character(),
    quarter_end = readr::col_character(),
    period_begin = readr::col_character(),
    period_end = readr::col_character(),
    week_begin = readr::col_character(),
    week_end = readr::col_character(),
    comp_date = readr::col_character(),
    last_week_begin = readr::col_character(),
    last_week_end = readr::col_character(),
    last_comp_date = readr::col_character(),
    last_two_comp_date = readr::col_character()
  ),
  show_col_types = FALSE
) %>%
  janitor::clean_names()

required_calendar_columns <- c(
  "trans_date",
  "fiscal_year",
  "fiscal_season",
  "fiscal_quarter",
  "fiscal_month",
  "fiscal_week",
  "fiscal_day",
  "comp_date",
  "last_comp_date",
  "last_two_comp_date"
)

missing_calendar_columns <- setdiff(
  required_calendar_columns,
  names(time_dimension_raw)
)

if (length(missing_calendar_columns) > 0L) {
  stop(
    paste0(
      "Calendar file is missing required columns: ",
      paste(missing_calendar_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

time_dimension_tbl <- time_dimension_raw %>%
  dplyr::mutate(
    fiscal_year = as.numeric(fiscal_year)
  ) %>%
  dplyr::filter(
    fiscal_year >= 2017
  ) %>%
  dplyr::select(
    dplyr::all_of(required_calendar_columns)
  ) %>%
  dplyr::mutate(
    trans_date = parse_calendar_date(
      trans_date,
      "trans_date",
      required = TRUE
    ),
    comp_date = parse_calendar_date(
      comp_date,
      "comp_date"
    ),
    last_comp_date = parse_calendar_date(
      last_comp_date,
      "last_comp_date"
    ),
    last_two_comp_date = parse_calendar_date(
      last_two_comp_date,
      "last_two_comp_date"
    )
  )

if (nrow(time_dimension_tbl) == 0L) {
  stop(
    "Calendar contains no rows after filtering fiscal_year >= 2017.",
    call. = FALSE
  )
}

duplicate_calendar_dates <- time_dimension_tbl %>%
  dplyr::count(
    trans_date,
    name = "calendar_rows"
  ) %>%
  dplyr::filter(
    calendar_rows > 1L
  )

if (nrow(duplicate_calendar_dates) > 0L) {
  stop(
    paste0(
      "Calendar contains duplicate trans_date values. ",
      "Number of duplicated dates: ",
      nrow(duplicate_calendar_dates)
    ),
    call. = FALSE
  )
}

message(
  "Calendar loaded: ",
  format(nrow(time_dimension_tbl), big.mark = ","),
  " rows; date range: ",
  min(time_dimension_tbl$trans_date),
  " to ",
  max(time_dimension_tbl$trans_date)
)


# ============================================================
# 6. SALES AND TRANSACTIONS
# ============================================================

message("Importing sales and transaction data...")

sales_transactions_raw <- readr::read_csv(
  sales_transactions_file,
  show_col_types = FALSE
) %>%
  janitor::clean_names()

required_sales_columns <- c(
  "source",
  "store_num",
  "trans_date",
  "line_item_total",
  "transactions_cnt"
)

missing_sales_columns <- setdiff(
  required_sales_columns,
  names(sales_transactions_raw)
)

if (length(missing_sales_columns) > 0L) {
  stop(
    paste0(
      "Sales and transaction file is missing columns: ",
      paste(missing_sales_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

sales_transactions_raw <- sales_transactions_raw %>%
  dplyr::mutate(
    trans_date = parse_calendar_date(
      trans_date,
      "sales_transactions.trans_date",
      required = TRUE
    )
  )

transactions <- sales_transactions_raw %>%
  dplyr::mutate(
    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  ) %>%
  dplyr::select(
    -source,
    -store_num,
    -line_item_total
  )

sales <- sales_transactions_raw %>%
  dplyr::mutate(
    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  ) %>%
  dplyr::rename(
    sales = line_item_total
  ) %>%
  dplyr::select(
    -source,
    -store_num,
    -transactions_cnt
  )

rm(sales_transactions_raw)

invisible(gc())


# ============================================================
# 7. AVERAGE NONZERO TRANSACTION VALUE
# ============================================================

message("Calculating average nonzero transaction value...")

avg_store_non_zero_transactions <- sales %>%
  dplyr::filter(
    trans_date < as.Date("2026-01-01")
  ) %>%
  dplyr::inner_join(
    transactions,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%
  dplyr::filter(
    transactions_cnt > 0
  ) %>%
  dplyr::group_by(
    ssc_store_number
  ) %>%
  dplyr::summarize(
    sales = sum(sales, na.rm = TRUE),
    transactions_cnt = sum(
      transactions_cnt,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    avg_trans_non_zero = sales / transactions_cnt
  ) %>%
  dplyr::select(
    ssc_store_number,
    avg_trans_non_zero
  )

if (nrow(avg_store_non_zero_transactions) == 0L) {
  stop(
    paste0(
      "Average nonzero transaction calculation produced no rows. ",
      "Check sales dates and transaction counts."
    ),
    call. = FALSE
  )
}


# ============================================================
# 8. SAVE MODULE 01 OUTPUTS
# ============================================================

module_01_outputs <- list(
  full_traffic_history = full_traffic_history,
  location_tbl = location_tbl,
  time_dimension_tbl = time_dimension_tbl,
  transactions = transactions,
  sales = sales,
  avg_store_non_zero_transactions =
    avg_store_non_zero_transactions
)

save_module_output <- function(
    object,
    output_name,
    output_directory
) {

  output_file <- file.path(
    output_directory,
    paste0(output_name, ".rds")
  )

  temporary_file <- paste0(
    output_file,
    ".tmp"
  )

  if (file.exists(temporary_file)) {
    unlink(temporary_file)
  }

  saveRDS(
    object,
    temporary_file,
    compress = TRUE
  )

  validate_file(
    temporary_file,
    paste0(output_name, " temporary output")
  )

  if (file.exists(output_file)) {
    unlink(output_file)
  }

  rename_successful <- file.rename(
    temporary_file,
    output_file
  )

  if (!rename_successful) {
    stop(
      paste0(
        "Could not move temporary output to final location: ",
        output_file
      ),
      call. = FALSE
    )
  }

  validate_file(
    output_file,
    paste0(output_name, " output")
  )

  message("Saved: ", output_file)
}

for (output_name in names(module_01_outputs)) {

  save_module_output(
    object = module_01_outputs[[output_name]],
    output_name = output_name,
    output_directory = rds_dir
  )
}


# ============================================================
# 9. MODULE 01 SUMMARY
# ============================================================

message("")
message("============================================")
message("MODULE 01 COMPLETE")
message("============================================")

message(
  "Traffic-history rows: ",
  format(nrow(full_traffic_history), big.mark = ",")
)

message(
  "Location rows: ",
  format(nrow(location_tbl), big.mark = ",")
)

message(
  "Calendar rows: ",
  format(nrow(time_dimension_tbl), big.mark = ",")
)

message(
  "Calendar range: ",
  min(time_dimension_tbl$trans_date),
  " to ",
  max(time_dimension_tbl$trans_date)
)

message(
  "Transaction rows: ",
  format(nrow(transactions), big.mark = ",")
)

message(
  "Sales rows: ",
  format(nrow(sales), big.mark = ",")
)

message(
  "Average-transaction rows: ",
  format(
    nrow(avg_store_non_zero_transactions),
    big.mark = ","
  )
)

message(
  "RDS outputs saved: ",
  length(module_01_outputs)
)

message("Output directory: ", rds_dir)
message("MODULE 01 FINISHED")
