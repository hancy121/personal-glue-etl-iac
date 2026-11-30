# =============================================================================
# STAGE 4: SETUP AND DATA IMPORT
# MODULE 01
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 01 STARTED")


# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

parse_calendar_date <- function(
  values,
  column_name
) {

  if (inherits(values, "Date")) {
    parsed_date <- base::as.Date(values)
  } else if (
    inherits(
      values,
      c("POSIXct", "POSIXlt")
    )
  ) {
    parsed_date <- base::as.Date(values)
  } else {
    raw_values <- trimws(
      as.character(values)
    )

    raw_values[
      raw_values %in% c(
        "",
        "NA",
        "N/A",
        "NULL",
        "null",
        "NaN"
      )
    ] <- NA_character_

    parsed_datetime <- suppressWarnings(
      lubridate::ymd_hms(
        raw_values,
        quiet = TRUE,
        tz = "UTC"
      )
    )

    parsed_date <- base::as.Date(
      parsed_datetime
    )

    date_only_fallback <- suppressWarnings(
      lubridate::ymd(
        raw_values,
        quiet = TRUE
      )
    )

    parsed_date <- dplyr::coalesce(
      parsed_date,
      base::as.Date(date_only_fallback)
    )
  }

  invalid_rows <- which(
    !is.na(values) &
      is.na(parsed_date)
  )

  if (length(invalid_rows) > 0L) {
    invalid_examples <- head(
      unique(
        as.character(
          values[invalid_rows]
        )
      ),
      20L
    )

    stop(
      paste0(
        "Module 01 could not parse ",
        column_name,
        ".\n",
        "Invalid row count: ",
        format(
          length(invalid_rows),
          big.mark = ",",
          scientific = FALSE
        ),
        "\nExample invalid values:\n",
        paste(
          invalid_examples,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  parsed_date
}


# =============================================================================
# INCREMENTAL UPDATE PREAMBLE
# =============================================================================

message("Loading previous production timestamp.")

timestamp_last_run <- readRDS(
  previous_timestamp_file
)

if (
  format(
    timestamp_last_run,
    "%H:%M:%S"
  ) < "08:30:00"
) {

  previous_traffic_update <- readr::read_csv(
    previous_imputed_output_file,
    col_types = readr::cols(
      trans_date = readr::col_date(
        format = "%Y-%m-%d"
      )
    ),
    show_col_types = FALSE
  )

} else {

  previous_traffic_update <- readr::read_csv(
    previous_imputed_output_file,
    col_types = readr::cols(
      trans_date = readr::col_date(
        format = "%Y-%m-%d"
      )
    ),
    show_col_types = FALSE
  ) %>%
    filter(
      trans_date <
        base::as.Date(timestamp_last_run)
    )
}


# =============================================================================
# PREVIOUS OFFICIAL CDS TRAFFIC
# =============================================================================

cds_traffic_prev <- readr::read_csv(
  previous_cds_traffic_file,
  col_types = readr::cols(
    source = readr::col_skip(),
    store_num = readr::col_skip(),
    trans_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    complete_day_status = readr::col_skip(),
    store_group = readr::col_skip()
  ),
  show_col_types = FALSE
)

previous_traffic_update <- previous_traffic_update %>%
  distinct() %>%
  inner_join(
    cds_traffic_prev %>%
      rename(
        traffic_official = traffic
      ) %>%
      distinct(),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%
  mutate(
    traffic_out = traffic_official
  )

rm(cds_traffic_prev)
gc()


# =============================================================================
# TRAFFIC HISTORY
# =============================================================================

full_traffic_history <- readr::read_csv(
  full_traffic_history_file,
  col_types = readr::cols(
    Date = readr::col_date(
      format = "%Y-%m-%d"
    )
  ),
  show_col_types = FALSE
) %>%
  distinct()

full_traffic_history <- full_traffic_history %>%
  group_by(
    Location,
    Date
  ) %>%
  summarize(
    Traffic_In = sum(Traffic_In),
    Traffic_Out = sum(Traffic_Out),
    Sales__USD_ = sum(Sales__USD_),
    Sales_Transactions = sum(Sales_Transactions),
    .groups = "drop"
  )

full_traffic_history <- full_traffic_history %>%
  janitor::clean_names() %>%
  mutate(
    store = stringr::str_replace_all(
      location,
      "([A-Z])",
      ""
    ) %>%
      as.numeric() %>%
      as.character(),
    source = ifelse(
      grepl("Z", location),
      "D.",
      "A."
    ),
    ssc_store_number = stringr::str_c(
      source,
      store,
      sep = ""
    )
  ) %>%
  select(
    ssc_store_number,
    everything()
  ) %>%
  filter(
    !is.na(location)
  )

full_traffic_history <- full_traffic_history %>%
  group_by(
    ssc_store_number,
    date
  ) %>%
  summarize(
    traffic_in = sum(traffic_in),
    traffic_out = sum(traffic_out),
    sales_usd = sum(sales_usd),
    sales_transactions = sum(sales_transactions),
    .groups = "drop"
  )


# =============================================================================
# LOCATION DATA
# =============================================================================

location_tbl <- readr::read_csv(
  location_file,
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  rename(
    ssc_store_number = signet_store_no
  )

location_tbl <- location_tbl %>%
  mutate(
    store_open_date = base::as.Date(
      store_open_date
    ),
    store_close_date = base::as.Date(
      store_close_date
    ),
    store_close_date = dplyr::case_when(
      ssc_store_number == "A.2498" ~
        base::Sys.Date(),
      ssc_store_number == "A.2534" ~
        base::Sys.Date(),
      TRUE ~ store_close_date
    )
  )


# =============================================================================
# CALENDAR DATA
# =============================================================================
#
# Production reads trans_date as character and then parses it.
# The source can contain either:
#   2026-11-23 00:00:00
# or:
#   2026-11-23
#
# First attempt ymd_hms(), then fall back to ymd().
# =============================================================================

time_dimension_tbl <- readr::read_csv(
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
    last_two_comp_date = readr::col_character(),
    .default = readr::col_guess()
  ),
  show_col_types = FALSE
) %>%
  janitor::clean_names()

if (!"trans_date" %in% names(time_dimension_tbl)) {
  stop(
    "Calendar input is missing trans_date.",
    call. = FALSE
  )
}

raw_calendar_rows <- nrow(
  time_dimension_tbl
)

raw_calendar_populated_dates <- sum(
  !is.na(time_dimension_tbl$trans_date) &
    trimws(time_dimension_tbl$trans_date) != ""
)

if (raw_calendar_populated_dates == 0L) {
  stop(
    paste0(
      "The source calendar contains no populated trans_date values: ",
      calendar_file
    ),
    call. = FALSE
  )
}

time_dimension_tbl <- time_dimension_tbl %>%
  filter(
    fiscal_year >= 2017
  ) %>%
  select(
    trans_date,
    fiscal_year,
    fiscal_season,
    fiscal_quarter,
    fiscal_month,
    fiscal_week,
    fiscal_day,
    comp_date,
    last_comp_date,
    last_two_comp_date
  ) %>%
  mutate(
    trans_date = parse_calendar_date(
      trans_date,
      "time_dimension_tbl$trans_date"
    ),
    comp_date = parse_calendar_date(
      comp_date,
      "time_dimension_tbl$comp_date"
    ),
    last_comp_date = parse_calendar_date(
      last_comp_date,
      "time_dimension_tbl$last_comp_date"
    ),
    last_two_comp_date = parse_calendar_date(
      last_two_comp_date,
      "time_dimension_tbl$last_two_comp_date"
    )
  )

if (nrow(time_dimension_tbl) == 0L) {
  stop(
    "Calendar has no rows after fiscal_year >= 2017.",
    call. = FALSE
  )
}

if (all(is.na(time_dimension_tbl$trans_date))) {
  stop(
    "All calendar trans_date values are missing after conversion.",
    call. = FALSE
  )
}

missing_calendar_dates <- sum(
  is.na(time_dimension_tbl$trans_date)
)

if (missing_calendar_dates > 0L) {
  stop(
    paste0(
      "Calendar contains ",
      missing_calendar_dates,
      " missing trans_date values after conversion."
    ),
    call. = FALSE
  )
}

duplicate_calendar_dates <- time_dimension_tbl %>%
  count(
    trans_date,
    name = "calendar_row_count"
  ) %>%
  filter(
    calendar_row_count > 1L
  )

if (nrow(duplicate_calendar_dates) > 0L) {
  stop(
    paste0(
      "Calendar contains ",
      nrow(duplicate_calendar_dates),
      " duplicate business dates."
    ),
    call. = FALSE
  )
}

message("---------------------------------------")
message("CALENDAR VALIDATION PASSED")
message("---------------------------------------")

message(
  "Raw calendar rows: ",
  format(
    raw_calendar_rows,
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Selected calendar rows: ",
  format(
    nrow(time_dimension_tbl),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Calendar date range: ",
  format(
    min(time_dimension_tbl$trans_date),
    "%Y-%m-%d"
  ),
  " through ",
  format(
    max(time_dimension_tbl$trans_date),
    "%Y-%m-%d"
  )
)

message(
  "Missing calendar dates: ",
  missing_calendar_dates
)


# =============================================================================
# TRANSACTIONS AND SALES
# =============================================================================

sales_transactions_raw <- readr::read_csv(
  merch_positive_file,
  show_col_types = FALSE
) %>%
  janitor::clean_names()

transactions <- sales_transactions_raw %>%
  mutate(
    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  ) %>%
  select(
    -source,
    -store_num,
    -line_item_total
  )

sales <- sales_transactions_raw %>%
  mutate(
    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  ) %>%
  rename(
    sales = line_item_total
  ) %>%
  select(
    -source,
    -store_num,
    -transactions_cnt
  )

rm(sales_transactions_raw)
gc()


# =============================================================================
# MERCH NET SALES
# =============================================================================

merch_net_sales <- readr::read_csv(
  merch_net_file,
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  mutate(
    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  ) %>%
  rename(
    sales = line_item_total
  ) %>%
  select(
    -source,
    -store_num
  ) %>%
  rename(
    merch_sales = sales,
    merch_transactions_cnt = transactions_cnt
  )


# =============================================================================
# LOCATIONS WITH TRAFFIC
# =============================================================================

stores_lost_counters <- c(
  "D.3701",
  "A.246",
  "D.1047",
  "D.3720",
  "D.40",
  "A.2860",
  "A.1194",
  "D.2794",
  "D.1512",
  "D.454",
  "D.1684",
  "A.670",
  "A.1077",
  "D.1668",
  "D.2810",
  "D.1014",
  "D.1896",
  "A.1059",
  "D.928",
  "A.1237"
)

`%!in%` <- function(x, table) {
  !(x %in% table)
}

traff_locs_tbl <- full_traffic_history %>%
  filter(
    traffic_out > 0
  ) %>%
  group_by(
    ssc_store_number
  ) %>%
  summarize(
    min_date = min(date),
    max_date = max(date),
    .groups = "drop"
  ) %>%
  left_join(
    location_tbl %>%
      select(
        ssc_store_number,
        channel,
        sub_channel,
        banner,
        layout,
        store_open_date,
        store_close_date
      ),
    by = "ssc_store_number"
  ) %>%
  filter(
    ssc_store_number %!in%
      stores_lost_counters
  )


# =============================================================================
# LOCATIONS WITHOUT TRAFFIC
# =============================================================================

no_traff_locs_tbl <- location_tbl %>%
  anti_join(
    traff_locs_tbl,
    by = join_by(
      ssc_store_number
    )
  ) %>%
  filter(
    location_type == "S",
    source == "A" |
      source == "D",
    banner == "KAY" |
      banner == "JARED" |
      banner == "ZALES",
    !is.na(channel),
    channel != "ECOMMERCE"
  ) %>%
  filter(
    ssc_store_number != "A.1"
  ) %>%
  select(
    ssc_store_number,
    channel,
    sub_channel,
    banner,
    layout,
    store_open_date,
    store_close_date
  )


# =============================================================================
# STAGE 3 TRAFFIC WITH MISSING DAYS
# =============================================================================

traff_tbl_all_w_missing <- readr::read_csv(
  missing_days_input_file,
  col_types = readr::cols(
    min_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    max_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    store_open_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    trans_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    comp_date = readr::col_date(
      format = "%Y%m%d"
    ),
    last_comp_date = readr::col_date(
      format = "%Y%m%d"
    ),
    last_two_comp_date = readr::col_date(
      format = "%Y%m%d"
    )
  ),
  show_col_types = FALSE
)

if ("...1" %in% names(traff_tbl_all_w_missing)) {
  traff_tbl_all_w_missing <-
    traff_tbl_all_w_missing %>%
    select(-...1)
}

if ("X" %in% names(traff_tbl_all_w_missing)) {
  traff_tbl_all_w_missing <-
    traff_tbl_all_w_missing %>%
    select(-X)
}


# =============================================================================
# TRANSACTION CONVERTER
# =============================================================================

transaction_converter <- readRDS(
  transaction_converter_file
)


# =============================================================================
# TRANSACTIONS MASTER
# =============================================================================

transactions_master <- readr::read_csv(
  transactions_master_file,
  show_col_types = FALSE
)


# =============================================================================
# VALIDATE IMPORTED OBJECTS
# =============================================================================

stopifnot(
  is.data.frame(previous_traffic_update),
  is.data.frame(full_traffic_history),
  is.data.frame(location_tbl),
  is.data.frame(time_dimension_tbl),
  is.data.frame(transactions),
  is.data.frame(sales),
  is.data.frame(merch_net_sales),
  is.data.frame(traff_locs_tbl),
  is.data.frame(no_traff_locs_tbl),
  is.data.frame(traff_tbl_all_w_missing),
  is.data.frame(transaction_converter),
  is.data.frame(transactions_master),
  nrow(previous_traffic_update) > 0,
  nrow(time_dimension_tbl) > 0,
  nrow(no_traff_locs_tbl) > 0,
  nrow(traff_tbl_all_w_missing) > 0,
  nrow(merch_net_sales) > 0,
  nrow(transactions_master) > 0,
  all(!is.na(time_dimension_tbl$trans_date))
)


# =============================================================================
# SAVE REQUIRED MODULE 01 OUTPUTS
# =============================================================================

module_01_objects <- list(
  timestamp_last_run = timestamp_last_run,
  previous_traffic_update = previous_traffic_update,
  full_traffic_history = full_traffic_history,
  location_tbl = location_tbl,
  time_dimension_tbl = time_dimension_tbl,
  transactions = transactions,
  sales = sales,
  merch_net_sales = merch_net_sales,
  traff_locs_tbl = traff_locs_tbl,
  no_traff_locs_tbl = no_traff_locs_tbl,
  traff_tbl_all_w_missing = traff_tbl_all_w_missing,
  transaction_converter = transaction_converter,
  transactions_master = transactions_master
)

for (
  object_name in names(module_01_objects)
) {
  saveRDS(
    module_01_objects[[object_name]],
    file.path(
      rds_dir,
      paste0(
        object_name,
        ".rds"
      )
    )
  )
}


# =============================================================================
# CONFIRM REQUIRED FILES
# =============================================================================

module_01_files <- file.path(
  rds_dir,
  paste0(
    names(module_01_objects),
    ".rds"
  )
)

stopifnot(
  all(file.exists(module_01_files)),
  all(file.info(module_01_files)$size > 0)
)


# =============================================================================
# MODULE SUMMARY
# =============================================================================

message("---------------------------------------")
message("MODULE 01 SUMMARY")
message("---------------------------------------")

message(
  "Previous traffic rows: ",
  format(
    nrow(previous_traffic_update),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Calendar rows: ",
  format(
    nrow(time_dimension_tbl),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Calendar missing trans_date count: ",
  sum(is.na(time_dimension_tbl$trans_date))
)

message(
  "Traffic-counter stores: ",
  format(
    nrow(traff_locs_tbl),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "No-counter stores: ",
  format(
    nrow(no_traff_locs_tbl),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Stage 3 traffic rows: ",
  format(
    nrow(traff_tbl_all_w_missing),
    big.mark = ",",
    scientific = FALSE
  )
)

message("MODULE 01 COMPLETE")
