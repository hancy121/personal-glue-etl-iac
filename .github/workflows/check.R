
# =============================================================================
# STAGE 2: NON-COUNTER / IMPUTED TRAFFIC MODEL
# MODULE 04: COMPLETE STORE-DAY CALENDAR
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 MODULE 04 STARTED")
message("============================================================")


# =============================================================================
# 1. LOAD MODULE 00
# =============================================================================

module_00_file <- file.path(
  Sys.getenv("CODE_DIR", unset = "/opt/ml/processing/code"),
  "00_packages_and_configuration.R"
)

if (!file.exists(module_00_file)) {
  stop(
    paste0("Module 00 was not found:\n", module_00_file),
    call. = FALSE
  )
}

source(module_00_file, local = FALSE)


# =============================================================================
# 2. DATE PARSING HELPER
# =============================================================================

parse_production_date <- function(date_values, column_name) {

  if (inherits(date_values, "Date")) {
    return(as.Date(date_values))
  }

  if (inherits(date_values, "POSIXt")) {
    return(as.Date(date_values))
  }

  if (is.factor(date_values)) {
    date_values <- as.character(date_values)
  }

  if (is.numeric(date_values)) {
    stop(
      paste0(
        column_name,
        " contains numeric dates. ",
        "An explicit source-date format is required."
      ),
      call. = FALSE
    )
  }

  character_values <- trimws(as.character(date_values))

  character_values[
    character_values == ""
  ] <- NA_character_

  result <- rep(
    as.Date(NA),
    length(character_values)
  )

  valid_rows <- which(!is.na(character_values))

  if (length(valid_rows) == 0L) {
    return(result)
  }

  values <- character_values[valid_rows]

  # ISO dates and ISO timestamps
  iso_rows <- grepl(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}",
    values
  )

  if (any(iso_rows)) {

    result[valid_rows[iso_rows]] <- suppressWarnings(
      as.Date(
        substr(values[iso_rows], 1L, 10L),
        format = "%Y-%m-%d"
      )
    )

  }

  # US dates: MM/DD/YYYY
  remaining <- is.na(result[valid_rows])

  us_rows <- remaining & grepl(
    "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$",
    values
  )

  if (any(us_rows)) {

    result[valid_rows[us_rows]] <- suppressWarnings(
      as.Date(
        values[us_rows],
        format = "%m/%d/%Y"
      )
    )

  }

  # US dates: MM-DD-YYYY
  remaining <- is.na(result[valid_rows])

  us_dash_rows <- remaining & grepl(
    "^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$",
    values
  )

  if (any(us_dash_rows)) {

    result[valid_rows[us_dash_rows]] <- suppressWarnings(
      as.Date(
        values[us_dash_rows],
        format = "%m-%d-%Y"
      )
    )

  }

  # Compact dates: YYYYMMDD
  remaining <- is.na(result[valid_rows])

  compact_rows <- remaining & grepl(
    "^[0-9]{8}$",
    values
  )

  if (any(compact_rows)) {

    result[valid_rows[compact_rows]] <- suppressWarnings(
      as.Date(
        values[compact_rows],
        format = "%Y%m%d"
      )
    )

  }

  result
}


# =============================================================================
# 3. DATE VALIDATION HELPER
# =============================================================================

validate_date_column <- function(
    data,
    column_name,
    object_name,
    allow_missing = FALSE
) {

  if (!column_name %in% names(data)) {
    stop(
      paste0(
        object_name,
        " is missing date column: ",
        column_name
      ),
      call. = FALSE
    )
  }

  invalid_rows <- which(is.na(data[[column_name]]))

  if (length(invalid_rows) > 0L && !allow_missing) {

    stop(
      paste0(
        "Invalid dates found in ",
        object_name,
        "$",
        column_name,
        ". Invalid row count: ",
        length(invalid_rows),
        "."
      ),
      call. = FALSE
    )

  }

  message(
    object_name,
    "$",
    column_name,
    ": ",
    sum(!is.na(data[[column_name]])),
    " valid dates; ",
    length(invalid_rows),
    " missing dates."
  )

  invisible(TRUE)
}


# =============================================================================
# 4. INPUT AND OUTPUT DIRECTORIES
# =============================================================================

module_01_dir <- file.path(rds_output_dir, "module01")
module_02_dir <- file.path(rds_output_dir, "module02")
module_03_dir <- file.path(rds_output_dir, "module03")
module_04_dir <- file.path(rds_output_dir, "module04")

for (directory_path in c(
  module_01_dir,
  module_02_dir,
  module_03_dir
)) {

  validate_directory(
    directory_path,
    "Module 04 input directory"
  )

}

dir.create(
  module_04_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

validate_directory(
  module_04_dir,
  "Module 04 output directory"
)


# =============================================================================
# 5. INPUT FILES
# =============================================================================

input_files <- c(

  no_traff_locs_tbl = file.path(
    module_02_dir,
    "no_traff_locs_tbl.rds"
  ),

  time_dimension_tbl = file.path(
    module_01_dir,
    "time_dimension_tbl.rds"
  ),

  sales = file.path(
    module_01_dir,
    "sales.rds"
  ),

  transactions = file.path(
    module_01_dir,
    "transactions.rds"
  ),

  full_traffic_history = file.path(
    module_01_dir,
    "full_traffic_history.rds"
  ),

  location_tbl = file.path(
    module_01_dir,
    "location_tbl.rds"
  ),

  transaction_converter = file.path(
    module_03_dir,
    "transaction_converter.rds"
  )

)

for (input_name in names(input_files)) {

  validate_file(
    input_files[[input_name]],
    paste0("Module 04 input ", input_name)
  )

}


# =============================================================================
# 6. LOAD INPUT OBJECTS
# =============================================================================

no_traff_locs_tbl <- readRDS(
  input_files[["no_traff_locs_tbl"]]
)

time_dimension_tbl <- readRDS(
  input_files[["time_dimension_tbl"]]
)

sales <- readRDS(
  input_files[["sales"]]
)

transactions <- readRDS(
  input_files[["transactions"]]
)

full_traffic_history <- readRDS(
  input_files[["full_traffic_history"]]
)

location_tbl <- readRDS(
  input_files[["location_tbl"]]
)

transaction_converter <- readRDS(
  input_files[["transaction_converter"]]
)


# =============================================================================
# 7. VALIDATE INPUT OBJECTS
# =============================================================================

loaded_objects <- list(
  no_traff_locs_tbl = no_traff_locs_tbl,
  time_dimension_tbl = time_dimension_tbl,
  sales = sales,
  transactions = transactions,
  full_traffic_history = full_traffic_history,
  location_tbl = location_tbl,
  transaction_converter = transaction_converter
)

invalid_objects <- names(loaded_objects)[
  !vapply(
    loaded_objects,
    is.data.frame,
    logical(1)
  ) |
    vapply(
      loaded_objects,
      function(x) {
        if (!is.data.frame(x)) return(TRUE)
        nrow(x) == 0L
      },
      logical(1)
    )
]

if (length(invalid_objects) > 0L) {

  stop(
    paste0(
      "Module 04 received invalid or empty inputs: ",
      paste(invalid_objects, collapse = ", ")
    ),
    call. = FALSE
  )

}


# =============================================================================
# 8. REQUIRED COLUMNS
# =============================================================================

validate_required_columns(
  no_traff_locs_tbl,
  c(
    "ssc_store_number",
    "channel",
    "sub_channel",
    "banner",
    "layout",
    "store_open_date",
    "store_close_date"
  ),
  "no_traff_locs_tbl"
)

validate_required_columns(
  time_dimension_tbl,
  c(
    "trans_date",
    "fiscal_year",
    "fiscal_season",
    "fiscal_quarter",
    "fiscal_month",
    "fiscal_week",
    "fiscal_day"
  ),
  "time_dimension_tbl"
)

validate_required_columns(
  sales,
  c(
    "ssc_store_number",
    "trans_date",
    "sales"
  ),
  "sales"
)

validate_required_columns(
  transactions,
  c(
    "ssc_store_number",
    "trans_date",
    "transactions_cnt"
  ),
  "transactions"
)

validate_required_columns(
  full_traffic_history,
  c(
    "ssc_store_number",
    "date",
    "traffic_in",
    "traffic_out",
    "sales_usd",
    "sales_transactions"
  ),
  "full_traffic_history"
)

validate_required_columns(
  location_tbl,
  c(
    "ssc_store_number",
    "banner",
    "channel"
  ),
  "location_tbl"
)

validate_required_columns(
  transaction_converter,
  c(
    "banner",
    "channel",
    "sales_transactions",
    "transactions_cnt",
    "trans_ratio"
  ),
  "transaction_converter"
)


# =============================================================================
# 9. STANDARDIZE KEYS AND DATES
# =============================================================================

message("")
message("Standardizing date columns...")


no_traff_locs_tbl <- no_traff_locs_tbl %>%
  dplyr::mutate(
    ssc_store_number = trimws(
      as.character(ssc_store_number)
    ),

    store_open_date = parse_production_date(
      store_open_date,
      "no_traff_locs_tbl.store_open_date"
    ),

    store_close_date = parse_production_date(
      store_close_date,
      "no_traff_locs_tbl.store_close_date"
    )
  )


time_dimension_tbl <- time_dimension_tbl %>%
  dplyr::mutate(
    trans_date = parse_production_date(
      trans_date,
      "time_dimension_tbl.trans_date"
    )
  )


sales <- sales %>%
  dplyr::mutate(
    ssc_store_number = trimws(
      as.character(ssc_store_number)
    ),

    trans_date = parse_production_date(
      trans_date,
      "sales.trans_date"
    )
  ) %>%
  dplyr::group_by(
    ssc_store_number,
    trans_date
  ) %>%
  dplyr::summarize(
    sales = sum(
      sales,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


transactions <- transactions %>%
  dplyr::mutate(
    ssc_store_number = trimws(
      as.character(ssc_store_number)
    ),

    trans_date = parse_production_date(
      trans_date,
      "transactions.trans_date"
    )
  ) %>%
  dplyr::group_by(
    ssc_store_number,
    trans_date
  ) %>%
  dplyr::summarize(
    transactions_cnt = sum(
      transactions_cnt,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


full_traffic_history <- full_traffic_history %>%
  dplyr::mutate(
    ssc_store_number = trimws(
      as.character(ssc_store_number)
    ),

    date = parse_production_date(
      date,
      "full_traffic_history.date"
    )
  )


# =============================================================================
# 10. DETAILED DATE VALIDATION
# =============================================================================

message("")
message("Validating required dates...")

validate_date_column(
  no_traff_locs_tbl,
  "store_open_date",
  "no_traff_locs_tbl"
)

# Store close dates are allowed to be NA because currently open stores
# are assigned today's date later in the existing business logic.

validate_date_column(
  no_traff_locs_tbl,
  "store_close_date",
  "no_traff_locs_tbl",
  allow_missing = TRUE
)

validate_date_column(
  time_dimension_tbl,
  "trans_date",
  "time_dimension_tbl"
)

validate_date_column(
  sales,
  "trans_date",
  "sales"
)

validate_date_column(
  transactions,
  "trans_date",
  "transactions"
)

validate_date_column(
  full_traffic_history,
  "date",
  "full_traffic_history"
)


# =============================================================================
# 11. ONE LOCATION ROW PER STORE
# =============================================================================

location_attributes <- location_tbl %>%
  dplyr::transmute(
    ssc_store_number = trimws(
      as.character(ssc_store_number)
    ),

    banner_loc = trimws(
      as.character(banner)
    ),

    channel_loc = trimws(
      as.character(channel)
    )
  ) %>%
  dplyr::filter(
    !is.na(ssc_store_number),
    ssc_store_number != ""
  ) %>%
  dplyr::distinct(
    ssc_store_number,
    .keep_all = TRUE
  )


# =============================================================================
# 12. TRANSACTION CONVERTER
# =============================================================================

converter_for_join <- transaction_converter %>%
  dplyr::select(
    banner,
    channel,
    trans_ratio
  ) %>%
  dplyr::distinct()

if (
  anyDuplicated(
    converter_for_join[c("banner", "channel")]
  ) > 0L
) {

  stop(
    "Transaction converter contains duplicate banner-channel keys.",
    call. = FALSE
  )

}


# =============================================================================
# 13. HOLIDAY STATUS
# =============================================================================

get_holiday_status <- function(date_values) {

  normalized_dates <- as.Date(date_values)

  unique_dates <- sort(
    unique(normalized_dates)
  )

  unique_status <- vapply(
    unique_dates,

    function(date_value) {

      if (
        isTRUE(
          tis::isHoliday(
            as.Date(
              date_value,
              origin = "1970-01-01"
            )
          )
        )
      ) {
        "HOLIDAY"
      } else {
        "NON_HOLIDAY"
      }

    },

    character(1)
  )

  lookup <- stats::setNames(
    unique_status,
    as.character(unique_dates)
  )

  unname(
    lookup[as.character(normalized_dates)]
  )

}


# =============================================================================
# 14. CREATE NON-COUNTER STORE-DAY CALENDAR
# =============================================================================

message("")
message("Creating non-counter store-day calendar...")


traff_tbl_all <- no_traff_locs_tbl %>%
  dplyr::mutate(
    x = 1L
  ) %>%
  dplyr::inner_join(
    time_dimension_tbl %>%
      dplyr::mutate(x = 1L),
    by = "x",
    relationship = "many-to-many"
  ) %>%
  dplyr::mutate(
    close_date_w_fill = dplyr::if_else(
      is.na(store_close_date),
      as.Date(lubridate::today()),
      store_close_date
    )
  ) %>%
  dplyr::filter(
    trans_date >= store_open_date,
    trans_date <= close_date_w_fill,
    trans_date >= as.Date("2017-01-01")
  )


message(
  "Rows after calendar filters: ",
  format(
    nrow(traff_tbl_all),
    big.mark = ","
  )
)


# =============================================================================
# 15. JOIN SALES, TRANSACTIONS AND TRAFFIC
# =============================================================================

traff_tbl_all <- traff_tbl_all %>%

  dplyr::left_join(
    sales,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%

  dplyr::left_join(
    transactions,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%

  dplyr::left_join(
    full_traffic_history %>%
      dplyr::rename(
        trans_date = date
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%

  dplyr::left_join(
    location_attributes,
    by = "ssc_store_number"
  ) %>%

  dplyr::mutate(
    banner = dplyr::coalesce(
      as.character(banner),
      banner_loc
    ),

    channel = dplyr::coalesce(
      as.character(channel),
      channel_loc
    )
  ) %>%

  dplyr::select(
    -banner_loc,
    -channel_loc
  ) %>%

  dplyr::left_join(
    converter_for_join,
    by = c(
      "banner",
      "channel"
    )
  ) %>%

  dplyr::mutate(
    transactions_cnt = dplyr::coalesce(
      transactions_cnt,
      0
    ),

    day_of_week = lubridate::wday(
      trans_date
    )
  ) %>%

  dplyr::arrange(
    ssc_store_number,
    trans_date
  ) %>%

  dplyr::group_by(
    ssc_store_number
  ) %>%

  dplyr::mutate(
    lag7_trans = dplyr::lag(
      transactions_cnt,
      7
    ),

    lag7_zero_ind_trans = dplyr::if_else(
      is.na(lag7_trans) | lag7_trans == 0,
      "lag7_zero",
      "non_zero"
    )
  ) %>%

  dplyr::ungroup() %>%

  dplyr::group_by(
    banner,
    channel,
    trans_date
  ) %>%

  dplyr::mutate(
    avg_trans_date = mean(
      transactions_cnt
    )
  ) %>%

  dplyr::ungroup() %>%

  dplyr::arrange(
    ssc_store_number,
    trans_date
  ) %>%

  dplyr::mutate(
    record = dplyr::row_number(),

    holiday = get_holiday_status(
      trans_date
    ),

    lag7_trans = dplyr::if_else(
      is.na(lag7_trans) | lag7_trans == 0,
      dplyr::lag(avg_trans_date, 7),
      lag7_trans
    ),

    complete_day_status = "imputed",

    transactions_cnt = dplyr::if_else(
      transactions_cnt < 0 &
        !is.na(sales_transactions) &
        !is.na(trans_ratio),

      round(
        sales_transactions * trans_ratio
      ),

      transactions_cnt
    )
  ) %>%

  dplyr::select(
    record,
    dplyr::everything(),
    -x
  )


# =============================================================================
# 16. OUTPUT VALIDATION
# =============================================================================

if (nrow(traff_tbl_all) == 0L) {

  stop(
    "Module 04 produced an empty traff_tbl_all dataset.",
    call. = FALSE
  )

}

if (
  anyDuplicated(
    traff_tbl_all[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {

  stop(
    "Module 04 output contains duplicate store-date keys.",
    call. = FALSE
  )

}


# =============================================================================
# 17. SAVE MODULE 04 OUTPUT
# =============================================================================

traff_tbl_all_file <- file.path(
  module_04_dir,
  "traff_tbl_all.rds"
)

write_rds_atomic(
  traff_tbl_all,
  traff_tbl_all_file,
  "Module 04 traff_tbl_all"
)

validate_file(
  traff_tbl_all_file,
  "Module 04 traff_tbl_all"
)


# =============================================================================
# 18. MODULE SUMMARY
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 MODULE 04 COMPLETE")
message("============================================================")

message(
  "Rows: ",
  format(
    nrow(traff_tbl_all),
    big.mark = ","
  )
)

message(
  "Stores: ",
  format(
    dplyr::n_distinct(
      traff_tbl_all$ssc_store_number
    ),
    big.mark = ","
  )
)

message(
  "Date range: ",
  min(traff_tbl_all$trans_date),
  " through ",
  max(traff_tbl_all$trans_date)
)

message(
  "Output: ",
  traff_tbl_all_file
)

message("")
message("MODULE 04 FINISHED")
message("============================================================")
