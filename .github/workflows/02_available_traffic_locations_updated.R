
# =============================================================================
# STAGE 2: NON-COUNTER / IMPUTED TRAFFIC MODEL
# MODULE 01: DATA IMPORT AND PREPROCESSING
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 MODULE 01 STARTED")
message("============================================================")


# =============================================================================
# 1. LOAD MODULE 00 CONFIGURATION
# =============================================================================

module_00_file <- file.path(
  Sys.getenv(
    "CODE_DIR",
    unset = "/opt/ml/processing/code"
  ),
  "00_packages_and_configuration.R"
)

if (!file.exists(module_00_file)) {
  stop(
    paste0(
      "Module 00 was not found:\n",
      module_00_file
    ),
    call. = FALSE
  )
}

source(
  module_00_file,
  local = FALSE
)


# =============================================================================
# 2. MODULE 01 OUTPUT DIRECTORY
# =============================================================================

module_01_output_dir <- file.path(
  rds_output_dir,
  "module01"
)

dir.create(
  module_01_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

validate_directory(
  module_01_output_dir,
  "Module 01 output directory"
)


# =============================================================================
# 3. INPUT FILE CONFIGURATION
# =============================================================================

input_files <- c(
  traffic = full_traffic_history_file,
  location = location_file,
  calendar = time_dimension_file,
  merch_positive = sales_transactions_positive_file,
  stage1_traffic = stage1_final_traffic_file
)

missing_input_files <- input_files[
  !file.exists(input_files)
]

if (length(missing_input_files) > 0L) {
  stop(
    paste0(
      "Module 01 input files are missing:\n",
      paste(
        missing_input_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

for (input_name in names(input_files)) {
  validate_file(
    input_files[[input_name]],
    paste("Module 01 input:", input_name)
  )
}


# =============================================================================
# 4. OUTPUT FILE CONFIGURATION
# =============================================================================

full_traffic_history_rds <- file.path(
  module_01_output_dir,
  "full_traffic_history.rds"
)

location_tbl_rds <- file.path(
  module_01_output_dir,
  "location_tbl.rds"
)

time_dimension_tbl_rds <- file.path(
  module_01_output_dir,
  "time_dimension_tbl.rds"
)

transactions_rds <- file.path(
  module_01_output_dir,
  "transactions.rds"
)

sales_rds <- file.path(
  module_01_output_dir,
  "sales.rds"
)

stage1_traffic_rds <- file.path(
  module_01_output_dir,
  "stage1_traffic.rds"
)


# =============================================================================
# 5. TRAFFIC HISTORY
# =============================================================================

message("Reading traffic history...")

full_traffic_history <- readr::read_csv(
  input_files[["traffic"]],
  col_types = readr::cols(
    Date = readr::col_date(format = "%Y-%m-%d")
  ),
  show_col_types = FALSE
) %>%
  dplyr::distinct() %>%
  dplyr::group_by(
    Location,
    Date
  ) %>%
  dplyr::summarize(
    Traffic_In = sum(
      Traffic_In,
      na.rm = TRUE
    ),
    Traffic_Out = sum(
      Traffic_Out,
      na.rm = TRUE
    ),
    Sales__USD_ = sum(
      Sales__USD_,
      na.rm = TRUE
    ),
    Sales_Transactions = sum(
      Sales_Transactions,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  janitor::clean_names() %>%
  dplyr::mutate(
    store = stringr::str_replace_all(
      location,
      "([A-Z])",
      ""
    ) %>%
      as.numeric() %>%
      as.character(),

    source = base::ifelse(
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
    traffic_in = sum(
      traffic_in,
      na.rm = TRUE
    ),
    traffic_out = sum(
      traffic_out,
      na.rm = TRUE
    ),
    sales_usd = sum(
      sales_usd,
      na.rm = TRUE
    ),
    sales_transactions = sum(
      sales_transactions,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


# =============================================================================
# 6. LOCATION DATA
# =============================================================================

message("Reading location data...")

location_tbl <- readr::read_csv(
  input_files[["location"]],
  show_col_types = FALSE
) %>%
  dplyr::rename(
    ssc_store_number = signet_store_no
  ) %>%
  dplyr::mutate(
    store_open_date = as.Date(store_open_date),
    store_close_date = as.Date(store_close_date)
  )


# =============================================================================
# 7. PRODUCTION TEMPORARY REOPENING CORRECTIONS
# =============================================================================
#
# Preserve existing production corrections.
# A.2498 and A.2534 are temporarily reopened.
#
# =============================================================================

location_tbl <- location_tbl %>%
  dplyr::mutate(
    store_close_date = dplyr::case_when(

      ssc_store_number == "A.2498" ~
        as.Date(lubridate::today()),

      ssc_store_number == "A.2534" ~
        as.Date(lubridate::today()),

      TRUE ~ store_close_date

    )
  )


# =============================================================================
# 8. CALENDAR DATA
# =============================================================================

message("Reading fiscal calendar...")

time_dimension_tbl <- readr::read_csv(
  input_files[["calendar"]],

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
  janitor::clean_names() %>%
  dplyr::filter(
    fiscal_year >= 2017
  ) %>%
  dplyr::select(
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
  dplyr::mutate(
    trans_date = as.Date(
      lubridate::ymd_hms(
        trans_date,
        quiet = TRUE
      )
    ),

    comp_date = as.Date(
      lubridate::ymd(
        comp_date,
        quiet = TRUE
      )
    ),

    last_comp_date = as.Date(
      lubridate::ymd(
        last_comp_date,
        quiet = TRUE
      )
    ),

    last_two_comp_date = as.Date(
      lubridate::ymd(
        last_two_comp_date,
        quiet = TRUE
      )
    )
  )


# =============================================================================
# 9. SALES AND TRANSACTIONS
# =============================================================================

message("Reading sales and transactions...")

merch_positive <- readr::read_csv(
  input_files[["merch_positive"]],
  show_col_types = FALSE
) %>%
  janitor::clean_names() %>%
  dplyr::mutate(
    trans_date = as.Date(trans_date),

    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  )


# TRANSACTIONS

transactions <- merch_positive %>%
  dplyr::select(
    -source,
    -store_num,
    -line_item_total
  )


# SALES

sales <- merch_positive %>%
  dplyr::rename(
    sales = line_item_total
  ) %>%
  dplyr::select(
    -source,
    -store_num,
    -transactions_cnt
  )


rm(merch_positive)


# =============================================================================
# 10. STAGE 1 FINAL TRAFFIC DATA
# =============================================================================

message("Reading Stage 1 final traffic dataset...")

stage1_traffic <- readr::read_csv(
  input_files[["stage1_traffic"]],
  show_col_types = FALSE
)


# =============================================================================
# 11. VALIDATE REQUIRED COLUMNS
# =============================================================================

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
  "Full traffic history"
)

validate_required_columns(
  location_tbl,
  c(
    "ssc_store_number",
    "location_type",
    "banner",
    "channel",
    "store_open_date",
    "store_close_date"
  ),
  "Location table"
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
  "Time dimension table"
)

validate_required_columns(
  transactions,
  c(
    "ssc_store_number",
    "trans_date",
    "transactions_cnt"
  ),
  "Transactions"
)

validate_required_columns(
  sales,
  c(
    "ssc_store_number",
    "trans_date",
    "sales"
  ),
  "Sales"
)


# =============================================================================
# 12. VALIDATE OUTPUT OBJECTS
# =============================================================================

module_outputs <- list(

  full_traffic_history =
    full_traffic_history,

  location_tbl =
    location_tbl,

  time_dimension_tbl =
    time_dimension_tbl,

  transactions =
    transactions,

  sales =
    sales,

  stage1_traffic =
    stage1_traffic

)

empty_outputs <- names(module_outputs)[
  vapply(
    module_outputs,
    function(x) {
      is.null(x) || nrow(x) == 0L
    },
    logical(1)
  )
]

if (length(empty_outputs) > 0L) {
  stop(
    paste0(
      "Module 01 produced empty objects: ",
      paste(
        empty_outputs,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# 13. SAVE MODULE 01 OUTPUTS
# =============================================================================
#
# All intermediate artifacts belong under:
#
# OUTPUT_DIR/rds/module01/
#
# Never write intermediate artifacts into model/.
#
# =============================================================================

module_output_files <- list(

  full_traffic_history =
    full_traffic_history_rds,

  location_tbl =
    location_tbl_rds,

  time_dimension_tbl =
    time_dimension_tbl_rds,

  transactions =
    transactions_rds,

  sales =
    sales_rds,

  stage1_traffic =
    stage1_traffic_rds

)


message("Saving Module 01 outputs...")

for (output_name in names(module_outputs)) {

  write_rds_atomic(
    object = module_outputs[[output_name]],

    output_file = module_output_files[[output_name]],

    object_description = paste(
      "Module 01",
      output_name
    )
  )

}


# =============================================================================
# 14. FINAL OUTPUT VALIDATION
# =============================================================================

for (output_name in names(module_output_files)) {

  validate_file(
    module_output_files[[output_name]],
    paste(
      "Module 01 output",
      output_name
    )
  )

}


# =============================================================================
# 15. MODULE SUMMARY
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 MODULE 01 COMPLETED SUCCESSFULLY")
message("============================================================")

message(
  "Traffic rows: ",
  format(
    nrow(full_traffic_history),
    big.mark = ","
  )
)

message(
  "Location rows: ",
  format(
    nrow(location_tbl),
    big.mark = ","
  )
)

message(
  "Calendar rows: ",
  format(
    nrow(time_dimension_tbl),
    big.mark = ","
  )
)

message(
  "Transaction rows: ",
  format(
    nrow(transactions),
    big.mark = ","
  )
)

message(
  "Sales rows: ",
  format(
    nrow(sales),
    big.mark = ","
  )
)

message(
  "Stage 1 traffic rows: ",
  format(
    nrow(stage1_traffic),
    big.mark = ","
  )
)

message("")
message(
  "Output directory: ",
  module_01_output_dir
)

message("")
message("Generated artifacts:")

for (output_file in module_output_files) {
  message(" - ", output_file)
}

message("")
message("============================================================")
message("MODULE 01 FINISHED")
message("============================================================")
