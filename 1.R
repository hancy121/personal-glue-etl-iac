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
# INPUT FILE VALIDATION
# CHECKS CONFIGURED PATHS BEFORE IMPORTING DATA
# DOES NOT CHANGE PRODUCTION DATA LOGIC
# =============================================================================

module_01_input_files <- c(
  previous_timestamp_file,
  previous_imputed_output_file,
  previous_cds_traffic_file,
  full_traffic_history_file,
  location_file,
  calendar_file,
  merch_positive_file,
  merch_net_file,
  missing_days_input_file,
  transaction_converter_file,
  transactions_master_file
)

missing_module_01_files <- module_01_input_files[
  !file.exists(module_01_input_files)
]

if (length(missing_module_01_files) > 0L) {
  stop(
    paste0(
      "MODULE 01 cannot start. Missing input file(s):\n",
      paste(missing_module_01_files, collapse = "\n")
    ),
    call. = FALSE
  )
}

message("All Module 01 input files are available")


# =============================================================================
# INCREMENTAL UPDATE PREAMBLE
# EXACT PRODUCTION LOGIC
# =============================================================================

print("timestamp")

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
      trans_date < timestamp_last_run
    )
}


# =============================================================================
# PREVIOUS OFFICIAL CDS TRAFFIC
# EXACT PRODUCTION LOGIC
# =============================================================================

print("traffic")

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
# EXACT PRODUCTION LOGIC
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
      grepl(
        "Z",
        location
      ),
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
# EXACT PRODUCTION LOGIC
# =============================================================================

location_tbl <- readr::read_csv(
  location_file,
  show_col_types = FALSE
) %>%
  rename(
    ssc_store_number = signet_store_no
  )

# Production temporary reopen fix for A.2498 and A.2534.
location_tbl <- location_tbl %>%
  mutate(
    store_close_date = ifelse(
      ssc_store_number == "A.2498",
      as.Date(
        lubridate::today()
      ),
      as.Date(
        store_close_date
      )
    ),
    store_close_date = ifelse(
      ssc_store_number == "A.2534",
      as.Date(
        lubridate::today()
      ),
      as.Date(
        store_close_date
      )
    )
  ) %>%
  mutate(
    store_close_date = as.Date(
      store_close_date
    )
  )


# =============================================================================
# CALENDAR DATA
# EXACT PRODUCTION LOGIC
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
    comp_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    last_week_begin = readr::col_character(),
    last_week_end = readr::col_character(),
    last_comp_date = readr::col_date(
      format = "%Y-%m-%d"
    ),
    last_two_comp_date = readr::col_character()
  ),
  show_col_types = FALSE
) %>%
  janitor::clean_names()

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
    trans_date = lubridate::ymd_hms(
      trans_date
    ) %>%
      as.Date(),
    last_comp_date = lubridate::ymd(
      last_comp_date
    ),
    last_two_comp_date = lubridate::ymd(
      last_two_comp_date
    )
  )


# =============================================================================
# TRANSACTIONS AND SALES
# EXACT PRODUCTION LOGIC
# =============================================================================

transactions <- readr::read_csv(
  merch_positive_file,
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
  select(
    -source,
    -store_num,
    -line_item_total
  )

sales <- readr::read_csv(
  merch_positive_file,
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
    -store_num,
    -transactions_cnt
  )


# =============================================================================
# MERCH NET SALES
# EXACT PRODUCTION LOGIC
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

gc()


# =============================================================================
# LOCATIONS WITH TRAFFIC
# EXACT PRODUCTION LOGIC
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
  )

traff_locs_tbl <- traff_locs_tbl %>%
  filter(
    ssc_store_number %!in%
      stores_lost_counters
  )


# =============================================================================
# LOCATIONS WITHOUT TRAFFIC
# EXACT PRODUCTION LOGIC
# =============================================================================

no_traff_locs_tbl <- location_tbl %>%
  anti_join(
    traff_locs_tbl,
    by = dplyr::join_by(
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
# EXACT PRODUCTION LOGIC
# =============================================================================

traff_tbl_all_w_missing <- readr::read_csv(
  missing_days_input_file,
  col_types = readr::cols(
    ...1 = readr::col_skip(),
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


# =============================================================================
# TRANSACTION CONVERTER
# EXACT PRODUCTION LOGIC
# =============================================================================

transaction_converter <- readRDS(
  transaction_converter_file
)


# =============================================================================
# TRANSACTIONS MASTER
# EXACT PRODUCTION LOGIC
# =============================================================================

transactions_master <- readr::read_csv(
  transactions_master_file,
  show_col_types = FALSE
)


# =============================================================================
# VALIDATE IMPORTED OBJECTS
# VALIDATION ONLY, DOES NOT MODIFY PRODUCTION DATA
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
  nrow(transactions_master) > 0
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
  all(
    file.exists(
      module_01_files
    )
  ),
  all(
    file.info(
      module_01_files
    )$size > 0
  )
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
