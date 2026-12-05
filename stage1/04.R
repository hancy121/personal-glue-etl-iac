
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 04: COMPLETE STORE-DAY CALENDAR
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 04 STARTED")


# ==================================================
# LOAD MODULE INPUTS
# ==================================================

required_input_files <- c(
  traff_locs_tbl = file.path(rds_dir, "traff_locs_tbl.rds"),
  time_dimension_tbl = file.path(rds_dir, "time_dimension_tbl.rds"),
  sales = file.path(rds_dir, "sales.rds"),
  transactions = file.path(rds_dir, "transactions.rds"),
  avg_store_non_zero_transactions = file.path(
    rds_dir, "avg_store_non_zero_transactions.rds"
  ),
  full_traffic_history = file.path(rds_dir, "full_traffic_history.rds"),
  location_tbl = file.path(rds_dir, "location_tbl.rds"),
  transaction_converter = file.path(rds_dir, "transaction_converter.rds")
)

missing_input_files <- required_input_files[
  !file.exists(required_input_files)
]

if (length(missing_input_files) > 0L) {
  stop(
    "Module 04 input files are missing:\n",
    paste(missing_input_files, collapse = "\n"),
    call. = FALSE
  )
}

traff_locs_tbl <- readRDS(required_input_files[["traff_locs_tbl"]])
time_dimension_tbl <- readRDS(required_input_files[["time_dimension_tbl"]])
sales <- readRDS(required_input_files[["sales"]])
transactions <- readRDS(required_input_files[["transactions"]])

avg_store_non_zero_transactions <- readRDS(
  required_input_files[["avg_store_non_zero_transactions"]]
)

full_traffic_history <- readRDS(
  required_input_files[["full_traffic_history"]]
)

location_tbl <- readRDS(required_input_files[["location_tbl"]])

transaction_converter <- readRDS(
  required_input_files[["transaction_converter"]]
)


# ==================================================
# VALIDATE REQUIRED COLUMNS
# ==================================================

required_columns <- list(
  traff_locs_tbl = c(
    "ssc_store_number",
    "store_open_date",
    "store_close_date"
  ),
  time_dimension_tbl = c("trans_date"),
  sales = c("ssc_store_number", "trans_date", "sales"),
  transactions = c(
    "ssc_store_number",
    "trans_date",
    "transactions_cnt"
  ),
  avg_store_non_zero_transactions = c(
    "ssc_store_number",
    "avg_trans_non_zero"
  ),
  full_traffic_history = c(
    "ssc_store_number",
    "date",
    "traffic_out",
    "sales_transactions"
  ),
  location_tbl = c(
    "ssc_store_number",
    "banner",
    "channel"
  ),
  transaction_converter = c(
    "banner",
    "channel",
    "sales_transactions",
    "transactions_cnt",
    "trans_ratio"
  )
)

module_04_inputs <- list(
  traff_locs_tbl = traff_locs_tbl,
  time_dimension_tbl = time_dimension_tbl,
  sales = sales,
  transactions = transactions,
  avg_store_non_zero_transactions = avg_store_non_zero_transactions,
  full_traffic_history = full_traffic_history,
  location_tbl = location_tbl,
  transaction_converter = transaction_converter
)

for (object_name in names(required_columns)) {

  missing_columns <- setdiff(
    required_columns[[object_name]],
    names(module_04_inputs[[object_name]])
  )

  if (length(missing_columns) > 0L) {
    stop(
      object_name,
      " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
}


# ==================================================
# NORMALIZE DATE COLUMNS
# ==================================================

time_dimension_tbl <- time_dimension_tbl %>%
  mutate(trans_date = as.Date(trans_date))

traff_locs_tbl <- traff_locs_tbl %>%
  mutate(
    store_open_date = as.Date(store_open_date),
    store_close_date = as.Date(store_close_date)
  )

sales <- sales %>%
  mutate(trans_date = as.Date(trans_date))

transactions <- transactions %>%
  mutate(trans_date = as.Date(trans_date))

full_traffic_history <- full_traffic_history %>%
  mutate(date = as.Date(date))

if (
  anyNA(time_dimension_tbl$trans_date) ||
  anyDuplicated(time_dimension_tbl$trans_date) > 0L
) {
  stop(
    "time_dimension_tbl contains missing or duplicate calendar dates.",
    call. = FALSE
  )
}


# ==================================================
# HOLIDAY LOOKUP
# ==================================================
# Evaluate one date at a time to avoid vector-related
# errors from tis::isHoliday().
# ==================================================

holiday_dates <- sort(unique(time_dimension_tbl$trans_date))

holiday_status <- vapply(
  holiday_dates,
  function(date_value) {

    holiday_result <- tis::isHoliday(date_value)

    if (length(holiday_result) != 1L || is.na(holiday_result)) {
      stop(
        "Invalid holiday result for date: ",
        format(date_value, "%Y-%m-%d"),
        call. = FALSE
      )
    }

    if (isTRUE(holiday_result)) {
      "HOLIDAY"
    } else {
      "NON_HOLIDAY"
    }
  },
  character(1)
)

holiday_lookup <- tibble::tibble(
  trans_date = holiday_dates,
  holiday = holiday_status
)

message(
  "Holiday lookup created for ",
  format(nrow(holiday_lookup), big.mark = ","),
  " unique dates."
)


# ==================================================
# FULL CALENDAR OF TRAFFIC COUNTER STORES
# ==================================================

traff_tbl_all <- traff_locs_tbl %>%

  # Create store-date cross join.
  mutate(x = 1) %>%

  inner_join(
    time_dimension_tbl %>%
      mutate(x = 1),
    by = "x",
    relationship = "many-to-many"
  ) %>%

  # Use current date for stores without closing dates.
  mutate(
    close_date_w_fill = coalesce(
      store_close_date,
      as.Date(lubridate::today())
    )
  ) %>%

  # Join sales.
  left_join(
    sales,
    join_by(ssc_store_number, trans_date)
  ) %>%

  # Join transactions.
  left_join(
    transactions,
    join_by(ssc_store_number, trans_date)
  ) %>%

  # Estimate missing transaction counts using
  # the store's average non-zero transaction value.
  left_join(
    avg_store_non_zero_transactions,
    by = "ssc_store_number"
  ) %>%

  mutate(
    transactions_cnt = ifelse(
      sales > 0 & transactions_cnt == 0,
      sales / avg_trans_non_zero,
      transactions_cnt
    )
  ) %>%

  select(-avg_trans_non_zero) %>%

  # Join RetailNext traffic.
  left_join(
    full_traffic_history %>%
      rename(trans_date = date),
    join_by(ssc_store_number, trans_date)
  ) %>%

  # Preserve production start date.
  filter(trans_date >= as.Date("2021-02-01")) %>%

  # Join store banner and channel.
  left_join(
    location_tbl %>%
      select(ssc_store_number, banner, channel),
    by = c("ssc_store_number", "banner", "channel")
  ) %>%

  # Join transaction conversion ratio.
  left_join(
    transaction_converter %>%
      select(-sales_transactions, -transactions_cnt),
    by = c("banner", "channel")
  ) %>%

  # Preserve production missing/zero transaction logic.
  mutate(
    transactions_cnt = ifelse(
      is.na(transactions_cnt) | transactions_cnt == 0,
      0,
      transactions_cnt
    )
  ) %>%

  arrange(ssc_store_number, trans_date) %>%

  # Restrict to store operating dates.
  filter(trans_date >= store_open_date) %>%
  filter(trans_date <= close_date_w_fill) %>%

  # Weekday feature.
  mutate(
    day_of_week = lubridate::wday(trans_date)
  ) %>%

  # Seven-row traffic lag.
  group_by(ssc_store_number) %>%
  mutate(
    lag7_traff = lag(traffic_out, 7),
    lag7_zero_ind = ifelse(
      is.na(lag7_traff) | lag7_traff == 0,
      "lag7_zero",
      "non_zero"
    )
  ) %>%
  ungroup() %>%

  # Same-date average traffic by banner and channel.
  group_by(banner, channel, trans_date) %>%
  mutate(
    avg_traffic_date = mean(traffic_out)
  ) %>%
  ungroup() %>%

  arrange(ssc_store_number, trans_date) %>%

  # Record identifier.
  mutate(record = row_number()) %>%
  select(record, everything()) %>%

  # Holiday classification.
  left_join(
    holiday_lookup,
    by = "trans_date",
    relationship = "many-to-one"
  ) %>%

  # Repair negative transaction values.
  mutate(
    transactions_cnt = ifelse(
      transactions_cnt < 0,
      round(sales_transactions * trans_ratio),
      transactions_cnt
    )
  )


# ==================================================
# LAG SEVEN FIX - STEP 1
# ==================================================

lag_seven_fix <- traff_tbl_all %>%
  filter(trans_date < as.Date("2026-01-01")) %>%
  arrange(ssc_store_number, trans_date) %>%

  # Average traffic for banner and channel.
  group_by(banner, channel) %>%
  mutate(
    avg_traffic = mean(traffic_out)
  ) %>%
  ungroup() %>%

  # Average traffic for each store.
  group_by(ssc_store_number) %>%
  mutate(
    traffic_out_store_avg = mean(traffic_out)
  ) %>%
  ungroup() %>%

  select(
    ssc_store_number,
    trans_date,
    avg_traffic,
    traffic_out_store_avg
  )


# ==================================================
# LAG SEVEN FIX - STEP 2
# ==================================================

traff_tbl_all <- traff_tbl_all %>%
  left_join(
    lag_seven_fix,
    by = c("ssc_store_number", "trans_date")
  ) %>%

  mutate(
    lag7_traff = ifelse(
      is.na(lag7_traff) |
        lag7_traff == 0 |
        lag7_traff == "NA",
      lag(avg_traffic_date - (traffic_out_store_avg - avg_traffic), 7),
      lag7_traff
    )
  ) %>%

  mutate(
    lag7_traff = ifelse(
      is.na(lag7_traff),
      0,
      lag7_traff
    )
  ) %>%

  select(-avg_traffic, -traffic_out_store_avg)


# ==================================================
# AVERAGE TRAFFIC BY DAY OF WEEK
# ==================================================

avg_traffic_dow_tbl <- traff_tbl_all %>%

  group_by(
    ssc_store_number,
    fiscal_year,
    fiscal_month,
    day_of_week
  ) %>%

  summarize(
    traffic_out = sum(traffic_out),
    fisc_wk = min(fiscal_week),
    .groups = "drop"
  ) %>%

  arrange(
    ssc_store_number,
    fiscal_year,
    fisc_wk
  ) %>%

  pivot_wider(
    names_from = day_of_week,
    values_from = traffic_out
  ) %>%

  janitor::clean_names() %>%

  ungroup() %>%

  group_by(ssc_store_number) %>%

  mutate(
    `1` = (
      lag(x1, 3) + lag(x1, 4) + lag(x1, 5) +
        lag(x1, 6) + lag(x1, 7) + lag(x1, 8)
    ) / 6,

    `2` = (
      lag(x2, 3) + lag(x2, 4) + lag(x2, 5) +
        lag(x2, 6) + lag(x2, 7) + lag(x2, 8)
    ) / 6,

    `3` = (
      lag(x3, 3) + lag(x3, 4) + lag(x3, 5) +
        lag(x3, 6) + lag(x3, 7) + lag(x3, 8)
    ) / 6,

    `4` = (
      lag(x4, 3) + lag(x4, 4) + lag(x4, 5) +
        lag(x4, 6) + lag(x4, 7) + lag(x4, 8)
    ) / 6,

    `5` = (
      lag(x5, 3) + lag(x5, 4) + lag(x5, 5) +
        lag(x5, 6) + lag(x5, 7) + lag(x5, 8)
    ) / 6,

    `6` = (
      lag(x6, 3) + lag(x6, 4) + lag(x6, 5) +
        lag(x6, 6) + lag(x6, 7) + lag(x6, 8)
    ) / 6,

    `7` = (
      lag(x7, 3) + lag(x7, 4) + lag(x7, 5) +
        lag(x7, 6) + lag(x7, 7) + lag(x7, 8)
    ) / 6
  ) %>%

  ungroup() %>%

  select(-x1, -x2, -x3, -x4, -x5, -x6, -x7) %>%

  pivot_longer(
    cols = c(`1`, `2`, `3`, `4`, `5`, `6`, `7`),
    names_to = "day_of_week"
  ) %>%

  mutate(
    day_of_week = as.numeric(day_of_week)
  ) %>%

  ungroup() %>%

  group_by(
    ssc_store_number,
    fiscal_year,
    fiscal_month
  ) %>%

  mutate(
    total = sum(value),
    avg_traffic_dow = value / total * 100
  ) %>%

  select(-value, -total, -fisc_wk)


# ==================================================
# JOIN AVERAGE TRAFFIC BY DAY OF WEEK
# ==================================================

traff_tbl_all <- traff_tbl_all %>%
  left_join(
    avg_traffic_dow_tbl,
    by = c(
      "ssc_store_number",
      "fiscal_year",
      "fiscal_month",
      "day_of_week"
    )
  ) %>%
  distinct()


# ==================================================
# FINAL DATA CLEANING
# ==================================================

# Replace NA values in numeric columns with zero.
numeric_cols <- sapply(traff_tbl_all, is.numeric)

traff_tbl_all[numeric_cols][
  is.na(traff_tbl_all[numeric_cols])
] <- 0

# Preserve production fiscal-year filter.
traff_tbl_all <- traff_tbl_all %>%
  filter(fiscal_year >= 2020)


# ==================================================
# VALIDATE MODULE 04 OUTPUT
# ==================================================

if (nrow(traff_tbl_all) == 0L) {
  stop(
    "Module 04 produced an empty traff_tbl_all dataset.",
    call. = FALSE
  )
}

required_output_columns <- c(
  "record",
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "transactions_cnt",
  "day_of_week",
  "lag7_traff",
  "lag7_zero_ind",
  "avg_traffic_date",
  "avg_traffic_dow",
  "holiday"
)

missing_output_columns <- setdiff(
  required_output_columns,
  names(traff_tbl_all)
)

if (length(missing_output_columns) > 0L) {
  stop(
    "Module 04 output is missing columns: ",
    paste(missing_output_columns, collapse = ", "),
    call. = FALSE
  )
}


# ==================================================
# SAVE MODULE 04 OUTPUT
# ==================================================

dir.create(
  rds_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

traff_tbl_all_file <- file.path(
  rds_dir,
  "traff_tbl_all.rds"
)

saveRDS(
  traff_tbl_all,
  traff_tbl_all_file,
  compress = TRUE
)

if (
  !file.exists(traff_tbl_all_file) ||
    file.info(traff_tbl_all_file)$size <= 0
) {
  stop(
    "Module 04 output was not saved correctly: ",
    traff_tbl_all_file,
    call. = FALSE
  )
}


# ==================================================
# MODULE 04 SUMMARY
# ==================================================

holiday_summary <- traff_tbl_all %>%
  count(holiday, name = "rows")

message("")
message("========================================")
message("MODULE 04 COMPLETE")
message("========================================")

message(
  "Rows: ",
  format(nrow(traff_tbl_all), big.mark = ",")
)

message(
  "Unique stores: ",
  format(
    n_distinct(traff_tbl_all$ssc_store_number),
    big.mark = ","
  )
)

message(
  "Date range: ",
  min(traff_tbl_all$trans_date),
  " through ",
  max(traff_tbl_all$trans_date)
)

message("Holiday summary:")
print(holiday_summary)

message("Output: ", traff_tbl_all_file)

message(
  "Output bytes: ",
  file.info(traff_tbl_all_file)$size
)
