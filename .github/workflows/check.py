# =============================================================================
# STAGE 4: FEATURE ENGINEERING FOR IMPUTED TRAFFIC SCORING
# MODULE 02
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 02 STARTED")


# =============================================================================
# SAFE HOLIDAY CLASSIFICATION
# =============================================================================

create_safe_holiday <- function(
  date_values
) {

  if (!inherits(date_values, "Date")) {
    stop(
      paste0(
        "trans_date must have class Date. Found: ",
        paste(
          class(date_values),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  if (length(date_values) == 0L) {
    stop(
      "Cannot create holiday feature for zero rows.",
      call. = FALSE
    )
  }

  if (any(is.na(date_values))) {
    stop(
      paste0(
        "Cannot create holiday feature because ",
        sum(is.na(date_values)),
        " trans_date values are missing."
      ),
      call. = FALSE
    )
  }

  distinct_dates <- sort(
    unique(date_values)
  )

  holiday_lookup <- vapply(
    seq_along(distinct_dates),
    function(index) {
      current_date <- distinct_dates[index]

      if (
        isTRUE(
          tis::isHoliday(current_date)
        )
      ) {
        "HOLIDAY"
      } else {
        "NON_HOLIDAY"
      }
    },
    character(1)
  )

  names(holiday_lookup) <- format(
    distinct_dates,
    "%Y-%m-%d"
  )

  holiday_values <- unname(
    holiday_lookup[
      format(
        date_values,
        "%Y-%m-%d"
      )
    ]
  )

  if (any(is.na(holiday_values))) {
    stop(
      "Holiday assignment produced missing values.",
      call. = FALSE
    )
  }

  holiday_values
}


# =============================================================================
# ENSURE WEEKDAY COLUMNS EXIST
# =============================================================================

ensure_weekday_columns <- function(
  wide_data
) {

  for (day_number in 1:7) {
    column_name <- paste0(
      "x",
      day_number
    )

    if (!column_name %in% names(wide_data)) {
      wide_data[[column_name]] <- NA_real_
    }
  }

  wide_data
}


# =============================================================================
# LOAD MODULE 01 OUTPUTS
# =============================================================================

full_traffic_history <- readRDS(
  file.path(
    rds_dir,
    "full_traffic_history.rds"
  )
)

location_tbl <- readRDS(
  file.path(
    rds_dir,
    "location_tbl.rds"
  )
)

time_dimension_tbl <- readRDS(
  file.path(
    rds_dir,
    "time_dimension_tbl.rds"
  )
)

transactions <- readRDS(
  file.path(
    rds_dir,
    "transactions.rds"
  )
)

sales <- readRDS(
  file.path(
    rds_dir,
    "sales.rds"
  )
)

no_traff_locs_tbl <- readRDS(
  file.path(
    rds_dir,
    "no_traff_locs_tbl.rds"
  )
)

traff_tbl_all_w_missing <- readRDS(
  file.path(
    rds_dir,
    "traff_tbl_all_w_missing.rds"
  )
)

transaction_converter <- readRDS(
  file.path(
    rds_dir,
    "transaction_converter.rds"
  )
)

transactions_master <- readRDS(
  file.path(
    rds_dir,
    "transactions_master.rds"
  )
)


# =============================================================================
# VALIDATE REQUIRED INPUTS
# =============================================================================

stopifnot(
  is.data.frame(full_traffic_history),
  is.data.frame(location_tbl),
  is.data.frame(time_dimension_tbl),
  is.data.frame(transactions),
  is.data.frame(sales),
  is.data.frame(no_traff_locs_tbl),
  is.data.frame(traff_tbl_all_w_missing),
  is.data.frame(transaction_converter),
  is.data.frame(transactions_master),
  nrow(time_dimension_tbl) > 0,
  nrow(no_traff_locs_tbl) > 0,
  nrow(traff_tbl_all_w_missing) > 0
)

if (!inherits(time_dimension_tbl$trans_date, "Date")) {
  stop(
    "Module 01 calendar trans_date is not a Date.",
    call. = FALSE
  )
}

if (any(is.na(time_dimension_tbl$trans_date))) {
  stop(
    paste0(
      "Module 01 calendar contains ",
      sum(is.na(time_dimension_tbl$trans_date)),
      " missing trans_date values."
    ),
    call. = FALSE
  )
}


# =============================================================================
# FULL CALENDAR FOR NON-TRAFFIC LOCATIONS
# =============================================================================

traff_tbl_all <- no_traff_locs_tbl %>%
  mutate(
    x = 1L
  ) %>%
  inner_join(
    time_dimension_tbl %>%
      mutate(
        x = 1L
      ),
    by = "x",
    relationship = "many-to-many"
  ) %>%
  select(
    -x
  ) %>%
  mutate(
    store_open_date = base::as.Date(
      store_open_date
    ),
    store_close_date = base::as.Date(
      store_close_date
    ),
    close_date_w_fill = dplyr::coalesce(
      store_close_date,
      base::Sys.Date()
    )
  ) %>%
  left_join(
    sales,
    join_by(
      ssc_store_number,
      trans_date
    )
  ) %>%
  left_join(
    transactions,
    join_by(
      ssc_store_number,
      trans_date
    )
  ) %>%
  left_join(
    full_traffic_history %>%
      rename(
        trans_date = date
      ),
    join_by(
      ssc_store_number,
      trans_date
    )
  ) %>%
  arrange(
    ssc_store_number,
    trans_date
  ) %>%
  filter(
    trans_date >= store_open_date,
    trans_date <= close_date_w_fill,
    trans_date >= base::as.Date(
      "2017-01-01"
    )
  ) %>%
  left_join(
    location_tbl %>%
      select(
        ssc_store_number,
        banner,
        channel
      ),
    by = "ssc_store_number",
    suffix = c(
      "",
      ".loc"
    )
  ) %>%
  mutate(
    banner = dplyr::coalesce(
      banner,
      banner.loc
    ),
    channel = dplyr::coalesce(
      channel,
      channel.loc
    )
  ) %>%
  select(
    -banner.loc,
    -channel.loc
  ) %>%
  left_join(
    transaction_converter %>%
      select(
        -sales_transactions,
        -transactions_cnt
      ),
    by = c(
      "banner",
      "channel"
    )
  ) %>%
  mutate(
    transactions_cnt = ifelse(
      is.na(transactions_cnt) |
        transactions_cnt == 0,
      0,
      transactions_cnt
    ),
    day_of_week = lubridate::wday(
      trans_date
    ),
    transactions_cnt = ifelse(
      is.na(transactions_cnt),
      0,
      transactions_cnt
    )
  ) %>%
  group_by(
    ssc_store_number
  ) %>%
  mutate(
    lag7_trans = lag(
      transactions_cnt,
      7
    ),
    lag7_zero_ind_trans = ifelse(
      is.na(lag7_trans) |
        lag7_trans == 0,
      "lag7_zero",
      "non_zero"
    )
  ) %>%
  ungroup() %>%
  arrange(
    banner,
    channel,
    ssc_store_number,
    trans_date
  ) %>%
  group_by(
    banner,
    channel,
    trans_date
  ) %>%
  mutate(
    avg_trans_date = mean(
      transactions_cnt
    )
  ) %>%
  ungroup() %>%
  arrange(
    ssc_store_number,
    trans_date
  ) %>%
  mutate(
    record = row_number()
  ) %>%
  select(
    record,
    everything()
  )

if (nrow(traff_tbl_all) == 0L) {
  stop(
    "Store-calendar feature construction produced zero rows.",
    call. = FALSE
  )
}


# =============================================================================
# HOLIDAY AND ORIGINAL TRANSACTION FEATURES
# =============================================================================

holiday_values <- create_safe_holiday(
  traff_tbl_all$trans_date
)

traff_tbl_all <- traff_tbl_all %>%
  mutate(
    holiday = holiday_values,
    lag7_trans = ifelse(
      is.na(lag7_trans) |
        lag7_trans == 0,
      lag(
        avg_trans_date,
        7
      ),
      lag7_trans
    ),
    complete_day_status = "imputed",
    transactions_cnt = ifelse(
      transactions_cnt < 0,
      round(
        sales_transactions *
          trans_ratio
      ),
      transactions_cnt
    )
  )

message(
  "Holiday rows: ",
  sum(
    traff_tbl_all$holiday == "HOLIDAY"
  )
)

message(
  "Non-holiday rows: ",
  sum(
    traff_tbl_all$holiday == "NON_HOLIDAY"
  )
)

rm(holiday_values)
rm(full_traffic_history)
gc()


# =============================================================================
# NON-COUNTER AVERAGE TRANSACTIONS BY DAY OF WEEK
# =============================================================================

avg_trans_dow_wide <- traff_tbl_all %>%
  group_by(
    ssc_store_number,
    fiscal_year,
    fiscal_month,
    day_of_week
  ) %>%
  summarize(
    transactions_cnt = sum(
      transactions_cnt
    ),
    fisc_wk = min(
      fiscal_week
    ),
    .groups = "drop"
  ) %>%
  arrange(
    ssc_store_number,
    fiscal_year,
    fisc_wk
  ) %>%
  pivot_wider(
    names_from = day_of_week,
    values_from = transactions_cnt
  ) %>%
  janitor::clean_names() %>%
  ensure_weekday_columns()

avg_trans_dow_tbl <- avg_trans_dow_wide %>%
  group_by(
    ssc_store_number
  ) %>%
  mutate(
    `1` = (
      lag(x1, 3) +
        lag(x1, 4) +
        lag(x1, 5) +
        lag(x1, 6) +
        lag(x1, 7) +
        lag(x1, 8)
    ) / 6,
    `2` = (
      lag(x2, 3) +
        lag(x2, 4) +
        lag(x2, 5) +
        lag(x2, 6) +
        lag(x2, 7) +
        lag(x2, 8)
    ) / 6,
    `3` = (
      lag(x3, 3) +
        lag(x3, 4) +
        lag(x3, 5) +
        lag(x3, 6) +
        lag(x3, 7) +
        lag(x3, 8)
    ) / 6,
    `4` = (
      lag(x4, 3) +
        lag(x4, 4) +
        lag(x4, 5) +
        lag(x4, 6) +
        lag(x4, 7) +
        lag(x4, 8)
    ) / 6,
    `5` = (
      lag(x5, 3) +
        lag(x5, 4) +
        lag(x5, 5) +
        lag(x5, 6) +
        lag(x5, 7) +
        lag(x5, 8)
    ) / 6,
    `6` = (
      lag(x6, 3) +
        lag(x6, 4) +
        lag(x6, 5) +
        lag(x6, 6) +
        lag(x6, 7) +
        lag(x6, 8)
    ) / 6,
    `7` = (
      lag(x7, 3) +
        lag(x7, 4) +
        lag(x7, 5) +
        lag(x7, 6) +
        lag(x7, 7) +
        lag(x7, 8)
    ) / 6
  ) %>%
  ungroup() %>%
  select(
    -x1,
    -x2,
    -x3,
    -x4,
    -x5,
    -x6,
    -x7
  ) %>%
  pivot_longer(
    cols = c(
      `1`,
      `2`,
      `3`,
      `4`,
      `5`,
      `6`,
      `7`
    ),
    names_to = "day_of_week"
  ) %>%
  mutate(
    day_of_week = as.numeric(
      day_of_week
    )
  ) %>%
  group_by(
    ssc_store_number,
    fiscal_year,
    fiscal_month
  ) %>%
  mutate(
    total = sum(value),
    avg_trans_dow = value /
      total *
      100
  ) %>%
  select(
    -value,
    -total,
    -fisc_wk
  ) %>%
  distinct()

rm(avg_trans_dow_wide)

traff_tbl_all <- traff_tbl_all %>%
  left_join(
    avg_trans_dow_tbl,
    by = c(
      "ssc_store_number",
      "fiscal_year",
      "fiscal_month",
      "day_of_week"
    )
  )

numeric_cols <- sapply(
  traff_tbl_all,
  is.numeric
)

traff_tbl_all[numeric_cols][
  is.na(
    traff_tbl_all[numeric_cols]
  )
] <- 0

traff_tbl_all <- traff_tbl_all %>%
  filter(
    fiscal_year >= 2020
  )


# =============================================================================
# REWORK TRAFFIC-COUNTER DATASET
# =============================================================================

rm(
  transactions,
  sales,
  time_dimension_tbl
)

gc()

avg_trans_dow_tc_wide <- traff_tbl_all_w_missing %>%
  group_by(
    ssc_store_number,
    fiscal_year,
    fiscal_month,
    day_of_week
  ) %>%
  summarize(
    transactions_cnt = sum(
      transactions_cnt
    ),
    fisc_wk = min(
      fiscal_week
    ),
    .groups = "drop"
  ) %>%
  arrange(
    ssc_store_number,
    fiscal_year,
    fisc_wk
  ) %>%
  pivot_wider(
    names_from = day_of_week,
    values_from = transactions_cnt
  ) %>%
  janitor::clean_names() %>%
  ensure_weekday_columns()

avg_trans_dow_tc_locs_tbl <- avg_trans_dow_tc_wide %>%
  group_by(
    ssc_store_number
  ) %>%
  mutate(
    `1` = (
      lag(x1, 3) +
        lag(x1, 4) +
        lag(x1, 5) +
        lag(x1, 6) +
        lag(x1, 7) +
        lag(x1, 8)
    ) / 6,
    `2` = (
      lag(x2, 3) +
        lag(x2, 4) +
        lag(x2, 5) +
        lag(x2, 6) +
        lag(x2, 7) +
        lag(x2, 8)
    ) / 6,
    `3` = (
      lag(x3, 3) +
        lag(x3, 4) +
        lag(x3, 5) +
        lag(x3, 6) +
        lag(x3, 7) +
        lag(x3, 8)
    ) / 6,
    `4` = (
      lag(x4, 3) +
        lag(x4, 4) +
        lag(x4, 5) +
        lag(x4, 6) +
        lag(x4, 7) +
        lag(x4, 8)
    ) / 6,
    `5` = (
      lag(x5, 3) +
        lag(x5, 4) +
        lag(x5, 5) +
        lag(x5, 6) +
        lag(x5, 7) +
        lag(x5, 8)
    ) / 6,
    `6` = (
      lag(x6, 3) +
        lag(x6, 4) +
        lag(x6, 5) +
        lag(x6, 6) +
        lag(x6, 7) +
        lag(x6, 8)
    ) / 6,
    `7` = (
      lag(x7, 3) +
        lag(x7, 4) +
        lag(x7, 5) +
        lag(x7, 6) +
        lag(x7, 7) +
        lag(x7, 8)
    ) / 6
  ) %>%
  ungroup() %>%
  select(
    -x1,
    -x2,
    -x3,
    -x4,
    -x5,
    -x6,
    -x7
  ) %>%
  pivot_longer(
    cols = c(
      `1`,
      `2`,
      `3`,
      `4`,
      `5`,
      `6`,
      `7`
    ),
    names_to = "day_of_week"
  ) %>%
  mutate(
    day_of_week = as.numeric(
      day_of_week
    )
  ) %>%
  group_by(
    ssc_store_number,
    fiscal_year,
    fiscal_month
  ) %>%
  mutate(
    total = sum(value),
    avg_trans_dow = value /
      total *
      100
  ) %>%
  select(
    -value,
    -total,
    -fisc_wk
  ) %>%
  distinct()

rm(avg_trans_dow_tc_wide)


# =============================================================================
# CREATE COUNTER TRANSACTION FEATURE DATASET
# =============================================================================

traff_tbl_all_w_missing_trans <- traff_tbl_all_w_missing %>%
  select(
    -any_of(
      c(
        "min_date",
        "max_date",
        "avg_traffic_dow",
        "avg_traffic_date",
        "lag7_traff"
      )
    )
  ) %>%
  rename(
    lag7_zero_ind_trans =
      lag7_zero_ind
  ) %>%
  group_by(
    ssc_store_number
  ) %>%
  mutate(
    lag7_trans = lag(
      transactions_cnt,
      7
    )
  ) %>%
  ungroup() %>%
  left_join(
    avg_trans_dow_tc_locs_tbl,
    by = c(
      "ssc_store_number",
      "fiscal_year",
      "fiscal_month",
      "day_of_week"
    )
  ) %>%
  arrange(
    banner,
    channel,
    ssc_store_number,
    trans_date
  ) %>%
  group_by(
    banner,
    channel,
    trans_date
  ) %>%
  mutate(
    avg_trans_date = mean(
      transactions_cnt
    )
  ) %>%
  ungroup()

numeric_cols <- sapply(
  traff_tbl_all_w_missing_trans,
  is.numeric
)

traff_tbl_all_w_missing_trans[numeric_cols][
  is.na(
    traff_tbl_all_w_missing_trans[numeric_cols]
  )
] <- 0


# =============================================================================
# AVERAGE TRAFFIC BY DAY
# =============================================================================

avg_traffic_day <- traff_tbl_all_w_missing %>%
  group_by(
    banner,
    channel,
    trans_date
  ) %>%
  summarize(
    avg_traffic_day = mean(
      traffic_out
    ),
    .groups = "drop"
  )


# =============================================================================
# ZERO-TRANSACTION ROWS
# =============================================================================

traff_tbl_all_w_missing_no_trans <-
  traff_tbl_all_w_missing_trans %>%
  filter(
    transactions_cnt == 0
  )

traff_tbl_all_w_missing_trans <-
  traff_tbl_all_w_missing_trans %>%
  anti_join(
    traff_tbl_all_w_missing_no_trans,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )


# =============================================================================
# VALIDATE OUTPUTS
# =============================================================================

stopifnot(
  is.data.frame(traff_tbl_all),
  is.data.frame(traff_tbl_all_w_missing_trans),
  is.data.frame(traff_tbl_all_w_missing_no_trans),
  is.data.frame(avg_traffic_day),
  nrow(traff_tbl_all) > 0,
  nrow(traff_tbl_all_w_missing_trans) > 0
)

message(
  "Non-traffic location rows: ",
  format(
    nrow(traff_tbl_all),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Traffic-counter rows: ",
  format(
    nrow(traff_tbl_all_w_missing_trans),
    big.mark = ",",
    scientific = FALSE
  )
)

message(
  "Zero-transaction traffic-counter rows: ",
  format(
    nrow(traff_tbl_all_w_missing_no_trans),
    big.mark = ",",
    scientific = FALSE
  )
)


# =============================================================================
# SAVE REQUIRED FEATURE DATASETS
# =============================================================================

saveRDS(
  traff_tbl_all,
  file.path(
    rds_dir,
    "traff_tbl_all.rds"
  )
)

saveRDS(
  traff_tbl_all_w_missing_trans,
  file.path(
    rds_dir,
    "traff_tbl_all_w_missing_trans.rds"
  )
)

saveRDS(
  traff_tbl_all_w_missing_no_trans,
  file.path(
    rds_dir,
    "traff_tbl_all_w_missing_no_trans.rds"
  )
)

saveRDS(
  avg_traffic_day,
  file.path(
    rds_dir,
    "avg_traffic_day.rds"
  )
)


# =============================================================================
# CONFIRM REQUIRED FILES
# =============================================================================

module_02_files <- file.path(
  rds_dir,
  c(
    "traff_tbl_all.rds",
    "traff_tbl_all_w_missing_trans.rds",
    "traff_tbl_all_w_missing_no_trans.rds",
    "avg_traffic_day.rds"
  )
)

stopifnot(
  all(file.exists(module_02_files)),
  all(file.info(module_02_files)$size > 0)
)

message("MODULE 02 COMPLETE")
