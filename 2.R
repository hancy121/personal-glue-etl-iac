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
# EXACT PRODUCTION LOGIC
# =============================================================================

traff_tbl_all <- no_traff_locs_tbl %>%
  mutate(
    x = 1
  ) %>%
  inner_join(
    time_dimension_tbl %>%
      mutate(
        x = 1
      ),
    relationship = "many-to-many"
  ) %>%
  mutate(
    close_date_w_fill = ifelse(
      is.na(store_close_date),
      as.Date(today()),
      store_close_date
    ) %>%
      as.Date()
  ) %>%
  left_join(
    sales,
    dplyr::join_by(
      ssc_store_number,
      trans_date
    )
  ) %>%
  left_join(
    transactions,
    dplyr::join_by(
      ssc_store_number,
      trans_date
    )
  ) %>%
  left_join(
    full_traffic_history %>%
      rename(
        trans_date = date
      ),
    dplyr::join_by(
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
    trans_date >= "2017-01-01"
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
      .data$banner,
      .data$banner.loc
    ),
    channel = dplyr::coalesce(
      .data$channel,
      .data$channel.loc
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
    day_of_week = wday(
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
  ) %>%
  mutate(
    holiday = ifelse(
      tis::isHoliday(trans_date) == TRUE,
      "HOLIDAY",
      "NON_HOLIDAY"
    ),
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

if (nrow(traff_tbl_all) == 0L) {
  stop(
    "Store-calendar feature construction produced zero rows.",
    call. = FALSE
  )
}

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

rm(
  full_traffic_history
)

gc()


# =============================================================================
# AVERAGE TRANSACTIONS BY DAY OF WEEK
# EXACT PRODUCTION LOGIC
# =============================================================================

avg_trans_dow_tbl <- traff_tbl_all %>%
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
    total = sum(
      value
    ),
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
# EXACT PRODUCTION LOGIC
# =============================================================================

rm(
  transactions,
  sales,
  time_dimension_tbl
)

gc()

avg_trans_dow_tc_locs_tbl <- traff_tbl_all_w_missing %>%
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
    total = sum(
      value
    ),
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


# =============================================================================
# CREATE COUNTER TRANSACTION FEATURE DATASET
# EXACT PRODUCTION LOGIC
# =============================================================================

traff_tbl_all_w_missing_trans <- traff_tbl_all_w_missing %>%
  select(
    -min_date,
    -max_date,
    -avg_traffic_dow,
    -avg_traffic_date,
    -lag7_traff
  ) %>%
  rename(
    lag7_zero_ind_trans = lag7_zero_ind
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
# EXACT PRODUCTION LOGIC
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
# EXACT PRODUCTION LOGIC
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
# VALIDATION ONLY, DOES NOT CHANGE DATA
# =============================================================================

# Validate the datasets required by Module 03 before writing them.
if (nrow(traff_tbl_all) == 0L) {
  stop("Module 02 produced no non-traffic-location rows.", call. = FALSE)
}

if (nrow(traff_tbl_all_w_missing_trans) == 0L) {
  stop("Module 02 produced no traffic-counter rows to score.", call. = FALSE)
}

if (nrow(avg_traffic_day) == 0L) {
  stop("Module 02 produced no average-traffic reference rows.", call. = FALSE)
}

required_avg_traffic_columns <- c(
  "banner",
  "channel",
  "trans_date",
  "avg_traffic_day"
)
missing_avg_traffic_columns <- setdiff(
  required_avg_traffic_columns,
  names(avg_traffic_day)
)

if (length(missing_avg_traffic_columns) > 0L) {
  stop(
    paste0(
      "Module 02 avg_traffic_day is missing columns: ",
      paste(missing_avg_traffic_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

if (anyDuplicated(avg_traffic_day[c("banner", "channel", "trans_date")])) {
  stop(
    "Module 02 avg_traffic_day contains duplicate banner/channel/date keys.",
    call. = FALSE
  )
}

if (anyNA(avg_traffic_day$avg_traffic_day)) {
  stop(
    "Module 02 avg_traffic_day contains missing average traffic values.",
    call. = FALSE
  )
}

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
  all(
    file.exists(
      module_02_files
    )
  ),
  all(
    file.info(
      module_02_files
    )$size > 0
  )
)

message("MODULE 02 COMPLETE")
