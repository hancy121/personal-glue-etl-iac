
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 05: TRAFFIC FEATURE ENGINEERING
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 05 STARTED")


# ==================================================
# LOAD MODULE 04 OUTPUT
# ==================================================

input_file <- file.path(
  rds_dir,
  "traff_tbl_all.rds"
)

if (!file.exists(input_file)) {
  stop(
    "Module 04 output not found: ",
    input_file,
    call. = FALSE
  )
}

traff_tbl_all <- readRDS(input_file)

if (nrow(traff_tbl_all) == 0L) {
  stop("Module 04 output is empty.", call. = FALSE)
}


# ==================================================
# VALIDATE REQUIRED COLUMNS
# ==================================================

required_columns <- c(
  "ssc_store_number",
  "trans_date",
  "banner",
  "channel",
  "fiscal_year",
  "fiscal_month",
  "fiscal_week",
  "day_of_week",
  "traffic_out",
  "avg_traffic_date",
  "lag7_traff"
)

missing_columns <- setdiff(
  required_columns,
  names(traff_tbl_all)
)

if (length(missing_columns) > 0L) {
  stop(
    "Missing required columns in traff_tbl_all: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

traff_tbl_all <- traff_tbl_all %>%
  mutate(trans_date = as.Date(trans_date))


# ==================================================
# LAG 7 ZERO FIX STEP 1
# ==================================================

lag_seven_fix <- traff_tbl_all %>%
  filter(trans_date < as.Date("2026-01-01")) %>%
  arrange(ssc_store_number, trans_date) %>%
  group_by(banner, channel) %>%
  mutate(
    avg_traffic = mean(traffic_out)
  ) %>%
  ungroup() %>%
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
# LAG 7 ZERO FIX STEP 2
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
      lag(
        avg_traffic_date -
          (traffic_out_store_avg - avg_traffic),
        7
      ),
      lag7_traff
    ),
    lag7_traff = ifelse(
      is.na(lag7_traff),
      0,
      lag7_traff
    )
  ) %>%
  select(
    -avg_traffic,
    -traffic_out_store_avg
  )


# ==================================================
# AVG TRAFFIC DAY-OF-WEEK FIX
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
  select(
    -value,
    -total,
    -fisc_wk
  )


# ==================================================
# JOIN AVG TRAFFIC DAY-OF-WEEK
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
# REPLACE NULL NUMERIC VALUES WITH ZERO
# ==================================================

numeric_cols <- sapply(
  traff_tbl_all,
  is.numeric
)

traff_tbl_all[numeric_cols][
  is.na(traff_tbl_all[numeric_cols])
] <- 0


# ==================================================
# RETAIN MODEL-DEVELOPMENT FISCAL YEARS
# ==================================================

traff_tbl_all <- traff_tbl_all %>%
  filter(fiscal_year >= 2020)


# ==================================================
# VALIDATE OUTPUT
# ==================================================

if (nrow(traff_tbl_all) == 0L) {
  stop(
    "Module 05 produced an empty dataset.",
    call. = FALSE
  )
}

if (!"avg_traffic_dow" %in% names(traff_tbl_all)) {
  stop(
    "avg_traffic_dow was not generated.",
    call. = FALSE
  )
}


# ==================================================
# SAVE MODULE 05 OUTPUT
# ==================================================

traff_tbl_featured_file <- file.path(
  rds_dir,
  "traff_tbl_featured.rds"
)

saveRDS(
  traff_tbl_all,
  traff_tbl_featured_file
)

if (
  !file.exists(traff_tbl_featured_file) ||
    file.info(traff_tbl_featured_file)$size <= 0
) {
  stop(
    "Module 05 output was not saved correctly.",
    call. = FALSE
  )
}


# ==================================================
# MODULE COMPLETION
# ==================================================

message("")
message("========================================")
message("MODULE 05 COMPLETE")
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
  " to ",
  max(traff_tbl_all$trans_date)
)

message(
  "Output: ",
  traff_tbl_featured_file
)
