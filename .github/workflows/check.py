
cd "$HOME/SageMaker/stage4-notebooks/stage4_validations" || exit 1

cat > scripts/01_daily_validation.R <<'EOF'

# =============================================================================
# STAGE 4 - DAILY VALIDATION
# =============================================================================

log_message("DAILY VALIDATION STARTED")

traffic <- read_validation_csv(imputed_file)
locations <- read_validation_csv(location_file)

required_traffic <- c(
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "complete_day_status"
)

required_locations <- c(
  "ssc_store_number",
  "banner",
  "store_open_date"
)

if (!all(required_traffic %in% names(traffic))) {
  stop("Daily validation: required traffic columns are missing.")
}

if (!all(required_locations %in% names(locations))) {
  stop("Daily validation: required location columns are missing.")
}

traffic <- traffic %>%
  mutate(
    trans_date = as.Date(trans_date),
    traffic_out = as.numeric(traffic_out),
    status = tolower(trimws(complete_day_status))
  ) %>%
  left_join(
    locations %>%
      select(
        ssc_store_number,
        banner,
        store_open_date,
        store_close_date
      ) %>%
      distinct(ssc_store_number, .keep_all = TRUE),
    by = "ssc_store_number"
  )

if (any(is.na(traffic$banner))) {
  warning("Some traffic rows could not be mapped to a brand.")
}

latest_date <- get_latest_available_date(traffic)

daily_data <- traffic %>%
  filter(trans_date == latest_date)

# Expected stores are locations open on the reporting date.
locations$store_open_date <- as.Date(locations$store_open_date)

if ("store_close_date" %in% names(locations)) {
  locations$store_close_date <- as.Date(locations$store_close_date)
} else {
  locations$store_close_date <- as.Date(NA)
}

expected_stores <- locations %>%
  filter(
    !is.na(store_open_date),
    store_open_date <= latest_date,
    is.na(store_close_date) | store_close_date >= latest_date
  ) %>%
  filter(!is.na(banner)) %>%
  group_by(banner) %>%
  summarise(
    total_stores = n_distinct(ssc_store_number),
    .groups = "drop"
  )

daily_report <- daily_data %>%
  filter(!is.na(banner)) %>%
  group_by(banner) %>%
  summarise(
    received_stores = n_distinct(ssc_store_number),

    actual_rows = sum(
      !status %in% c("imputed", "complete_zero", "complete zero") &
        !is.na(traffic_out)
    ),

    predicted_rows = sum(status == "imputed", na.rm = TRUE),

    complete_zero_rows = sum(
      status %in% c("complete_zero", "complete zero"),
      na.rm = TRUE
    ),

    actual_traffic = sum(
      traffic_out[
        !status %in% c("imputed", "complete_zero", "complete zero")
      ],
      na.rm = TRUE
    ),

    predicted_traffic = sum(
      traffic_out[status == "imputed"],
      na.rm = TRUE
    ),

    final_traffic = sum(traffic_out, na.rm = TRUE),

    .groups = "drop"
  ) %>%
  left_join(expected_stores, by = "banner") %>%
  mutate(
    total_stores = coalesce(total_stores, 0L),
    total_store_days = total_stores,
    missing_store_days = pmax(
      total_store_days - received_stores,
      0
    ),
    avg_traffic = ifelse(
      received_stores > 0,
      final_traffic / received_stores,
      NA_real_
    )
  ) %>%
  transmute(
    Brand = banner,
    Total_Stores = total_stores,
    Received_Stores = received_stores,
    Total_Store_Days = total_store_days,
    Missing_Store_Days = missing_store_days,
    Actual_Rows = actual_rows,
    Predicted_Rows = predicted_rows,
    Complete_Zero_Rows = complete_zero_rows,
    Actual_Traffic = actual_traffic,
    Predicted_Traffic = predicted_traffic,
    Final_Traffic = final_traffic,
    Average_Traffic = avg_traffic
  ) %>%
  arrange(Brand)

output_file <- file.path(
  output_dir,
  "daily",
  paste0("daily_validation_", format(latest_date, "%Y_%m_%d"), ".xlsx")
)

write_validation_excel(
  daily_report,
  output_file,
  "Daily Validation"
)

log_message(
  "Daily validation completed for ",
  latest_date
)

EOF

cat > scripts/02_weekly_validation.R <<'EOF'

# =============================================================================
# STAGE 4 - WEEKLY VALIDATION
# =============================================================================

log_message("WEEKLY VALIDATION STARTED")

traffic <- read_validation_csv(imputed_file)
locations <- read_validation_csv(location_file)
calendar <- read_validation_csv(calendar_file)

required_traffic <- c(
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "complete_day_status"
)

required_calendar <- c(
  "trans_date",
  "fiscal_year",
  "fiscal_week"
)

if (!all(required_traffic %in% names(traffic))) {
  stop("Weekly validation: required traffic columns are missing.")
}

if (!all(required_calendar %in% names(calendar))) {
  stop("Weekly validation: fiscal calendar columns are missing.")
}

if (!all(c("ssc_store_number", "banner", "store_open_date") %in%
         names(locations))) {
  stop("Weekly validation: required location columns are missing.")
}

traffic <- traffic %>%
  mutate(
    trans_date = as.Date(trans_date),
    traffic_out = as.numeric(traffic_out),
    status = tolower(trimws(complete_day_status))
  ) %>%
  left_join(
    locations %>%
      select(
        ssc_store_number,
        banner,
        store_open_date,
        store_close_date
      ) %>%
      distinct(ssc_store_number, .keep_all = TRUE),
    by = "ssc_store_number"
  ) %>%
  left_join(
    calendar %>%
      mutate(trans_date = as.Date(trans_date)) %>%
      select(trans_date, fiscal_year, fiscal_week) %>%
      distinct(),
    by = "trans_date"
  )

if (any(is.na(traffic$fiscal_year)) ||
    any(is.na(traffic$fiscal_week))) {
  warning("Some traffic rows have no fiscal calendar mapping.")
}

latest_date <- get_latest_available_date(traffic)

latest_period <- traffic %>%
  filter(trans_date == latest_date) %>%
  distinct(fiscal_year, fiscal_week)

if (nrow(latest_period) != 1L) {
  stop("Could not identify one fiscal week for the latest traffic date.")
}

selected_year <- latest_period$fiscal_year[[1]]
selected_week <- latest_period$fiscal_week[[1]]

weekly_data <- traffic %>%
  filter(
    fiscal_year == selected_year,
    fiscal_week == selected_week
  )

# Expected store-days are calculated from the active store population
# and the dates present in the fiscal calendar for this week.

week_dates <- calendar %>%
  mutate(trans_date = as.Date(trans_date)) %>%
  filter(
    fiscal_year == selected_year,
    fiscal_week == selected_week
  ) %>%
  distinct(trans_date)

locations$store_open_date <- as.Date(locations$store_open_date)

if ("store_close_date" %in% names(locations)) {
  locations$store_close_date <- as.Date(locations$store_close_date)
} else {
  locations$store_close_date <- as.Date(NA)
}

expected_store_days <- tidyr::crossing(
  locations %>%
    filter(!is.na(banner)) %>%
    select(
      ssc_store_number,
      banner,
      store_open_date,
      store_close_date
    ) %>%
    distinct(ssc_store_number, .keep_all = TRUE),
  week_dates
) %>%
  filter(
    store_open_date <= trans_date,
    is.na(store_close_date) | store_close_date >= trans_date
  ) %>%
  group_by(banner) %>%
  summarise(
    total_store_days = n(),
    total_stores = n_distinct(ssc_store_number),
    .groups = "drop"
  )

weekly_report <- weekly_data %>%
  filter(!is.na(banner)) %>%
  group_by(banner) %>%
  summarise(
    received_stores = n_distinct(ssc_store_number),

    actual_traffic = sum(
      traffic_out[
        !status %in% c("imputed", "complete_zero", "complete zero")
      ],
      na.rm = TRUE
    ),

    predicted_traffic = sum(
      traffic_out[status == "imputed"],
      na.rm = TRUE
    ),

    final_traffic = sum(traffic_out, na.rm = TRUE),

    received_store_days = n_distinct(
      paste(ssc_store_number, trans_date)
    ),

    .groups = "drop"
  ) %>%
  left_join(expected_store_days, by = "banner") %>%
  mutate(
    total_stores = coalesce(total_stores, 0L),
    total_store_days = coalesce(total_store_days, 0L),
    missing_store_days = pmax(
      total_store_days - received_store_days,
      0
    )
  ) %>%
  transmute(
    Brand = banner,
    Total_Stores = total_stores,
    Received_Stores = received_stores,
    Total_Store_Days = total_store_days,
    Missing_Store_Days = missing_store_days,
    Actual_Traffic = actual_traffic,
    Predicted_Traffic = predicted_traffic,
    Final_Traffic = final_traffic
  ) %>%
  arrange(Brand)

output_file <- file.path(
  output_dir,
  "weekly",
  paste0(
    "weekly_validation_FY",
    selected_year,
    "_Week_",
    selected_week,
    ".xlsx"
  )
)

write_validation_excel(
  weekly_report,
  output_file,
  "Weekly Validation"
)

log_message(
  "Weekly validation completed for FY",
  selected_year,
  " Week ",
  selected_week
)

EOF

echo "Created:"
ls -lh scripts/01_daily_validation.R scripts/02_weekly_validation.R
