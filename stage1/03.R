
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 03: TRANSACTION CONVERTER PREPROCESSING
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 03 STARTED")


# LOAD MODULE 01 OUTPUTS ----

location_tbl_file <- file.path(
  rds_dir,
  "location_tbl.rds"
)

full_traffic_history_file <- file.path(
  rds_dir,
  "full_traffic_history.rds"
)

transactions_file <- file.path(
  rds_dir,
  "transactions.rds"
)

# Check input files

input_files <- c(
  location_tbl_file,
  full_traffic_history_file,
  transactions_file
)

missing_files <- input_files[!file.exists(input_files)]

if (length(missing_files) > 0) {
  stop(
    "Missing required input files: ",
    paste(missing_files, collapse = ", ")
  )
}

# Load inputs

location_tbl <- readRDS(location_tbl_file)

full_traffic_history <- readRDS(full_traffic_history_file)

transactions <- readRDS(transactions_file)


# VALIDATE REQUIRED COLUMNS ----

required_location_columns <- c(
  "ssc_store_number",
  "location_type",
  "channel",
  "banner"
)

required_traffic_columns <- c(
  "ssc_store_number",
  "sales_transactions",
  "date",
  "traffic_in",
  "traffic_out"
)

required_transaction_columns <- c(
  "ssc_store_number",
  "trans_date",
  "transactions_cnt"
)

missing_location_columns <- setdiff(
  required_location_columns,
  names(location_tbl)
)

missing_traffic_columns <- setdiff(
  required_traffic_columns,
  names(full_traffic_history)
)

missing_transaction_columns <- setdiff(
  required_transaction_columns,
  names(transactions)
)

if (length(missing_location_columns) > 0) {
  stop(
    "Missing columns in location_tbl: ",
    paste(missing_location_columns, collapse = ", ")
  )
}

if (length(missing_traffic_columns) > 0) {
  stop(
    "Missing columns in full_traffic_history: ",
    paste(missing_traffic_columns, collapse = ", ")
  )
}

if (length(missing_transaction_columns) > 0) {
  stop(
    "Missing columns in transactions: ",
    paste(missing_transaction_columns, collapse = ", ")
  )
}


# TRANSACTION RATIO CONVERTER ----

transaction_converter <- location_tbl %>%
  filter(
    location_type == "S",
    channel != "ECOMMERCE",
    channel != "E-Commerce",
    channel != "CORPORATE",
    !is.na(channel)
  ) %>%
  select(
    ssc_store_number,
    banner,
    channel
  ) %>%
  inner_join(
    full_traffic_history %>%
      select(-traffic_in, -traffic_out),
    by = "ssc_store_number"
  ) %>%
  filter(sales_transactions > 0) %>%
  inner_join(
    transactions %>%
      rename(date = trans_date),
    by = c("ssc_store_number", "date")
  ) %>%
  filter(date < as.Date("2026-01-01")) %>%
  group_by(banner, channel) %>%
  summarize(
    sales_transactions = sum(sales_transactions, na.rm = TRUE),
    transactions_cnt = sum(transactions_cnt, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    trans_ratio = transactions_cnt / sales_transactions
  )


# SAVE TRANSACTION CONVERTER ----

transaction_converter_model_file <- file.path(
  model_dir,
  "transaction_converter_2.2.26.rds"
)

transaction_converter_output_file <- file.path(
  rds_dir,
  "transaction_converter.rds"
)

write_rds(
  transaction_converter,
  transaction_converter_model_file
)

saveRDS(
  transaction_converter,
  transaction_converter_output_file
)


# MODULE COMPLETION ----

message(
  "MODULE 03 COMPLETE: rows=",
  nrow(transaction_converter),
  ", model=",
  transaction_converter_model_file,
  ", module_output=",
  transaction_converter_output_file
)
