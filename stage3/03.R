# =============================================================================
# MODULE 03
# TRANSACTION CONVERTER PREPROCESSING
# =============================================================================
#
# Purpose:
# Rebuild the transaction ratio converter using the same production logic.
#
# Input RDS files are provided by the preceding SageMaker ProcessingStep.
# GitHub/SageMaker owns S3 input/output mapping. This module only reads and
# writes local mounted paths.
# =============================================================================


# =============================================================================
# LOAD MODULE 00
# =============================================================================

module_00_candidates <- c(
  file.path(Sys.getenv("PROJECT_ROOT", unset = getwd()),
            "00_packages_and_configuration.R"),
  file.path(getwd(), "00_packages_and_configuration.R")
)

module_00_file <- module_00_candidates[file.exists(module_00_candidates)][1]

if (is.na(module_00_file) || !nzchar(module_00_file)) {
  stop(
    paste0(
      "Could not find 00_packages_and_configuration.R. Checked:\n",
      paste(module_00_candidates, collapse = "\n")
    ),
    call. = FALSE
  )
}

source(module_00_file, local = TRUE)

message("MODULE 03 STARTED")
message("Input directory: ", prior_rds_dir)
message("Output directory: ", rds_dir)


# =============================================================================
# VALIDATE DIRECTORIES
# =============================================================================

required_paths <- c(
  "prior_rds_dir",
  "rds_dir"
)

missing_paths <- required_paths[
  !vapply(
    required_paths,
    function(path_name) {
      exists(path_name, inherits = TRUE) &&
        is.character(get(path_name, inherits = TRUE)) &&
        length(get(path_name, inherits = TRUE)) == 1 &&
        !is.na(get(path_name, inherits = TRUE)) &&
        nzchar(get(path_name, inherits = TRUE))
    },
    logical(1)
  )
]

if (length(missing_paths) > 0) {
  stop(
    paste(
      "Missing or invalid Module 00 path variable(s):",
      paste(missing_paths, collapse = ", ")
    ),
    call. = FALSE
  )
}


# =============================================================================
# LOAD MODULE 01 INPUTS
# =============================================================================

required_input_files <- c(
  location_tbl = file.path(prior_rds_dir, "location_tbl.rds"),
  full_traffic_history = file.path(prior_rds_dir, "full_traffic_history.rds"),
  transactions = file.path(prior_rds_dir, "transactions.rds")
)

missing_input_files <- required_input_files[
  !file.exists(required_input_files)
]

if (length(missing_input_files) > 0) {
  stop(
    paste0(
      "Module 03 is missing required Module 01 input file(s):\n",
      paste(missing_input_files, collapse = "\n"),
      "\nCheck the previous ProcessingStep output mount."
    ),
    call. = FALSE
  )
}

location_tbl <- readRDS(required_input_files[["location_tbl"]])
full_traffic_history <- readRDS(required_input_files[["full_traffic_history"]])
transactions <- readRDS(required_input_files[["transactions"]])

message(
  "Loaded Module 01 inputs: location_tbl=",
  nrow(location_tbl),
  ", full_traffic_history=",
  nrow(full_traffic_history),
  ", transactions=",
  nrow(transactions)
)


# =============================================================================
# VALIDATE REQUIRED INPUT COLUMNS
# =============================================================================

required_location_columns <- c(
  "location_type",
  "channel",
  "ssc_store_number",
  "banner"
)

required_traffic_columns <- c(
  "ssc_store_number",
  "date",
  "sales_transactions"
)

required_transaction_columns <- c(
  "ssc_store_number",
  "trans_date",
  "transactions_cnt"
)

validate_columns <- function(data, required_columns, object_name) {
  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0) {
    stop(
      paste0(
        object_name,
        " is missing required column(s): ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }
}

validate_columns(location_tbl, required_location_columns, "location_tbl")
validate_columns(full_traffic_history, required_traffic_columns,
                 "full_traffic_history")
validate_columns(transactions, required_transaction_columns, "transactions")


# =============================================================================
# TRANSACTION RATIO CONVERTER
# =============================================================================
#
# Production logic preserved:
# - Store locations only.
# - Exclude ECOMMERCE, E-Commerce and CORPORATE channels.
# - Join location attributes to traffic/sales history.
# - Keep positive sales_transactions.
# - Join transaction counts by store and date.
# - Use records before 2026-01-01.
# - Aggregate by banner and channel.
# - Calculate trans_ratio = transactions_cnt / sales_transactions.
# =============================================================================

transaction_converter <- location_tbl %>%
  dplyr::filter(
    location_type == "S",
    channel != "ECOMMERCE",
    channel != "E-Commerce",
    channel != "CORPORATE",
    !is.na(channel)
  ) %>%
  dplyr::select(
    ssc_store_number,
    banner,
    channel
  ) %>%
  dplyr::inner_join(
    full_traffic_history %>%
      dplyr::select(
        -traffic_in,
        -traffic_out
      ),
    by = "ssc_store_number"
  ) %>%
  dplyr::filter(
    sales_transactions > 0
  ) %>%
  dplyr::inner_join(
    transactions %>%
      dplyr::rename(date = trans_date),
    by = c("ssc_store_number", "date")
  ) %>%
  dplyr::filter(
    date < as.Date("2026-01-01")
  ) %>%
  dplyr::group_by(
    banner,
    channel
  ) %>%
  dplyr::summarise(
    sales_transactions = sum(sales_transactions, na.rm = TRUE),
    transactions_cnt = sum(transactions_cnt, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    trans_ratio = transactions_cnt / sales_transactions
  )


# =============================================================================
# VALIDATE CONVERTER OUTPUT
# =============================================================================

if (!is.data.frame(transaction_converter) ||
    nrow(transaction_converter) == 0) {
  stop(
    "Transaction converter is empty. Check Module 01 inputs and production joins.",
    call. = FALSE
  )
}

required_converter_columns <- c(
  "banner",
  "channel",
  "sales_transactions",
  "transactions_cnt",
  "trans_ratio"
)

missing_converter_columns <- setdiff(
  required_converter_columns,
  names(transaction_converter)
)

if (length(missing_converter_columns) > 0) {
  stop(
    paste(
      "Transaction converter is missing required output columns:",
      paste(missing_converter_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

if (anyNA(transaction_converter$trans_ratio) ||
    any(!is.finite(transaction_converter$trans_ratio))) {
  stop(
    "Transaction converter contains NA or non-finite trans_ratio values.",
    call. = FALSE
  )
}


# =============================================================================
# SAVE MODULE OUTPUT
# =============================================================================
#
# Module 04 consumes transaction_converter.rds from the cumulative RDS output.
# The pipeline uploads this local output directory to the configured S3 prefix.
# =============================================================================

dir.create(
  rds_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

transaction_converter_file <- file.path(
  rds_dir,
  "transaction_converter.rds"
)

saveRDS(
  transaction_converter,
  transaction_converter_file,
  compress = TRUE
)

if (!file.exists(transaction_converter_file) ||
    is.na(file.info(transaction_converter_file)$size) ||
    file.info(transaction_converter_file)$size <= 0) {
  stop(
    paste0(
      "Module 03 failed to write transaction converter:\n",
      transaction_converter_file
    ),
    call. = FALSE
  )
}

# Verify the serialized artifact can be read back.
saved_transaction_converter <- readRDS(transaction_converter_file)

if (!identical(transaction_converter, saved_transaction_converter)) {
  stop(
    "Saved transaction_converter.rds does not match the in-memory output.",
    call. = FALSE
  )
}

message("Transaction converter rows: ", nrow(transaction_converter))
message("Transaction converter columns: ", ncol(transaction_converter))
message("Saved transaction converter: ", transaction_converter_file)
message("MODULE 03 COMPLETE")
