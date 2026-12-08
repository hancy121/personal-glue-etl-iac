# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 03: TRANSACTION CONVERTER PREPROCESSING
#
# Production logic is preserved.
# Only SageMaker paths, validation, and intermediate persistence are added.
# =============================================================================

# -----------------------------------------------------------------------------
# LOAD MODULE 00
# -----------------------------------------------------------------------------

module_00_candidates <- c(
  file.path(
    Sys.getenv("CODE_DIR", unset = ""),
    "00_packages_and_configuration.R"
  ),
  file.path(
    getwd(),
    "00_packages_and_configuration.R"
  ),
  file.path(
    getwd(),
    "Traffic_Model_Backfill",
    "Code",
    "00_packages_and_configuration.R"
  )
)

module_00_candidates <- unique(
  module_00_candidates[nzchar(module_00_candidates)]
)

module_00_matches <- module_00_candidates[
  file.exists(module_00_candidates)
]

if (length(module_00_matches) == 0L) {
  stop(
    paste0(
      "Could not locate 00_packages_and_configuration.R.\n",
      "Checked:\n",
      paste(module_00_candidates, collapse = "\n")
    ),
    call. = FALSE
  )
}

source(
  module_00_matches[[1L]],
  local = FALSE
)

message("")
message("============================================================")
message("MODULE 03 STARTED")
message("============================================================")

# -----------------------------------------------------------------------------
# LOAD MODULE 01 OUTPUTS
# -----------------------------------------------------------------------------

upstream_artifacts_dir <- Sys.getenv(
  "OUTPUT_DIR",
  unset = "/opt/ml/processing/output"
)

module_01_output_dir <- file.path(
  upstream_artifacts_dir,
  "model",
  "rds",
  "module01"
)

location_tbl_rds <- file.path(
  module_01_output_dir,
  "location_tbl.rds"
)

full_traffic_history_rds <- file.path(
  module_01_output_dir,
  "full_traffic_history.rds"
)

transactions_rds <- file.path(
  module_01_output_dir,
  "transactions.rds"
)

module_03_input_files <- c(
  location_tbl_rds,
  full_traffic_history_rds,
  transactions_rds
)

for (input_file in module_03_input_files) {
  validate_file(
    input_file,
    basename(input_file)
  )
}

location_tbl <- readRDS(
  location_tbl_rds
)

full_traffic_history <- readRDS(
  full_traffic_history_rds
)

transactions <- readRDS(
  transactions_rds
)

# -----------------------------------------------------------------------------
# VALIDATE REQUIRED COLUMNS
# -----------------------------------------------------------------------------

validate_required_columns(
  location_tbl,
  c(
    "ssc_store_number",
    "location_type",
    "channel",
    "banner"
  ),
  "location_tbl"
)

validate_required_columns(
  full_traffic_history,
  c(
    "ssc_store_number",
    "sales_transactions",
    "date",
    "traffic_in",
    "traffic_out"
  ),
  "full_traffic_history"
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

# -----------------------------------------------------------------------------
# TRANSACTION CONVERTER
#
# Preserve the production filters, joins, aggregation, and ratio exactly.
# Do not add na.rm = TRUE because it is not present in the production script.
# -----------------------------------------------------------------------------

transaction_converter <- location_tbl %>%
  dplyr::filter(
    location_type == "S"
  ) %>%
  dplyr::filter(
    channel != "ECOMMERCE"
  ) %>%
  dplyr::filter(
    channel != "E-Commerce"
  ) %>%
  dplyr::filter(
    channel != "CORPORATE"
  ) %>%
  dplyr::filter(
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
      dplyr::rename(
        date = trans_date
      ),
    by = c(
      "ssc_store_number",
      "date"
    )
  ) %>%
  dplyr::filter(
    date < model_refresh_cutoff_date
  ) %>%
  dplyr::group_by(
    banner,
    channel
  ) %>%
  dplyr::summarize(
    sales_transactions = sum(sales_transactions),
    transactions_cnt = sum(transactions_cnt),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    trans_ratio =
      transactions_cnt /
      sales_transactions
  )

# -----------------------------------------------------------------------------
# SAVE MODULE 03 OUTPUTS
# -----------------------------------------------------------------------------

module_03_output_dir <- file.path(
  rds_output_dir,
  "module03"
)

dir.create(
  module_03_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

transaction_converter_module_file <- file.path(
  module_03_output_dir,
  "transaction_converter.rds"
)

# This is the production model artifact equivalent of:
# 01_Scripts/transaction_converter_2.2.26.rds
transaction_converter_model_file <- transaction_converter_rds_file

save_rds_atomic <- function(
  object,
  output_file,
  object_name
) {
  dir.create(
    dirname(output_file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  temporary_file <- paste0(
    output_file,
    ".tmp"
  )

  if (file.exists(temporary_file)) {
    unlink(temporary_file)
  }

  saveRDS(
    object,
    temporary_file,
    compress = TRUE
  )

  validate_file(
    temporary_file,
    paste0(
      object_name,
      " temporary output"
    )
  )

  if (file.exists(output_file)) {
    unlink(output_file)
  }

  if (!file.rename(
    temporary_file,
    output_file
  )) {
    stop(
      paste0(
        "Could not finalize ",
        object_name,
        ":\n",
        output_file
      ),
      call. = FALSE
    )
  }

  validate_file(
    output_file,
    object_name
  )

  message("Saved: ", output_file)

  invisible(output_file)
}

save_rds_atomic(
  transaction_converter,
  transaction_converter_module_file,
  "Module 03 transaction converter"
)

save_rds_atomic(
  transaction_converter,
  transaction_converter_model_file,
  "Production transaction converter model"
)

# -----------------------------------------------------------------------------
# MODULE SUMMARY
# -----------------------------------------------------------------------------

message("")
message("============================================================")
message("MODULE 03 COMPLETE")
message("============================================================")
message(
  "Transaction-converter rows: ",
  format(
    nrow(transaction_converter),
    big.mark = ","
  )
)
message(
  "Model refresh cutoff: ",
  model_refresh_cutoff_date
)
message(
  "Module output: ",
  transaction_converter_module_file
)
message(
  "Model artifact: ",
  transaction_converter_model_file
)
message("MODULE 03 FINISHED")
