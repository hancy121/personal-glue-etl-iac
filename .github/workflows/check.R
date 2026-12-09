
# =============================================================================
# 15. MODULE SUMMARY
# =============================================================================

message("")
message("============================================================")
message("STAGE 2 MODULE 03 COMPLETE")
message("============================================================")

message(
  "Eligible physical stores: ",
  format(
    nrow(eligible_store_attributes),
    big.mark = ","
  )
)

message(
  "Matched converter source rows: ",
  format(
    nrow(transaction_converter_source),
    big.mark = ","
  )
)

message(
  "Transaction-converter rows: ",
  format(
    nrow(transaction_converter),
    big.mark = ","
  )
)

message(
  "Transactions-master rows: ",
  format(
    nrow(transactions_master),
    big.mark = ","
  )
)

message(
  "Transactions-master date range: ",
  min(transactions_master$trans_date, na.rm = TRUE),
  " through ",
  max(transactions_master$trans_date, na.rm = TRUE)
)

# Corrected output path references

message(
  "Transaction-converter output: ",
  module_03_output_files[["transaction_converter"]]
)

message(
  "Transactions-master output: ",
  module_03_output_files[["transactions_master"]]
)

message("")
message("Output directory: ", module_03_dir)

message("")
message("MODULE 03 FINISHED")
message("============================================================")
