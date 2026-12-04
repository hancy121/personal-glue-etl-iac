# CDS INCREMENTAL UPDATE AND EXPORT ----

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 04 STARTED")


# LOAD REQUIRED INPUTS ----

traff_tbl_complete_missing_imputed <- readRDS(
  file.path(
    rds_dir,
    "traff_tbl_complete_missing_imputed.rds"
  )
)

traff_locs_tbl <- readRDS(
  file.path(
    rds_dir,
    "traff_locs_tbl.rds"
  )
)

previous_traffic_update <- readRDS(
  file.path(
    rds_dir,
    "previous_traffic_update.rds"
  )
)


# VALIDATE REQUIRED INPUTS ----

stopifnot(
  is.data.frame(
    traff_tbl_complete_missing_imputed
  ),
  is.data.frame(
    traff_locs_tbl
  ),
  is.data.frame(
    previous_traffic_update
  ),
  nrow(
    traff_tbl_complete_missing_imputed
  ) > 0,
  nrow(
    traff_locs_tbl
  ) > 0,
  nrow(
    previous_traffic_update
  ) > 0,
  all(
    c(
      "ssc_store_number",
      "trans_date",
      "complete_day_status",
      "traffic_out",
      "transactions_cnt",
      "sales"
    ) %in%
      names(
        traff_tbl_complete_missing_imputed
      )
  ),
  all(
    c(
      "ssc_store_number",
      "trans_date",
      "transactions_cnt",
      "sales",
      "traffic_official"
    ) %in%
      names(
        previous_traffic_update
      )
  )
)


# CREATE CURRENT TRAFFIC UPDATE DATASET ----

# traff_locs_tbl contains traffic-counter stores.
# Locations not found in traff_locs_tbl are projected stores.

update <- traff_tbl_complete_missing_imputed %>%
  left_join(
    traff_locs_tbl %>%
      select(
        ssc_store_number
      ) %>%
      mutate(
        StoreGroup = "traffic_store"
      )
  ) %>%
  mutate(
    StoreGroup = ifelse(
      is.na(StoreGroup),
      "projected_store",
      StoreGroup
    )
  ) %>%
  select(
    ssc_store_number,
    trans_date,
    complete_day_status,
    store_group = StoreGroup,
    traffic = traffic_out,
    transactions_cnt,
    sales
  )


# IDENTIFY RECORDS REQUIRING AN UPDATE ----

# Production compares current transactions and sales with
# the previous run and updates only the last 30 days.

update_records <- update %>%
  select(
    trans_date,
    ssc_store_number,
    transactions_cnt,
    sales
  ) %>%
  anti_join(
    previous_traffic_update %>%
      select(
        trans_date,
        ssc_store_number,
        transactions_cnt,
        sales
      )
  ) %>%
  select(
    trans_date,
    ssc_store_number
  ) %>%
  filter(
    trans_date > Sys.Date() - 30
  )


# PRESERVE PREVIOUS OFFICIAL TRAFFIC ----

# Store-date records not requiring an update retain their
# previously approved official traffic value.

update_records_old <- update %>%
  select(
    ssc_store_number,
    trans_date,
    complete_day_status,
    store_group,
    traffic
  ) %>%
  mutate(
    ssc_store_number_2 =
      ssc_store_number
  ) %>%
  separate(
    ssc_store_number_2,
    into = c(
      "source",
      "store_num"
    ),
    sep = "\\."
  ) %>%
  select(
    source,
    store_num,
    everything()
  ) %>%
  anti_join(
    update_records
  ) %>%
  select(
    -traffic
  ) %>%
  inner_join(
    previous_traffic_update %>%
      select(
        ssc_store_number,
        trans_date,
        traffic = traffic_official
      )
  )


# CREATE NEW TRAFFIC UPDATE RECORDS ----

# Store-date records requiring an update use the newly
# calculated traffic value.

update_records_new <- update %>%
  select(
    ssc_store_number,
    trans_date,
    complete_day_status,
    store_group,
    traffic
  ) %>%
  inner_join(
    update_records
  ) %>%
  mutate(
    ssc_store_number_2 =
      ssc_store_number
  ) %>%
  separate(
    ssc_store_number_2,
    into = c(
      "source",
      "store_num"
    ),
    sep = "\\."
  ) %>%
  select(
    source,
    store_num,
    everything()
  ) %>%
  filter(
    trans_date < Sys.Date()
  )


# BUILD FINAL CDS TRAFFIC DATASET ----

cds_traffic <- update_records_old %>%
  rbind(
    update_records_new
  )


# CREATE EXECUTION TIMESTAMP ----

timestamp <- Sys.time()

formatted_timestamp <- format(
  timestamp,
  "%Y-%m-%d_%H-%M-%S"
)

traffic_log_file <- file.path(
  logs_dir,
  paste0(
    "cds_traffic_log_",
    formatted_timestamp,
    ".csv"
  )
)


# VALIDATE FINAL DATASETS ----

stopifnot(
  is.data.frame(update),
  is.data.frame(update_records),
  is.data.frame(update_records_old),
  is.data.frame(update_records_new),
  is.data.frame(cds_traffic),
  nrow(update) > 0,
  nrow(cds_traffic) > 0,
  all(
    c(
      "source",
      "store_num",
      "ssc_store_number",
      "trans_date",
      "complete_day_status",
      "store_group",
      "traffic"
    ) %in%
      names(cds_traffic)
  )
)

if (nrow(update_records_new) > 0) {
  stopifnot(
    all(
      update_records_new$trans_date <
        Sys.Date()
    )
  )
}


# SAVE FINAL CDS TRAFFIC OUTPUT ----

write_csv(
  cds_traffic,
  cds_traffic_output_file
)


# SAVE TIMESTAMPED TRAFFIC UPDATE LOG ----

write_csv(
  update_records_new,
  traffic_log_file
)


# SAVE SANDBOX TRAFFIC UPDATE ----

write_csv(
  update_records_new,
  sandbox_update_file
)


# SAVE CURRENT EXECUTION TIMESTAMP ----

saveRDS(
  timestamp,
  timestamp_output_file
)


# SAVE REQUIRED VALIDATION CHECKPOINTS ----

saveRDS(
  update,
  file.path(
    rds_dir,
    "update.rds"
  )
)

saveRDS(
  update_records,
  file.path(
    rds_dir,
    "update_records.rds"
  )
)

saveRDS(
  update_records_old,
  file.path(
    rds_dir,
    "update_records_old.rds"
  )
)

saveRDS(
  update_records_new,
  file.path(
    rds_dir,
    "update_records_new.rds"
  )
)

saveRDS(
  cds_traffic,
  file.path(
    rds_dir,
    "cds_traffic.rds"
  )
)


# CONFIRM REQUIRED OUTPUT FILES ----

module_04_files <- c(
  cds_traffic_output_file,
  traffic_log_file,
  sandbox_update_file,
  timestamp_output_file,
  file.path(
    rds_dir,
    "update.rds"
  ),
  file.path(
    rds_dir,
    "update_records.rds"
  ),
  file.path(
    rds_dir,
    "update_records_old.rds"
  ),
  file.path(
    rds_dir,
    "update_records_new.rds"
  ),
  file.path(
    rds_dir,
    "cds_traffic.rds"
  )
)

stopifnot(
  all(
    file.exists(
      module_04_files
    )
  ),
  all(
    file.info(
      module_04_files
    )$size > 0
  )
)


# MODULE SUMMARY ----

message(
  "Current combined traffic rows: ",
  nrow(update)
)

message(
  "Changed store-date records: ",
  nrow(update_records)
)

message(
  "Existing official records retained: ",
  nrow(update_records_old)
)

message(
  "New traffic update records: ",
  nrow(update_records_new)
)

message(
  "Final CDS traffic rows: ",
  nrow(cds_traffic)
)

message(
  "CDS traffic output: ",
  cds_traffic_output_file
)

message(
  "Timestamped update log: ",
  traffic_log_file
)

message(
  "Sandbox traffic update: ",
  sandbox_update_file
)

message(
  "Timestamp output: ",
  timestamp_output_file
)

message("MODULE 04 COMPLETE")

print("FINISHED")
