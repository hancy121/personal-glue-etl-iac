message("========================================")
message("STAGE 4 MODULE 04 STARTED")
message("========================================")


# =============================================================================
# LOAD MODULE 00
# =============================================================================

module_00_file <- file.path(
  Sys.getenv(
    "CODE_DIR",
    unset = "/opt/ml/processing/code"
  ),
  "00_packages_and_configuration.R"
)

if (!file.exists(module_00_file)) {
  stop(
    paste0(
      "Module 00 not found: ",
      module_00_file
    ),
    call. = FALSE
  )
}

source(
  module_00_file,
  local = FALSE
)


# =============================================================================
# MODULE DIRECTORIES
# =============================================================================

module_01_dir <- file.path(
  rds_output_dir,
  "module01"
)

module_03_dir <- file.path(
  rds_output_dir,
  "module03"
)

module_04_dir <- file.path(
  rds_output_dir,
  "module04"
)

dir.create(
  module_04_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

for (
  directory_path
  in c(
    module_01_dir,
    module_03_dir,
    module_04_dir,
    data_output_dir,
    logs_output_dir,
    carry_forward_output_dir
  )
) {
  validate_directory(
    directory_path,
    "Stage 4 Module 04 directory",
    create = TRUE
  )
}


# =============================================================================
# CHECKPOINT HELPER
# =============================================================================

read_checkpoint <- function(
  directory,
  name
) {
  path <- file.path(
    directory,
    paste0(
      name,
      ".rds"
    )
  )

  validate_file(
    path,
    paste0(
      "Module 04 input ",
      name
    )
  )

  readRDS(path)
}


# =============================================================================
# LOAD INPUTS
# =============================================================================

traff_tbl_complete_missing_imputed <-
  read_checkpoint(
    module_03_dir,
    "traff_tbl_complete_missing_imputed"
  )

traff_locs_tbl <- read_checkpoint(
  module_01_dir,
  "traff_locs_tbl"
)

previous_traffic_update <-
  read_checkpoint(
    module_01_dir,
    "previous_traffic_update"
  )

if (
  !is.data.frame(
    traff_tbl_complete_missing_imputed
  ) ||
  nrow(
    traff_tbl_complete_missing_imputed
  ) == 0L
) {
  stop(
    "Final Stage 4 traffic is invalid or empty.",
    call. = FALSE
  )
}

if (
  !is.data.frame(
    traff_locs_tbl
  ) ||
  nrow(
    traff_locs_tbl
  ) == 0L
) {
  stop(
    "Traffic location table is invalid or empty.",
    call. = FALSE
  )
}

if (
  !is.data.frame(
    previous_traffic_update
  )
) {
  stop(
    "Previous traffic update is invalid.",
    call. = FALSE
  )
}

validate_required_columns(
  traff_tbl_complete_missing_imputed,
  c(
    "ssc_store_number",
    "trans_date",
    "complete_day_status",
    "traffic_out",
    "transactions_cnt",
    "sales",
    "Traffic_Source"
  ),
  "Final Stage 4 traffic"
)


# =============================================================================
# BUILD CURRENT STAGE 4 UPDATE TABLE
# =============================================================================

traffic_store_lookup <- traff_locs_tbl |>
  dplyr::select(
    ssc_store_number
  ) |>
  dplyr::distinct() |>
  dplyr::mutate(
    store_group =
      "traffic_store"
  )

update <-
  traff_tbl_complete_missing_imputed |>
  dplyr::left_join(
    traffic_store_lookup,
    by = "ssc_store_number",
    relationship = "many-to-one"
  ) |>
  dplyr::mutate(
    store_group =
      dplyr::coalesce(
        store_group,
        "projected_store"
      )
  ) |>
  dplyr::select(
    ssc_store_number,
    trans_date,
    complete_day_status,
    Traffic_Source,
    store_group,
    traffic = traffic_out,
    transactions_cnt,
    sales
  )

if (
  anyDuplicated(
    update[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "Current Stage 4 update contains duplicate store-date keys.",
    call. = FALSE
  )
}


# =============================================================================
# IDENTIFY CHANGED RECORDS
# =============================================================================

if (
  previous_files_available &&
  nrow(
    previous_traffic_update
  ) > 0L
) {
  validate_required_columns(
    previous_traffic_update,
    c(
      "ssc_store_number",
      "trans_date",
      "transactions_cnt",
      "sales",
      "traffic_official"
    ),
    "Previous traffic update"
  )

  update_records <- update |>
    dplyr::select(
      trans_date,
      ssc_store_number,
      transactions_cnt,
      sales
    ) |>
    dplyr::anti_join(
      previous_traffic_update |>
        dplyr::select(
          trans_date,
          ssc_store_number,
          transactions_cnt,
          sales
        ),
      by = c(
        "trans_date",
        "ssc_store_number",
        "transactions_cnt",
        "sales"
      )
    ) |>
    dplyr::select(
      trans_date,
      ssc_store_number
    ) |>
    dplyr::distinct() |>
    dplyr::filter(
      trans_date >
        Sys.Date() - 30
    )

  update_records_old <- update |>
    dplyr::anti_join(
      update_records,
      by = c(
        "trans_date",
        "ssc_store_number"
      )
    ) |>
    dplyr::select(
      -traffic
    ) |>
    dplyr::inner_join(
      previous_traffic_update |>
        dplyr::select(
          ssc_store_number,
          trans_date,
          traffic =
            traffic_official
        ),
      by = c(
        "ssc_store_number",
        "trans_date"
      ),
      relationship = "many-to-one"
    )

  update_records_new <- update |>
    dplyr::inner_join(
      update_records,
      by = c(
        "trans_date",
        "ssc_store_number"
      ),
      relationship = "many-to-one"
    ) |>
    dplyr::filter(
      trans_date <
        Sys.Date()
    )
} else {
  update_records <- update |>
    dplyr::filter(
      trans_date >
        Sys.Date() - 30
    ) |>
    dplyr::select(
      trans_date,
      ssc_store_number
    ) |>
    dplyr::distinct()

  update_records_old <-
    update[
      0,
      ,
      drop = FALSE
    ]

  update_records_new <- update |>
    dplyr::filter(
      trans_date <
        Sys.Date()
    )
}


# =============================================================================
# ADD SOURCE AND STORE-NUMBER FIELDS
# =============================================================================

add_store_parts <- function(
  data
) {
  if (nrow(data) == 0L) {
    data$source <- character(0)
    data$store_num <- character(0)

    return(
      data |>
        dplyr::select(
          source,
          store_num,
          dplyr::everything()
        )
    )
  }

  data |>
    tidyr::separate_wider_delim(
      ssc_store_number,
      delim = ".",
      names = c(
        "source",
        "store_num"
      ),
      cols_remove = FALSE,
      too_many = "merge",
      too_few = "align_start"
    ) |>
    dplyr::select(
      source,
      store_num,
      dplyr::everything()
    )
}

update_records_old <-
  add_store_parts(
    update_records_old
  )

update_records_new <-
  add_store_parts(
    update_records_new
  )


# =============================================================================
# ALIGN OLD AND NEW UPDATE SCHEMAS
# =============================================================================

all_columns <- union(
  names(
    update_records_old
  ),
  names(
    update_records_new
  )
)

for (
  missing_column
  in setdiff(
    all_columns,
    names(
      update_records_old
    )
  )
) {
  update_records_old[[missing_column]] <- NA
}

for (
  missing_column
  in setdiff(
    all_columns,
    names(
      update_records_new
    )
  )
) {
  update_records_new[[missing_column]] <- NA
}


# =============================================================================
# BUILD FINAL CDS TRAFFIC
# =============================================================================

cds_traffic <- dplyr::bind_rows(
  update_records_old[
    ,
    all_columns,
    drop = FALSE
  ],
  update_records_new[
    ,
    all_columns,
    drop = FALSE
  ]
) |>
  dplyr::arrange(
    ssc_store_number,
    trans_date
  )

if (
  nrow(
    cds_traffic
  ) == 0L
) {
  stop(
    "Final CDS traffic contains zero rows.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    cds_traffic[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "Final CDS traffic contains duplicate store-date keys.",
    call. = FALSE
  )
}

if (
  nrow(
    update_records_new
  ) > 0L &&
  any(
    update_records_new$
      trans_date >=
      Sys.Date()
  )
) {
  stop(
    "New update records contain today or future dates.",
    call. = FALSE
  )
}


# =============================================================================
# SAVE EXECUTION OUTPUTS
# =============================================================================

execution_timestamp <- Sys.time()

traffic_log_file <- file.path(
  logs_output_dir,
  paste0(
    "cds_traffic_log_",
    format(
      execution_timestamp,
      "%Y-%m-%d_%H-%M-%S"
    ),
    ".csv"
  )
)

readr::write_csv(
  cds_traffic,
  cds_traffic_output_file,
  na = ""
)

readr::write_csv(
  update_records_new,
  traffic_log_file,
  na = ""
)

readr::write_csv(
  update_records_new,
  sandbox_update_file,
  na = ""
)

saveRDS(
  execution_timestamp,
  timestamp_output_file
)


# =============================================================================
# SAVE MODULE 04 CHECKPOINTS
# =============================================================================

checkpoints <- list(
  update = update,

  update_records =
    update_records,

  update_records_old =
    update_records_old,

  update_records_new =
    update_records_new,

  cds_traffic =
    cds_traffic
)

for (
  checkpoint_name
  in names(
    checkpoints
  )
) {
  write_rds_safely(
    checkpoints[[checkpoint_name]],
    file.path(
      module_04_dir,
      paste0(
        checkpoint_name,
        ".rds"
      )
    )
  )
}


# =============================================================================
# VALIDATE EXECUTION OUTPUTS
# =============================================================================

execution_output_files <- c(
  imputed_output_file,
  cds_traffic_output_file,
  traffic_log_file,
  sandbox_update_file,
  timestamp_output_file,
  file.path(
    module_04_dir,
    paste0(
      names(checkpoints),
      ".rds"
    )
  )
)

for (
  execution_output_file
  in execution_output_files
) {
  validate_file(
    execution_output_file,
    "Module 04 output"
  )
}


# =============================================================================
# CREATE EXACT NEXT-RUN CARRY-FORWARD SET
# =============================================================================

validate_directory(
  carry_forward_output_dir,
  "Carry-forward output directory",
  create = TRUE
)

existing_carry_forward_files <- list.files(
  carry_forward_output_dir,
  full.names = TRUE,
  all.files = FALSE,
  no.. = TRUE
)

if (
  length(
    existing_carry_forward_files
  ) > 0L
) {
  unlink(
    existing_carry_forward_files,
    recursive = TRUE,
    force = TRUE
  )
}

carry_forward_sources <- c(
  imputed_output_file,
  cds_traffic_output_file,
  timestamp_output_file
)

carry_forward_destinations <- c(
  carry_forward_imputed_file,
  carry_forward_cds_file,
  carry_forward_timestamp_file
)

for (
  file_index
  in seq_along(
    carry_forward_sources
  )
) {
  source_file <-
    carry_forward_sources[[file_index]]

  destination_file <-
    carry_forward_destinations[[file_index]]

  validate_file(
    source_file,
    "Carry-forward source"
  )

  copy_successful <- file.copy(
    from = source_file,
    to = destination_file,
    overwrite = TRUE,
    copy.mode = TRUE,
    copy.date = TRUE
  )

  if (!isTRUE(copy_successful)) {
    stop(
      paste0(
        "Unable to create Stage 4 carry-forward file.\n",
        "Source: ",
        source_file,
        "\nDestination: ",
        destination_file
      ),
      call. = FALSE
    )
  }

  validate_file(
    destination_file,
    "Carry-forward output"
  )
}


# =============================================================================
# VALIDATE EXACT CARRY-FORWARD INVENTORY
# =============================================================================

expected_carry_forward_names <- sort(
  c(
    production_imputed_output_name,
    production_cds_output_name,
    production_timestamp_output_name
  )
)

actual_carry_forward_names <- sort(
  list.files(
    carry_forward_output_dir,
    all.files = FALSE,
    no.. = TRUE
  )
)

if (
  !identical(
    actual_carry_forward_names,
    expected_carry_forward_names
  )
) {
  stop(
    paste0(
      "Carry-forward directory has an unexpected file inventory.\n",
      "Expected:\n",
      paste(
        expected_carry_forward_names,
        collapse = "\n"
      ),
      "\n\nActual:\n",
      paste(
        actual_carry_forward_names,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

carry_forward_timestamp <- tryCatch(
  readRDS(
    carry_forward_timestamp_file
  ),
  error = function(error_condition) {
    stop(
      paste0(
        "Carry-forward timestamp could not be read:\n",
        carry_forward_timestamp_file,
        "\nReason: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

if (
  !inherits(
    carry_forward_timestamp,
    "POSIXct"
  )
) {
  stop(
    paste0(
      "Carry-forward timestamp has unexpected class: ",
      paste(
        class(
          carry_forward_timestamp
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

rm(
  carry_forward_timestamp
)

invisible(
  gc()
)


# =============================================================================
# MODULE 04 SUMMARY
# =============================================================================

message("")
message("========================================")
message("STAGE 4 MODULE 04 COMPLETE")
message("========================================")

message(
  "Current combined traffic rows: ",
  format(
    nrow(update),
    big.mark = ","
  )
)

message(
  "Changed store-date records: ",
  format(
    nrow(update_records),
    big.mark = ","
  )
)

message(
  "Existing official records retained: ",
  format(
    nrow(update_records_old),
    big.mark = ","
  )
)

message(
  "New traffic update records: ",
  format(
    nrow(update_records_new),
    big.mark = ","
  )
)

message(
  "Final CDS traffic rows: ",
  format(
    nrow(cds_traffic),
    big.mark = ","
  )
)

message(
  "Production Stage 4 final output: ",
  imputed_output_file
)

message(
  "CDS traffic output: ",
  cds_traffic_output_file
)

message(
  "Timestamp output: ",
  timestamp_output_file
)

message(
  "Timestamped update log: ",
  traffic_log_file
)

message(
  "Carry-forward directory: ",
  carry_forward_output_dir
)

message(
  "Carry-forward final traffic: ",
  carry_forward_imputed_file
)

message(
  "Carry-forward CDS traffic: ",
  carry_forward_cds_file
)

message(
  "Carry-forward timestamp: ",
  carry_forward_timestamp_file
)

message(
  "STAGE 4 MODULE 04 FINISHED"
)