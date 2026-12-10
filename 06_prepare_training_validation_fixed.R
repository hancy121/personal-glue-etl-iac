# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 06: PREP TRAINING AND VALIDATION DATASETS
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("============================================================")
message("STAGE 1 MODULE 06 STARTED")
message("============================================================")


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
      "Module 00 was not found:\n",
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
# MODULE 06 LOCAL SAFE RDS WRITER
#
# The currently deployed Module 00 does not define write_rds_safely().
# Module 06 therefore defines the helper locally before using it.
# =============================================================================

write_rds_safely <- function(
  object,
  output_file
) {
  if (
    !is.character(output_file) ||
    length(output_file) != 1L ||
    is.na(output_file) ||
    !nzchar(trimws(output_file))
  ) {
    stop(
      "write_rds_safely received an invalid output path.",
      call. = FALSE
    )
  }

  output_directory <- dirname(
    output_file
  )

  dir.create(
    output_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(output_directory)) {
    stop(
      paste0(
        "Could not create the RDS output directory:\n",
        output_directory
      ),
      call. = FALSE
    )
  }

  temporary_file <- paste0(
    output_file,
    ".tmp"
  )

  if (file.exists(temporary_file)) {
    unlink(
      temporary_file,
      force = TRUE
    )
  }

  saveRDS(
    object,
    temporary_file,
    compress = TRUE
  )

  if (
    !file.exists(temporary_file) ||
    is.na(file.info(temporary_file)$size) ||
    file.info(temporary_file)$size <= 0
  ) {
    stop(
      paste0(
        "Temporary RDS was not created correctly:\n",
        temporary_file
      ),
      call. = FALSE
    )
  }

  tryCatch(
    {
      readRDS(
        temporary_file
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Temporary RDS could not be read:\n",
          temporary_file,
          "\nReason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )

  if (file.exists(output_file)) {
    unlink(
      output_file,
      force = TRUE
    )
  }

  rename_successful <- file.rename(
    temporary_file,
    output_file
  )

  if (!isTRUE(rename_successful)) {
    copy_successful <- file.copy(
      temporary_file,
      output_file,
      overwrite = TRUE,
      copy.mode = TRUE,
      copy.date = TRUE
    )

    if (!isTRUE(copy_successful)) {
      stop(
        paste0(
          "Could not finalize the RDS output:\n",
          output_file
        ),
        call. = FALSE
      )
    }

    unlink(
      temporary_file,
      force = TRUE
    )
  }

  if (
    !file.exists(output_file) ||
    is.na(file.info(output_file)$size) ||
    file.info(output_file)$size <= 0
  ) {
    stop(
      paste0(
        "Final RDS is missing or empty:\n",
        output_file
      ),
      call. = FALSE
    )
  }

  invisible(
    output_file
  )
}


# =============================================================================
# MODULE DIRECTORIES
# =============================================================================

module_05_dir <- file.path(
  rds_output_dir,
  "module05"
)

module_06_dir <- file.path(
  rds_output_dir,
  "module06"
)

validate_directory(
  module_05_dir,
  "Module 05 input directory"
)

dir.create(
  module_06_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

validate_directory(
  module_06_dir,
  "Module 06 output directory"
)


# =============================================================================
# LOAD MODULE 05 FEATURE DATA
# =============================================================================

input_file <- file.path(
  module_05_dir,
  "traff_tbl_featured.rds"
)

validate_file(
  input_file,
  "Module 05 traff_tbl_featured"
)

traff_tbl_all <- tryCatch(
  {
    readRDS(
      input_file
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Module 05 feature data could not be read:\n",
        input_file,
        "\nReason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (
  !is.data.frame(traff_tbl_all) ||
  nrow(traff_tbl_all) == 0L
) {
  stop(
    "Module 05 output is invalid or empty.",
    call. = FALSE
  )
}


# =============================================================================
# REQUIRED INPUT COLUMNS
# =============================================================================

required_columns <- c(
  "record",
  "traffic_out",
  "transactions_cnt",
  "channel",
  "sub_channel",
  "banner",
  "fiscal_season",
  "fiscal_month",
  "fiscal_week",
  "day_of_week",
  "lag7_zero_ind",
  "avg_traffic_dow",
  "avg_traffic_date",
  "holiday"
)

validate_required_columns(
  traff_tbl_all,
  required_columns,
  "Module 05 featured traffic"
)


# =============================================================================
# NORMALIZE MODEL INPUT TYPES
# =============================================================================

traff_tbl_all <- traff_tbl_all %>%
  dplyr::mutate(
    record = suppressWarnings(
      as.integer(record)
    ),

    traffic_out = suppressWarnings(
      as.numeric(traffic_out)
    ),

    transactions_cnt = suppressWarnings(
      as.numeric(transactions_cnt)
    ),

    avg_traffic_dow = suppressWarnings(
      as.numeric(avg_traffic_dow)
    ),

    avg_traffic_date = suppressWarnings(
      as.numeric(avg_traffic_date)
    ),

    fiscal_week = suppressWarnings(
      as.numeric(fiscal_week)
    ),

    day_of_week = suppressWarnings(
      as.numeric(day_of_week)
    ),

    channel = as.character(
      channel
    ),

    sub_channel = as.character(
      sub_channel
    ),

    banner = as.character(
      banner
    ),

    fiscal_season = as.character(
      fiscal_season
    ),

    fiscal_month = as.character(
      fiscal_month
    ),

    lag7_zero_ind = as.character(
      lag7_zero_ind
    ),

    holiday = as.character(
      holiday
    )
  )


# =============================================================================
# VALIDATE FEATURE DATA
# =============================================================================

if (
  anyNA(traff_tbl_all$record) ||
  anyDuplicated(traff_tbl_all$record) > 0L
) {
  stop(
    "Module 06 input contains invalid record identifiers.",
    call. = FALSE
  )
}

numeric_model_columns <- c(
  "traffic_out",
  "transactions_cnt",
  "avg_traffic_dow",
  "avg_traffic_date",
  "fiscal_week",
  "day_of_week"
)

for (
  numeric_column
  in numeric_model_columns
) {
  invalid_count <- sum(
    is.na(
      traff_tbl_all[[numeric_column]]
    ) |
    !is.finite(
      traff_tbl_all[[numeric_column]]
    )
  )

  if (invalid_count > 0L) {
    stop(
      paste0(
        "Module 06 input column ",
        numeric_column,
        " contains ",
        format(
          invalid_count,
          big.mark = ","
        ),
        " missing or non-finite values."
      ),
      call. = FALSE
    )
  }
}

nominal_model_columns <- c(
  "channel",
  "sub_channel",
  "banner",
  "fiscal_season",
  "fiscal_month",
  "lag7_zero_ind",
  "holiday"
)

for (
  nominal_column
  in nominal_model_columns
) {
  values <- trimws(
    traff_tbl_all[[nominal_column]]
  )

  invalid_count <- sum(
    is.na(values) |
    !nzchar(values)
  )

  if (invalid_count > 0L) {
    stop(
      paste0(
        "Module 06 input column ",
        nominal_column,
        " contains ",
        format(
          invalid_count,
          big.mark = ","
        ),
        " missing or blank values."
      ),
      call. = FALSE
    )
  }

  traff_tbl_all[[nominal_column]] <- values
}

if (
  any(
    traff_tbl_all$day_of_week < 1 |
    traff_tbl_all$day_of_week > 7
  )
) {
  stop(
    "Module 06 received invalid day_of_week values.",
    call. = FALSE
  )
}


message(
  "Fiscal months: ",
  paste(
    sort(
      unique(
        traff_tbl_all$fiscal_month
      )
    ),
    collapse = ", "
  )
)

message(
  "Fiscal week range: ",
  paste(
    range(
      traff_tbl_all$fiscal_week,
      na.rm = TRUE
    ),
    collapse = " to "
  )
)


# =============================================================================
# DEFINE MODEL POPULATIONS
#
# Production behavior:
#
# Missing day:
# transactions_cnt > traffic_out
#
# Complete day:
# Not classified as missing
#
# Zero-transaction day:
# Complete day with transactions_cnt == 0
#
# Training population:
# Complete days excluding zero-transaction days
# =============================================================================

traff_tbl_missing <- traff_tbl_all %>%
  dplyr::filter(
    transactions_cnt >
    traffic_out
  )


traff_tbl_complete <- traff_tbl_all %>%
  dplyr::anti_join(
    traff_tbl_missing %>%
      dplyr::select(
        record
      ) %>%
      dplyr::distinct(),

    by = "record"
  )


traff_tbl_zero_trans <- traff_tbl_complete %>%
  dplyr::filter(
    transactions_cnt == 0
  )


traff_tbl_complete <- traff_tbl_complete %>%
  dplyr::anti_join(
    traff_tbl_zero_trans %>%
      dplyr::select(
        record
      ) %>%
      dplyr::distinct(),

    by = "record"
  )


# =============================================================================
# VALIDATE MODEL POPULATIONS
# =============================================================================

if (nrow(traff_tbl_complete) == 0L) {
  stop(
    paste0(
      "No complete non-zero-transaction rows are available ",
      "for model training."
    ),
    call. = FALSE
  )
}

population_total <- (
  nrow(traff_tbl_missing) +
  nrow(traff_tbl_complete) +
  nrow(traff_tbl_zero_trans)
)

if (
  population_total !=
  nrow(traff_tbl_all)
) {
  stop(
    paste0(
      "Module 06 population reconciliation failed.\n",
      "Input rows: ",
      nrow(traff_tbl_all),
      "\nMissing rows: ",
      nrow(traff_tbl_missing),
      "\nComplete training rows: ",
      nrow(traff_tbl_complete),
      "\nZero-transaction rows: ",
      nrow(traff_tbl_zero_trans),
      "\nPopulation total: ",
      population_total
    ),
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_missing$record
  ) > 0L ||
  anyDuplicated(
    traff_tbl_complete$record
  ) > 0L ||
  anyDuplicated(
    traff_tbl_zero_trans$record
  ) > 0L
) {
  stop(
    "One or more Module 06 populations contain duplicate records.",
    call. = FALSE
  )
}


# =============================================================================
# TRAINING SETTINGS
#
# These values come from the R module or Module 00 defaults.
# =============================================================================

training_seed_local <- if (
  exists(
    "training_seed",
    inherits = TRUE
  )
) {
  as.integer(
    training_seed
  )
} else {
  123L
}


split_prop <- suppressWarnings(
  as.numeric(
    Sys.getenv(
      "TRAINING_SPLIT_PROPORTION",
      unset = "0.70"
    )
  )
)

training_sample_size_local <- suppressWarnings(
  as.integer(
    Sys.getenv(
      "TRAINING_SAMPLE_SIZE",
      unset = "50000"
    )
  )
)

validation_sample_size_local <- suppressWarnings(
  as.integer(
    Sys.getenv(
      "VALIDATION_SAMPLE_SIZE",
      unset = "10000"
    )
  )
)


if (
  length(training_seed_local) != 1L ||
  is.na(training_seed_local)
) {
  stop(
    "Training seed is invalid.",
    call. = FALSE
  )
}

if (
  length(split_prop) != 1L ||
  is.na(split_prop) ||
  !is.finite(split_prop) ||
  split_prop <= 0 ||
  split_prop >= 1
) {
  stop(
    "TRAINING_SPLIT_PROPORTION must be between 0 and 1.",
    call. = FALSE
  )
}

if (
  length(training_sample_size_local) != 1L ||
  is.na(training_sample_size_local) ||
  training_sample_size_local < 1L
) {
  stop(
    "TRAINING_SAMPLE_SIZE must be a positive integer.",
    call. = FALSE
  )
}

if (
  length(validation_sample_size_local) != 1L ||
  is.na(validation_sample_size_local) ||
  validation_sample_size_local < 1L
) {
  stop(
    "VALIDATION_SAMPLE_SIZE must be a positive integer.",
    call. = FALSE
  )
}


# =============================================================================
# TRAINING AND VALIDATION SPLIT
#
# The production 70/30 stratified split is retained.
# =============================================================================

set.seed(
  training_seed_local
)

traffic_split <- rsample::initial_split(
  traff_tbl_complete,
  prop = split_prop,
  strata = banner
)

traffic_training_full <- rsample::training(
  traffic_split
)

traffic_valid_full <- rsample::testing(
  traffic_split
)


if (
  nrow(traffic_training_full) == 0L ||
  nrow(traffic_valid_full) == 0L
) {
  stop(
    paste0(
      "Training or validation split contains zero rows.\n",
      "Training rows: ",
      nrow(traffic_training_full),
      "\nValidation rows: ",
      nrow(traffic_valid_full)
    ),
    call. = FALSE
  )
}


# =============================================================================
# ENFORCE PRODUCTION SAMPLE CONTRACT
# =============================================================================

if (
  nrow(traffic_training_full) <
  training_sample_size_local
) {
  stop(
    paste0(
      "Insufficient training rows for the production sample contract.\n",
      "Available: ",
      format(
        nrow(traffic_training_full),
        big.mark = ","
      ),
      "\nRequired: ",
      format(
        training_sample_size_local,
        big.mark = ","
      )
    ),
    call. = FALSE
  )
}

if (
  nrow(traffic_valid_full) <
  validation_sample_size_local
) {
  stop(
    paste0(
      "Insufficient validation rows for the production sample contract.\n",
      "Available: ",
      format(
        nrow(traffic_valid_full),
        big.mark = ","
      ),
      "\nRequired: ",
      format(
        validation_sample_size_local,
        big.mark = ","
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# DRAW REPRODUCIBLE TRAINING AND VALIDATION SAMPLES
# =============================================================================

set.seed(
  training_seed_local
)

