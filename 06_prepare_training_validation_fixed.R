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
# MODULE 06 SAFE RDS WRITER
#
# Module 00 should normally define write_rds_safely().
# This compatibility block defines the helper only when it is unavailable.
#
# The helper accepts both:
#
# write_rds_safely(object, path)
#
# and:
#
# write_rds_safely(
#   object = object,
#   output_file = path
# )
# =============================================================================

if (!exists(
  "write_rds_safely",
  mode = "function",
  inherits = TRUE
)) {
  write_rds_safely <- function(
    object,
    path = NULL,
    output_file = NULL
  ) {
    final_path <- if (
      !is.null(path)
    ) {
      path
    } else {
      output_file
    }

    if (
      !is.character(final_path) ||
      length(final_path) != 1L ||
      is.na(final_path) ||
      !nzchar(trimws(final_path))
    ) {
      stop(
        "write_rds_safely received an invalid output path.",
        call. = FALSE
      )
    }

    output_directory <- dirname(
      final_path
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

    temporary_path <- paste0(
      final_path,
      ".tmp"
    )

    if (file.exists(temporary_path)) {
      unlink(
        temporary_path,
        force = TRUE
      )
    }

    saveRDS(
      object,
      temporary_path,
      compress = TRUE
    )

    if (
      !file.exists(temporary_path) ||
      is.na(file.info(temporary_path)$size) ||
      file.info(temporary_path)$size <= 0
    ) {
      stop(
        paste0(
          "Temporary RDS was not written correctly:\n",
          temporary_path
        ),
        call. = FALSE
      )
    }

    tryCatch(
      {
        readRDS(
          temporary_path
        )
      },
      error = function(error_condition) {
        stop(
          paste0(
            "Temporary RDS could not be read:\n",
            temporary_path,
            "\nReason: ",
            conditionMessage(
              error_condition
            )
          ),
          call. = FALSE
        )
      }
    )

    if (file.exists(final_path)) {
      unlink(
        final_path,
        force = TRUE
      )
    }

    rename_successful <- file.rename(
      temporary_path,
      final_path
    )

    if (!isTRUE(rename_successful)) {
      copy_successful <- file.copy(
        from = temporary_path,
        to = final_path,
        overwrite = TRUE,
        copy.mode = TRUE,
        copy.date = TRUE
      )

      if (!isTRUE(copy_successful)) {
        stop(
          paste0(
            "Could not finalize the RDS output:\n",
            final_path
          ),
          call. = FALSE
        )
      }

      unlink(
        temporary_path,
        force = TRUE
      )
    }

    if (
      !file.exists(final_path) ||
      is.na(file.info(final_path)$size) ||
      file.info(final_path)$size <= 0
    ) {
      stop(
        paste0(
          "Final RDS is missing or empty:\n",
          final_path
        ),
        call. = FALSE
      )
    }

    invisible(
      final_path
    )
  }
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

message(
  "Module 05 input directory: ",
  module_05_dir
)

message(
  "Module 06 output directory: ",
  module_06_dir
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
        conditionMessage(
          error_condition
        )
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

message(
  "Module 05 input rows: ",
  format(
    nrow(traff_tbl_all),
    big.mark = ","
  )
)

message(
  "Module 05 input columns: ",
  ncol(traff_tbl_all)
)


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

    channel = trimws(
      as.character(channel)
    ),

    sub_channel = trimws(
      as.character(sub_channel)
    ),

    banner = trimws(
      as.character(banner)
    ),

    fiscal_season = trimws(
      as.character(fiscal_season)
    ),

    fiscal_month = trimws(
      as.character(fiscal_month)
    ),

    lag7_zero_ind = trimws(
      as.character(lag7_zero_ind)
    ),

    holiday = trimws(
      as.character(holiday)
    )
  )


# =============================================================================
# VALIDATE RECORD IDENTIFIERS
# =============================================================================

if (anyNA(traff_tbl_all$record)) {
  stop(
    "Module 06 input contains missing record identifiers.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_all$record
  ) > 0L
) {
  stop(
    "Module 06 input contains duplicate record identifiers.",
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE NUMERIC MODEL COLUMNS
# =============================================================================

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
  column_values <- traff_tbl_all[[numeric_column]]

  invalid_count <- sum(
    is.na(column_values) |
    !is.finite(column_values)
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


# =============================================================================
# VALIDATE NOMINAL MODEL COLUMNS
# =============================================================================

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
  column_values <- traff_tbl_all[[nominal_column]]

  invalid_count <- sum(
    is.na(column_values) |
    !nzchar(column_values)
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
}


# =============================================================================
# VALIDATE WEEKDAY VALUES
# =============================================================================

invalid_weekdays <- (
  traff_tbl_all$day_of_week < 1 |
  traff_tbl_all$day_of_week > 7
)

if (any(invalid_weekdays)) {
  stop(
    paste0(
      "Module 06 received invalid day_of_week values: ",
      paste(
        sort(
          unique(
            traff_tbl_all$day_of_week[
              invalid_weekdays
            ]
          )
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# INPUT SUMMARY
# =============================================================================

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

message(
  "Banners: ",
  paste(
    sort(
      unique(
        traff_tbl_all$banner
      )
    ),
    collapse = ", "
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
# Rows not classified as missing
#
# Zero-transaction day:
# Complete rows where transactions_cnt == 0
#
# Training population:
# Complete rows excluding zero-transaction rows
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
  ) > 0L
) {
  stop(
    "Missing-day population contains duplicate records.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_complete$record
  ) > 0L
) {
  stop(
    "Complete-day population contains duplicate records.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_zero_trans$record
  ) > 0L
) {
  stop(
    "Zero-transaction population contains duplicate records.",
    call. = FALSE
  )
}


# =============================================================================
# TRAINING SETTINGS
#
# Approved production defaults:
#
# Split: 70 percent training
# Seed: 123
# Training sample: 50,000 rows
# Validation sample: 10,000 rows
# =============================================================================

training_seed_local <- if (
  exists(
    "training_seed",
    inherits = TRUE
  )
) {
  as.integer(training_seed)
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
# Production split remains stratified by banner.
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
# ENFORCE APPROVED SAMPLE SIZES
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
# DRAW REPRODUCIBLE SAMPLES
# =============================================================================

set.seed(
  training_seed_local
)

traffic_training <- traffic_training_full %>%
  dplyr::slice_sample(
    n = training_sample_size_local,
    replace = FALSE
  )

set.seed(
  training_seed_local + 1L
)

traffic_valid <- traffic_valid_full %>%
  dplyr::slice_sample(
    n = validation_sample_size_local,
    replace = FALSE
  )

if (
  nrow(traffic_training) !=
    training_sample_size_local
) {
  stop(
    "Training sample row count does not match the requested size.",
    call. = FALSE
  )
}

if (
  nrow(traffic_valid) !=
    validation_sample_size_local
) {
  stop(
    "Validation sample row count does not match the requested size.",
    call. = FALSE
  )
}


# =============================================================================
# MODEL RECIPE
#
# The production predictor list and transformations are preserved.
#
# step_unknown(), step_novel(), and step_zv() support stable processing of
# missing, novel, and zero-variance predictor levels.
# =============================================================================

missing_day_recipe <- recipes::recipe(
  traffic_out ~ .,
  data = traffic_training
) %>%

  recipes::step_select(
    traffic_out,
    channel,
    sub_channel,
    banner,
    fiscal_season,
    fiscal_month,
    fiscal_week,
    transactions_cnt,
    day_of_week,
    lag7_zero_ind,
    avg_traffic_dow,
    avg_traffic_date,
    holiday
  ) %>%

  recipes::step_mutate(
    traffic_out = pmax(
      traffic_out,
      0
    ) + 1,

    transactions_cnt = pmax(
      transactions_cnt,
      0
    ) + 1,

    avg_traffic_dow = pmax(
      avg_traffic_dow,
      0
    ) + 1,

    avg_traffic_date = pmax(
      avg_traffic_date,
      0
    ) + 1,

    day_of_week = as.factor(
      day_of_week
    ),

    fiscal_season = as.factor(
      fiscal_season
    ),

    fiscal_week = as.factor(
      fiscal_week
    ),

    fiscal_month = as.factor(
      fiscal_month
    )
  ) %>%

  recipes::step_unknown(
    recipes::all_nominal_predictors(),
    new_level = "UNKNOWN"
  ) %>%

  recipes::step_novel(
    recipes::all_nominal_predictors(),
    new_level = "NEW"
  ) %>%

  recipes::step_log(
    recipes::all_numeric()
  ) %>%

  recipes::step_zv(
    recipes::all_predictors()
  ) %>%

  recipes::step_dummy(
    recipes::all_nominal_predictors()
  )


# =============================================================================
# PREPARE RECIPE
#
# This prepared recipe is used later by Stage 3 scoring.
# =============================================================================

traffic_recipe_prep <- tryCatch(
  {
    recipes::prep(
      missing_day_recipe,
      training = traffic_training,
      retain = TRUE
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Recipe preparation failed.\n",
        "Reason: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)


# =============================================================================
# BAKE TRAINING DATA
# =============================================================================

traffic_recipe_train <- tryCatch(
  {
    recipes::bake(
      traffic_recipe_prep,
      new_data = NULL
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Training recipe bake failed.\n",
        "Reason: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)


# =============================================================================
# BAKE VALIDATION DATA
# =============================================================================

traffic_recipe_valid <- tryCatch(
  {
    recipes::bake(
      traffic_recipe_prep,
      new_data = traffic_valid
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Validation recipe bake failed.\n",
        "Reason: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)


# =============================================================================
# VALIDATE BAKED DATA
# =============================================================================

if (
  !is.data.frame(traffic_recipe_train) ||
  nrow(traffic_recipe_train) == 0L
) {
  stop(
    "Baked training data is invalid or empty.",
    call. = FALSE
  )
}

if (
  !is.data.frame(traffic_recipe_valid) ||
  nrow(traffic_recipe_valid) == 0L
) {
  stop(
    "Baked validation data is invalid or empty.",
    call. = FALSE
  )
}

if (
  nrow(traffic_recipe_train) !=
    nrow(traffic_training)
) {
  stop(
    paste0(
      "Training recipe bake changed the row count.\n",
      "Raw training rows: ",
      nrow(traffic_training),
      "\nBaked training rows: ",
      nrow(traffic_recipe_train)
    ),
    call. = FALSE
  )
}

if (
  nrow(traffic_recipe_valid) !=
    nrow(traffic_valid)
) {
  stop(
    paste0(
      "Validation recipe bake changed the row count.\n",
      "Raw validation rows: ",
      nrow(traffic_valid),
      "\nBaked validation rows: ",
      nrow(traffic_recipe_valid)
    ),
    call. = FALSE
  )
}

if (
  !identical(
    names(traffic_recipe_train),
    names(traffic_recipe_valid)
  )
) {
  stop(
    "Prepared training and validation schemas differ.",
    call. = FALSE
  )
}

validate_required_columns(
  traffic_recipe_train,
  "traffic_out",
  "traffic_recipe_train"
)

validate_required_columns(
  traffic_recipe_valid,
  "traffic_out",
  "traffic_recipe_valid"
)

if (
  anyNA(traffic_recipe_train) ||
  anyNA(traffic_recipe_valid)
) {
  stop(
    "Prepared model data contains missing values.",
    call. = FALSE
  )
}

non_numeric_train_columns <- names(
  traffic_recipe_train
)[
  !vapply(
    traffic_recipe_train,
    is.numeric,
    logical(1)
  )
]

non_numeric_valid_columns <- names(
  traffic_recipe_valid
)[
  !vapply(
    traffic_recipe_valid,
    is.numeric,
    logical(1)
  )
]

if (
  length(non_numeric_train_columns) > 0L ||
  length(non_numeric_valid_columns) > 0L
) {
  stop(
    paste0(
      "Prepared model data contains nonnumeric columns.\n",
      "Training columns: ",
      paste(
        non_numeric_train_columns,
        collapse = ", "
      ),
      "\nValidation columns: ",
      paste(
        non_numeric_valid_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

training_non_finite_count <- sum(
  vapply(
    traffic_recipe_train,
    function(values) {
      sum(
        !is.finite(values)
      )
    },
    integer(1)
  )
)

validation_non_finite_count <- sum(
  vapply(
    traffic_recipe_valid,
    function(values) {
      sum(
        !is.finite(values)
      )
    },
    integer(1)
  )
)

if (
  training_non_finite_count > 0L ||
  validation_non_finite_count > 0L
) {
  stop(
    paste0(
      "Prepared model data contains non-finite values.\n",
      "Training non-finite values: ",
      training_non_finite_count,
      "\nValidation non-finite values: ",
      validation_non_finite_count
    ),
    call. = FALSE
  )
}


# =============================================================================
# MODULE 06 OUTPUT CONTRACT
#
# Module 07 requires these exact files:
#
# /opt/ml/processing/output/rds/module06/traffic_recipe_train.rds
# /opt/ml/processing/output/rds/module06/traffic_recipe_valid.rds
# /opt/ml/processing/output/rds/module06/traffic_recipe_prep.rds
# =============================================================================

module_outputs <- list(
  traffic_split =
    traffic_split,

  traffic_training_full =
    traffic_training_full,

  traffic_valid_full =
    traffic_valid_full,

  traffic_training =
    traffic_training,

  traffic_valid =
    traffic_valid,

  missing_day_recipe =
    missing_day_recipe,

  traffic_recipe_prep =
    traffic_recipe_prep,

  traffic_recipe_train =
    traffic_recipe_train,

  traffic_recipe_valid =
    traffic_recipe_valid,

  traff_tbl_missing =
    traff_tbl_missing,

  traff_tbl_complete =
    traff_tbl_complete,

  traff_tbl_zero_trans =
    traff_tbl_zero_trans
)


# =============================================================================
# SAVE MODULE 06 OUTPUTS
# =============================================================================

saved_output_files <- character(
  length(module_outputs)
)

names(saved_output_files) <- names(
  module_outputs
)

for (
  output_name
  in names(module_outputs)
) {
  output_file <- file.path(
    module_06_dir,
    paste0(
      output_name,
      ".rds"
    )
  )

  write_rds_safely(
    object = module_outputs[[output_name]],
    path = output_file
  )

  validate_file(
    output_file,
    paste0(
      "Module 06 output ",
      output_name
    )
  )

  saved_output_files[[output_name]] <- output_file

  message(
    "Saved ",
    output_name,
    ": ",
    output_file,
    " (",
    format(
      file.info(
        output_file
      )$size,
      big.mark = ","
    ),
    " bytes)"
  )
}


# =============================================================================
# SAVE REPRODUCIBILITY SEED
# =============================================================================

set.seed(
  training_seed_local
)

random_seed_file <- file.path(
  module_06_dir,
  "module_06_random_seed.rds"
)

write_rds_safely(
  object = .Random.seed,
  path = random_seed_file
)

validate_file(
  random_seed_file,
  "Module 06 random seed"
)


# =============================================================================
# VERIFY MODULE 07 REQUIRED FILES
# =============================================================================

module_07_required_files <- c(
  traffic_recipe_train = file.path(
    module_06_dir,
    "traffic_recipe_train.rds"
  ),

  traffic_recipe_valid = file.path(
    module_06_dir,
    "traffic_recipe_valid.rds"
  ),

  traffic_recipe_prep = file.path(
    module_06_dir,
    "traffic_recipe_prep.rds"
  )
)

for (
  required_name
  in names(module_07_required_files)
) {
  required_file <- module_07_required_files[[required_name]]

  validate_file(
    required_file,
    paste0(
      "Required Module 07 input ",
      required_name
    )
  )

  required_object <- tryCatch(
    {
      readRDS(
        required_file
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Required Module 07 input could not be read:\n",
          required_file,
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
    required_name %in%
      c(
        "traffic_recipe_train",
        "traffic_recipe_valid"
      )
  ) {
    if (
      !is.data.frame(required_object) ||
      nrow(required_object) == 0L
    ) {
      stop(
        paste0(
          required_name,
          " is not a nonempty data frame."
        ),
        call. = FALSE
      )
    }

    validate_required_columns(
      required_object,
      "traffic_out",
      required_name
    )
  }

  if (
    required_name ==
      "traffic_recipe_prep" &&
    !inherits(
      required_object,
      "recipe"
    )
  ) {
    stop(
      "traffic_recipe_prep is not a recipe object.",
      call. = FALSE
    )
  }

  rm(
    required_object
  )
}


# =============================================================================
# OUTPUT MANIFEST
# =============================================================================

all_saved_files <- c(
  unname(
    saved_output_files
  ),
  random_seed_file
)

module_06_manifest <- tibble::tibble(
  artifact = c(
    names(
      saved_output_files
    ),
    "module_06_random_seed"
  ),

  path = all_saved_files,

  bytes = file.info(
    all_saved_files
  )$size
)

manifest_file <- file.path(
  module_06_dir,
  "module_06_output_manifest.csv"
)

readr::write_csv(
  module_06_manifest,
  manifest_file
)

validate_file(
  manifest_file,
  "Module 06 output manifest"
)


# =============================================================================
# FINAL DIRECTORY INVENTORY
# =============================================================================

module_06_inventory <- sort(
  list.files(
    module_06_dir,
    all.files = FALSE,
    no.. = TRUE
  )
)

message("")
message("Module 06 final file inventory:")

for (
  inventory_file
  in module_06_inventory
) {
  inventory_path <- file.path(
    module_06_dir,
    inventory_file
  )

  message(
    "  ",
    inventory_file,
    " | ",
    format(
      file.info(
        inventory_path
      )$size,
      big.mark = ","
    ),
    " bytes"
  )
}


# =============================================================================
# MODULE SUMMARY
# =============================================================================

message("")
message("============================================================")
message("STAGE 1 MODULE 06 COMPLETE")
message("============================================================")

message(
  "Missing days: ",
  format(
    nrow(traff_tbl_missing),
    big.mark = ","
  )
)

message(
  "Complete training days: ",
  format(
    nrow(traff_tbl_complete),
    big.mark = ","
  )
)

message(
  "Zero-transaction days: ",
  format(
    nrow(traff_tbl_zero_trans),
    big.mark = ","
  )
)

message(
  "Raw training population: ",
  format(
    nrow(traffic_training_full),
    big.mark = ","
  )
)

message(
  "Raw validation population: ",
  format(
    nrow(traffic_valid_full),
    big.mark = ","
  )
)

message(
  "Training sample: ",
  format(
    nrow(traffic_recipe_train),
    big.mark = ","
  )
)

message(
  "Validation sample: ",
  format(
    nrow(traffic_recipe_valid),
    big.mark = ","
  )
)

message(
  "Prepared columns: ",
  ncol(
    traffic_recipe_train
  )
)

message(
  "Module 07 training input: ",
  module_07_required_files[["traffic_recipe_train"]]
)

message(
  "Module 07 validation input: ",
  module_07_required_files[["traffic_recipe_valid"]]
)

message(
  "Module 07 recipe input: ",
  module_07_required_files[["traffic_recipe_prep"]]
)

message(
  "Output manifest: ",
  manifest_file
)

message(
  "Output directory: ",
  module_06_dir
)

message(
  "MODULE 06 FINISHED"
)