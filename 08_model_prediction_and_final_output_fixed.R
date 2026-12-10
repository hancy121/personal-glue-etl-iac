# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 08: MODEL PREDICTION AND FINAL OUTPUT
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("============================================================")
message("STAGE 1 MODULE 08 STARTED")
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
# SAFE RDS WRITER COMPATIBILITY
#
# Prefer the helper supplied by Module 00. Define it locally only when the
# deployed Module 00 does not contain write_rds_safely().
#
# The helper supports both:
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
# REQUIRED-RDS READER
# =============================================================================

read_required_rds <- function(
  file_path,
  object_name
) {
  validate_file(
    file_path,
    object_name
  )

  tryCatch(
    {
      readRDS(
        file_path
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Failed to read ",
          object_name,
          ":\n",
          file_path,
          "\nReason: ",
          conditionMessage(
            error_condition
          )
        ),
        call. = FALSE
      )
    }
  )
}


# =============================================================================
# MODULE DIRECTORIES
# =============================================================================

module_06_dir <- file.path(
  rds_output_dir,
  "module06"
)

module_08_dir <- file.path(
  rds_output_dir,
  "module08"
)

model_rds_dir <- file.path(
  model_output_dir,
  "rds"
)

dir.create(
  module_08_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  data_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

validate_directory(
  module_06_dir,
  "Module 06 input directory"
)

validate_directory(
  module_08_dir,
  "Module 08 output directory"
)

validate_directory(
  model_rds_dir,
  "Module 07 model RDS directory"
)

validate_directory(
  data_output_dir,
  "Module 08 data output directory"
)

message(
  "Module 06 input directory: ",
  module_06_dir
)

message(
  "Model RDS directory: ",
  model_rds_dir
)

message(
  "Module 08 output directory: ",
  module_08_dir
)

message(
  "Data output directory: ",
  data_output_dir
)


# =============================================================================
# MODULE 06 INPUT FILES
# =============================================================================

module_06_files <- c(
  traff_tbl_missing = file.path(
    module_06_dir,
    "traff_tbl_missing.rds"
  ),

  traff_tbl_complete = file.path(
    module_06_dir,
    "traff_tbl_complete.rds"
  ),

  traff_tbl_zero_trans = file.path(
    module_06_dir,
    "traff_tbl_zero_trans.rds"
  )
)


# =============================================================================
# MODULE 07 MODEL FILES
#
# These names match the Module 07 production artifacts.
# =============================================================================

model_files <- c(
  model = file.path(
    model_rds_dir,
    paste0(
      "official_missing_days_model_merch_",
      model_version,
      ".rds"
    )
  ),

  recipe = file.path(
    model_rds_dir,
    paste0(
      "missing_days_recipe_prep_",
      model_version,
      ".rds"
    )
  )
)


# =============================================================================
# VALIDATE REQUIRED INPUT FILES
# =============================================================================

all_input_files <- c(
  module_06_files,
  model_files
)

for (
  input_name
  in names(all_input_files)
) {
  validate_file(
    all_input_files[[input_name]],
    paste0(
      "Module 08 input ",
      input_name
    )
  )

  message(
    "Validated ",
    input_name,
    ": ",
    all_input_files[[input_name]],
    " | ",
    format(
      file.info(
        all_input_files[[input_name]]
      )$size,
      big.mark = ","
    ),
    " bytes"
  )
}


# =============================================================================
# LOAD MODULE 06 POPULATIONS
# =============================================================================

traff_tbl_missing <- read_required_rds(
  module_06_files[["traff_tbl_missing"]],
  "Missing traffic dataset"
)

traff_tbl_complete <- read_required_rds(
  module_06_files[["traff_tbl_complete"]],
  "Complete traffic dataset"
)

traff_tbl_zero_trans <- read_required_rds(
  module_06_files[["traff_tbl_zero_trans"]],
  "Zero-transaction dataset"
)


# =============================================================================
# LOAD MODULE 07 MODEL AND RECIPE
# =============================================================================

missing_day_model_final <- read_required_rds(
  model_files[["model"]],
  "Missing Days model"
)

missing_days_recipe_prep <- read_required_rds(
  model_files[["recipe"]],
  "Prepared Missing Days recipe"
)


# =============================================================================
# VALIDATE MODEL AND RECIPE
# =============================================================================

if (
  !inherits(
    missing_day_model_final,
    "model_fit"
  ) ||
  !inherits(
    missing_day_model_final$fit,
    "xgb.Booster"
  )
) {
  stop(
    "Loaded model is not a valid parsnip XGBoost model_fit.",
    call. = FALSE
  )
}

if (
  !inherits(
    missing_days_recipe_prep,
    "recipe"
  )
) {
  stop(
    "Loaded prepared recipe is not a recipes object.",
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE MODULE 06 POPULATIONS
# =============================================================================

required_population_columns <- c(
  "record",
  "traffic_out",
  "transactions_cnt"
)

input_datasets <- list(
  traff_tbl_missing =
    traff_tbl_missing,

  traff_tbl_complete =
    traff_tbl_complete,

  traff_tbl_zero_trans =
    traff_tbl_zero_trans
)

for (
  dataset_name
  in names(input_datasets)
) {
  dataset <- input_datasets[[dataset_name]]

  if (!is.data.frame(dataset)) {
    stop(
      paste0(
        dataset_name,
        " is not a data frame."
      ),
      call. = FALSE
    )
  }

  validate_required_columns(
    dataset,
    required_population_columns,
    dataset_name
  )

  if (
    anyNA(
      dataset$record
    )
  ) {
    stop(
      paste0(
        dataset_name,
        " contains missing record identifiers."
      ),
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      dataset$record
    ) > 0L
  ) {
    stop(
      paste0(
        dataset_name,
        " contains duplicate record identifiers."
      ),
      call. = FALSE
    )
  }

  if (
    anyNA(
      dataset$traffic_out
    ) ||
    any(
      !is.finite(
        dataset$traffic_out
      )
    )
  ) {
    stop(
      paste0(
        dataset_name,
        " contains invalid traffic_out values."
      ),
      call. = FALSE
    )
  }

  if (
    anyNA(
      dataset$transactions_cnt
    ) ||
    any(
      !is.finite(
        dataset$transactions_cnt
      )
    )
  ) {
    stop(
      paste0(
        dataset_name,
        " contains invalid transactions_cnt values."
      ),
      call. = FALSE
    )
  }
}


# =============================================================================
# VALIDATE POPULATION RECORD SEPARATION
# =============================================================================

all_population_records <- c(
  traff_tbl_missing$record,
  traff_tbl_complete$record,
  traff_tbl_zero_trans$record
)

if (
  anyDuplicated(
    all_population_records
  ) > 0L
) {
  stop(
    paste0(
      "Module 06 populations overlap. ",
      "A record appears in more than one population."
    ),
    call. = FALSE
  )
}

message(
  "Missing-day input rows: ",
  format(
    nrow(
      traff_tbl_missing
    ),
    big.mark = ","
  )
)

message(
  "Complete-day input rows: ",
  format(
    nrow(
      traff_tbl_complete
    ),
    big.mark = ","
  )
)

message(
  "Zero-transaction input rows: ",
  format(
    nrow(
      traff_tbl_zero_trans
    ),
    big.mark = ","
  )
)


# =============================================================================
# SCORE MISSING DAYS
# =============================================================================

if (
  nrow(
    traff_tbl_missing
  ) > 0L
) {
  traffic_recipe_missing <- tryCatch(
    {
      recipes::bake(
        missing_days_recipe_prep,
        new_data =
          traff_tbl_missing
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Failed to bake missing-day rows:\n",
          conditionMessage(
            error_condition
          )
        ),
        call. = FALSE
      )
    }
  )

  if (
    !is.data.frame(
      traffic_recipe_missing
    )
  ) {
    stop(
      "Baked missing-day data is not a data frame.",
      call. = FALSE
    )
  }

  if (
    nrow(
      traffic_recipe_missing
    ) !=
    nrow(
      traff_tbl_missing
    )
  ) {
    stop(
      paste0(
        "Recipe baking changed the missing-day row count.\n",
        "Input rows: ",
        nrow(
          traff_tbl_missing
        ),
        "\nBaked rows: ",
        nrow(
          traffic_recipe_missing
        )
      ),
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      names(
        traffic_recipe_missing
      )
    ) > 0L
  ) {
    stop(
      "Baked missing-day data contains duplicate column names.",
      call. = FALSE
    )
  }

  non_numeric_baked_columns <- names(
    traffic_recipe_missing
  )[
    !vapply(
      traffic_recipe_missing,
      is.numeric,
      logical(1)
    )
  ]

  if (
    length(
      non_numeric_baked_columns
    ) > 0L
  ) {
    stop(
      paste0(
        "Baked missing-day data contains nonnumeric columns: ",
        paste(
          non_numeric_baked_columns,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }


  # ===========================================================================
  # CLEAN BAKED DATA
  # ===========================================================================

  for (
    baked_column
    in names(
      traffic_recipe_missing
    )
  ) {
    baked_values <- suppressWarnings(
      as.numeric(
        traffic_recipe_missing[[baked_column]]
      )
    )

    baked_values[
      !is.finite(
        baked_values
      )
    ] <- NA_real_

    traffic_recipe_missing[[baked_column]] <- baked_values
  }


  # ===========================================================================
  # REMOVE OUTCOME BEFORE PREDICTION
  #
  # The prepared recipe can return traffic_out because the original recipe
  # included an outcome. The fitted model requires predictor columns only.
  # ===========================================================================

  if (
    "traffic_out" %in%
    names(
      traffic_recipe_missing
    )
  ) {
    traffic_recipe_missing <-
      traffic_recipe_missing %>%
      dplyr::select(
        -traffic_out
      )
  }


  # ===========================================================================
  # ALIGN FEATURES TO THE FITTED XGBOOST BOOSTER
  # ===========================================================================

  model_feature_names <-
    missing_day_model_final$fit$feature_names

  if (
    !is.null(
      model_feature_names
    ) &&
    length(
      model_feature_names
    ) > 0L
  ) {
    missing_model_features <- setdiff(
      model_feature_names,
      names(
        traffic_recipe_missing
      )
    )

    extra_recipe_features <- setdiff(
      names(
        traffic_recipe_missing
      ),
      model_feature_names
    )

    if (
      length(
        missing_model_features
      ) > 0L ||
      length(
        extra_recipe_features
      ) > 0L
    ) {
      stop(
        paste0(
          "Model/recipe feature mismatch during Module 08 prediction.\n",
          "Missing model features: ",
          if (
            length(
              missing_model_features
            ) == 0L
          ) {
            "<none>"
          } else {
            paste(
              missing_model_features,
              collapse = ", "
            )
          },
          "\nExtra recipe features: ",
          if (
            length(
              extra_recipe_features
            ) == 0L
          ) {
            "<none>"
          } else {
            paste(
              extra_recipe_features,
              collapse = ", "
            )
          }
        ),
        call. = FALSE
      )
    }

    traffic_recipe_missing <-
      traffic_recipe_missing[
        ,
        model_feature_names,
        drop = FALSE
      ]
  }


  # ===========================================================================
  # CREATE XGBOOST MATRIX
  # ===========================================================================

  prediction_matrix_data <- as.matrix(
    traffic_recipe_missing
  )

  storage.mode(
    prediction_matrix_data
  ) <- "double"

  if (
    nrow(
      prediction_matrix_data
    ) !=
    nrow(
      traff_tbl_missing
    )
  ) {
    stop(
      "Prediction matrix row count does not match the missing-day input.",
      call. = FALSE
    )
  }

  if (
    ncol(
      prediction_matrix_data
    ) == 0L
  ) {
    stop(
      "Prediction matrix contains zero columns.",
      call. = FALSE
    )
  }

  prediction_matrix <- xgboost::xgb.DMatrix(
    data =
      prediction_matrix_data,

    missing =
      NA_real_,

    feature_names =
      colnames(
        prediction_matrix_data
      )
  )


  # ===========================================================================
  # PREDICT WITH THE EXACT FITTED BOOSTER
  # ===========================================================================

  raw_prediction_values <- tryCatch(
    {
      predict(
        missing_day_model_final$fit,
        newdata =
          prediction_matrix
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Missing-day XGBoost prediction failed:\n",
          conditionMessage(
            error_condition
          )
        ),
        call. = FALSE
      )
    }
  )

  if (
    length(
      raw_prediction_values
    ) !=
    nrow(
      traff_tbl_missing
    )
  ) {
    stop(
      paste0(
        "Missing-day prediction count does not match the input.\n",
        "Predictions: ",
        length(
          raw_prediction_values
        ),
        "\nInput rows: ",
        nrow(
          traff_tbl_missing
        )
      ),
      call. = FALSE
    )
  }

  if (
    anyNA(
      raw_prediction_values
    ) ||
    any(
      !is.finite(
        raw_prediction_values
      )
    )
  ) {
    stop(
      "Model returned invalid missing-day predictions.",
      call. = FALSE
    )
  }


  # ===========================================================================
  # REVERSE PRODUCTION LOG TRANSFORMATION
  #
  # Module 06 transformed:
  #
  # traffic_out = log(traffic_out + 1)
  #
  # Reverse with expm1().
  # ===========================================================================

  predicted_traffic <- pmax(
    expm1(
      raw_prediction_values
    ),
    0
  )

  train_prediction_xg_missing <-
    traff_tbl_missing

  train_prediction_xg_missing$traffic_out <-
    predicted_traffic

  train_prediction_xg_missing$complete_day_status <-
    "missing"

  raw_predictions <- tibble::tibble(
    .pred =
      raw_prediction_values
  )
} else {
  traffic_recipe_missing <- NULL

  raw_predictions <- tibble::tibble(
    .pred = numeric(0)
  )

  train_prediction_xg_missing <-
    traff_tbl_missing

  train_prediction_xg_missing$complete_day_status <-
    character(0)
}


# =============================================================================
# VALIDATE PREDICTED MISSING-DAY ROWS
# =============================================================================

if (
  nrow(
    train_prediction_xg_missing
  ) !=
  nrow(
    traff_tbl_missing
  )
) {
  stop(
    "Predicted missing-day row count does not match the input row count.",
    call. = FALSE
  )
}

if (
  nrow(
    train_prediction_xg_missing
  ) > 0L
) {
  if (
    anyNA(
      train_prediction_xg_missing$
        traffic_out
    ) ||
    any(
      !is.finite(
        train_prediction_xg_missing$
          traffic_out
      )
    ) ||
    any(
      train_prediction_xg_missing$
        traffic_out < 0
    )
  ) {
    stop(
      "Predicted traffic contains invalid or negative values.",
      call. = FALSE
    )
  }

  if (
    !identical(
      train_prediction_xg_missing$record,
      traff_tbl_missing$record
    )
  ) {
    stop(
      "Prediction output record order differs from missing-day input order.",
      call. = FALSE
    )
  }
}


# =============================================================================
# ASSIGN COMPLETE-DAY STATUSES
# =============================================================================

traff_tbl_complete$complete_day_status <-
  "complete"

traff_tbl_zero_trans$complete_day_status <-
  "complete_zero"


# =============================================================================
# RECOMBINE COMPLETE, ZERO, AND PREDICTED POPULATIONS
# =============================================================================

all_population_columns <- Reduce(
  union,
  list(
    names(
      traff_tbl_complete
    ),
    names(
      traff_tbl_zero_trans
    ),
    names(
      train_prediction_xg_missing
    )
  )
)

align_population_columns <- function(
  data,
  target_columns
) {
  missing_columns <- setdiff(
    target_columns,
    names(data)
  )

  for (
    missing_column
    in missing_columns
  ) {
    data[[missing_column]] <- NA
  }

  data[
    ,
    target_columns,
    drop = FALSE
  ]
}

traff_tbl_complete <- align_population_columns(
  traff_tbl_complete,
  all_population_columns
)

traff_tbl_zero_trans <- align_population_columns(
  traff_tbl_zero_trans,
  all_population_columns
)

train_prediction_xg_missing <-
  align_population_columns(
    train_prediction_xg_missing,
    all_population_columns
  )

traff_tbl_all_w_missing <- dplyr::bind_rows(
  traff_tbl_complete,
  traff_tbl_zero_trans,
  train_prediction_xg_missing
) %>%
  dplyr::arrange(
    record
  )


# =============================================================================
# VALIDATE FINAL ROW RECONCILIATION
# =============================================================================

expected_total_rows <- (
  nrow(
    traff_tbl_complete
  ) +
  nrow(
    traff_tbl_zero_trans
  ) +
  nrow(
    traff_tbl_missing
  )
)

if (
  nrow(
    traff_tbl_all_w_missing
  ) !=
  expected_total_rows
) {
  stop(
    paste0(
      "Final dataset row count does not match the expected total.\n",
      "Expected: ",
      format(
        expected_total_rows,
        big.mark = ","
      ),
      "\nActual: ",
      format(
        nrow(
          traff_tbl_all_w_missing
        ),
        big.mark = ","
      )
    ),
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_all_w_missing$record
  )
) {
  stop(
    "Final dataset has missing record identifiers.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_all_w_missing$record
  ) > 0L
) {
  stop(
    "Final dataset has duplicate record identifiers.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_all_w_missing$traffic_out
  ) ||
  any(
    !is.finite(
      traff_tbl_all_w_missing$traffic_out
    )
  ) ||
  any(
    traff_tbl_all_w_missing$traffic_out < 0
  )
) {
  stop(
    "Final dataset contains invalid traffic_out values.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_all_w_missing$
      complete_day_status
  ) ||
  any(
    !nzchar(
      traff_tbl_all_w_missing$
        complete_day_status
    )
  )
) {
  stop(
    "Final dataset contains missing complete_day_status values.",
    call. = FALSE
  )
}

valid_statuses <- c(
  "complete",
  "complete_zero",
  "missing"
)

unexpected_statuses <- setdiff(
  unique(
    traff_tbl_all_w_missing$
      complete_day_status
  ),
  valid_statuses
)

if (
  length(
    unexpected_statuses
  ) > 0L
) {
  stop(
    paste0(
      "Final dataset contains unexpected status values: ",
      paste(
        unexpected_statuses,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE STORE-DATE KEYS WHEN AVAILABLE
# =============================================================================

if (
  all(
    c(
      "ssc_store_number",
      "trans_date"
    ) %in%
    names(
      traff_tbl_all_w_missing
    )
  )
) {
  traff_tbl_all_w_missing <-
    traff_tbl_all_w_missing %>%
    dplyr::mutate(
      ssc_store_number = trimws(
        as.character(
          ssc_store_number
        )
      ),

      trans_date = as.Date(
        trans_date
      )
    )

  if (
    anyNA(
      traff_tbl_all_w_missing$
        trans_date
    )
  ) {
    stop(
      "Final dataset contains invalid trans_date values.",
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      traff_tbl_all_w_missing[
        c(
          "ssc_store_number",
          "trans_date"
        )
      ]
    ) > 0L
  ) {
    duplicate_store_dates <-
      traff_tbl_all_w_missing %>%
      dplyr::count(
        ssc_store_number,
        trans_date,
        name = "rows"
      ) %>%
      dplyr::filter(
        rows > 1L
      ) %>%
      utils::head(
        20L
      )

    print(
      duplicate_store_dates
    )

    stop(
      "Final dataset contains duplicate store-date keys.",
      call. = FALSE
    )
  }
}


# =============================================================================
# EXACT PRODUCTION OUTPUT FILENAMES
#
# Stage 4 production reads:
#
# s3://analytics-ea-ds-prod/
# Elasticity/input_output/reference_data/stage3/data/
# traff_tbl_all_w_missing_merch_3.21_w_FY25.csv
#
# Module 08 therefore preserves that exact production filename.
# =============================================================================

production_traffic_output_file <- file.path(
  data_output_dir,
  "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
)

current_traffic_output_file <- file.path(
  data_output_dir,
  "stage3_final_traffic_current.csv"
)

traffic_output_rds <- file.path(
  module_08_dir,
  "traff_tbl_all_w_missing.rds"
)

prediction_output_rds <- file.path(
  module_08_dir,
  "missing_day_predictions.rds"
)

baked_prediction_input_rds <- file.path(
  module_08_dir,
  "missing_day_baked_predictors.rds"
)

raw_prediction_output_rds <- file.path(
  module_08_dir,
  "missing_day_raw_predictions.rds"
)


# =============================================================================
# SAVE PRODUCTION CSV
# =============================================================================

readr::write_csv(
  traff_tbl_all_w_missing,
  production_traffic_output_file,
  na = ""
)


# =============================================================================
# SAVE STABLE CURRENT-NAME COPY
#
# This copy allows consumers to use a stable name while preserving the exact
# legacy production file required by the current Stage 4 code.
# =============================================================================

copy_current_successful <- file.copy(
  from =
    production_traffic_output_file,

  to =
    current_traffic_output_file,

  overwrite = TRUE,
  copy.mode = TRUE,
  copy.date = TRUE
)

if (!isTRUE(copy_current_successful)) {
  stop(
    paste0(
      "Could not create the stable Stage 3 current output.\n",
      "Source: ",
      production_traffic_output_file,
      "\nDestination: ",
      current_traffic_output_file
    ),
    call. = FALSE
  )
}


# =============================================================================
# SAVE MODULE 08 RDS OUTPUTS
# =============================================================================

write_rds_safely(
  object =
    traff_tbl_all_w_missing,

  path =
    traffic_output_rds
)

write_rds_safely(
  object =
    train_prediction_xg_missing,

  path =
    prediction_output_rds
)

write_rds_safely(
  object =
    raw_predictions,

  path =
    raw_prediction_output_rds
)

if (
  !is.null(
    traffic_recipe_missing
  )
) {
  write_rds_safely(
    object =
      traffic_recipe_missing,

    path =
      baked_prediction_input_rds
  )
} else {
  write_rds_safely(
    object =
      tibble::tibble(),

    path =
      baked_prediction_input_rds
  )
}


# =============================================================================
# VALIDATE OUTPUT FILES
# =============================================================================

module_08_output_files <- c(
  production_traffic_output_file,
  current_traffic_output_file,
  traffic_output_rds,
  prediction_output_rds,
  baked_prediction_input_rds,
  raw_prediction_output_rds
)

for (
  output_path
  in module_08_output_files
) {
  validate_file(
    output_path,
    "Module 08 output"
  )
}


# =============================================================================
# READ-BACK VALIDATE FINAL RDS
# =============================================================================

saved_final_rds <- tryCatch(
  {
    readRDS(
      traffic_output_rds
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Saved Module 08 final RDS could not be read:\n",
        traffic_output_rds,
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
  !is.data.frame(
    saved_final_rds
  )
) {
  stop(
    "Saved Module 08 final RDS is not a data frame.",
    call. = FALSE
  )
}

if (
  nrow(
    saved_final_rds
  ) !=
  nrow(
    traff_tbl_all_w_missing
  )
) {
  stop(
    paste0(
      "Saved Module 08 RDS row count does not match.\n",
      "Expected: ",
      nrow(
        traff_tbl_all_w_missing
      ),
      "\nSaved: ",
      nrow(
        saved_final_rds
      )
    ),
    call. = FALSE
  )
}

if (
  !identical(
    names(
      saved_final_rds
    ),
    names(
      traff_tbl_all_w_missing
    )
  )
) {
  stop(
    "Saved Module 08 RDS columns do not match the in-memory output.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    saved_final_rds$record
  ) > 0L
) {
  stop(
    "Saved Module 08 RDS contains duplicate record identifiers.",
    call. = FALSE
  )
}

rm(
  saved_final_rds
)

invisible(
  gc()
)


# =============================================================================
# VALIDATE PRODUCTION CSV HEADER
#
# Read only the header, not the complete output.
# =============================================================================

saved_csv_columns <- names(
  readr::read_csv(
    production_traffic_output_file,
    n_max = 0,
    show_col_types = FALSE,
    progress = FALSE
  )
)

required_csv_columns <- c(
  "record",
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "transactions_cnt",
  "complete_day_status"
)

missing_csv_columns <- setdiff(
  required_csv_columns,
  saved_csv_columns
)

if (
  length(
    missing_csv_columns
  ) > 0L
) {
  stop(
    paste0(
      "Production Stage 3 CSV is missing required columns: ",
      paste(
        missing_csv_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

if (
  anyDuplicated(
    saved_csv_columns
  ) > 0L
) {
  stop(
    "Production Stage 3 CSV contains duplicate column names.",
    call. = FALSE
  )
}


# =============================================================================
# BUILD OUTPUT MANIFEST
# =============================================================================

module_08_manifest <- tibble::tibble(
  artifact = c(
    "production_stage3_csv",
    "current_stage3_csv",
    "final_stage3_rds",
    "missing_day_predictions_rds",
    "missing_day_baked_predictors_rds",
    "missing_day_raw_predictions_rds"
  ),

  path =
    module_08_output_files,

  bytes =
    file.info(
      module_08_output_files
    )$size,

  rows = c(
    nrow(
      traff_tbl_all_w_missing
    ),

    nrow(
      traff_tbl_all_w_missing
    ),

    nrow(
      traff_tbl_all_w_missing
    ),

    nrow(
      train_prediction_xg_missing
    ),

    if (
      is.null(
        traffic_recipe_missing
      )
    ) {
      0L
    } else {
      nrow(
        traffic_recipe_missing
      )
    },

    nrow(
      raw_predictions
    )
  )
)

manifest_output_file <- file.path(
  module_08_dir,
  "module_08_output_manifest.csv"
)

readr::write_csv(
  module_08_manifest,
  manifest_output_file,
  na = ""
)

validate_file(
  manifest_output_file,
  "Module 08 output manifest"
)


# =============================================================================
# STATUS RECONCILIATION
# =============================================================================

status_summary <- traff_tbl_all_w_missing %>%
  dplyr::count(
    complete_day_status,
    name = "rows"
  ) %>%
  dplyr::arrange(
    complete_day_status
  )

status_summary_file <- file.path(
  module_08_dir,
  "complete_day_status_summary.csv"
)

readr::write_csv(
  status_summary,
  status_summary_file,
  na = ""
)

validate_file(
  status_summary_file,
  "Module 08 status summary"
)

message("")
message("Final status summary:")

print(
  status_summary
)


# =============================================================================
# MODULE SUMMARY
# =============================================================================

message("")
message("============================================================")
message("STAGE 1 MODULE 08 COMPLETE")
message("============================================================")

message(
  "Complete days: ",
  format(
    nrow(
      traff_tbl_complete
    ),
    big.mark = ","
  )
)

message(
  "Zero-transaction days: ",
  format(
    nrow(
      traff_tbl_zero_trans
    ),
    big.mark = ","
  )
)

message(
  "Predicted missing days: ",
  format(
    nrow(
      train_prediction_xg_missing
    ),
    big.mark = ","
  )
)

message(
  "Final total rows: ",
  format(
    nrow(
      traff_tbl_all_w_missing
    ),
    big.mark = ","
  )
)

message(
  "Production CSV output: ",
  production_traffic_output_file
)

message(
  "Production CSV bytes: ",
  format(
    file.info(
      production_traffic_output_file
    )$size,
    big.mark = ","
  )
)

message(
  "Stable current CSV output: ",
  current_traffic_output_file
)

message(
  "Final RDS output: ",
  traffic_output_rds
)

message(
  "Prediction RDS output: ",
  prediction_output_rds
)

message(
  "Output manifest: ",
  manifest_output_file
)

message(
  "MODULE 08 FINISHED"
)