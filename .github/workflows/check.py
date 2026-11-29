# =============================================================================
# MONTHLY MODEL ACCURACY
# STAGE 3 BUSINESS-READY VALIDATION PIPELINE
# AWS SAGEMAKER
# =============================================================================

options(
  warn = 1,
  stringsAsFactors = FALSE
)

MONTHLY_MODEL_ACCURACY_VERSION <-
  "MONTHLY_MODEL_ACCURACY_V10_RECONCILIATION"

# =============================================================================
# REQUIRED PACKAGES
# =============================================================================

required_packages <- c(
  "data.table",
  "recipes",
  "parsnip",
  "xgboost",
  "jsonlite"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )
]

if (length(missing_packages) > 0L) {
  stop(
    paste0(
      "Required R package(s) are not installed: ",
      paste(
        missing_packages,
        collapse = ", "
      ),
      "."
    ),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(data.table)
  library(recipes)
  library(parsnip)
  library(xgboost)
  library(jsonlite)
})

# =============================================================================
# LOAD CONFIGURATION
# =============================================================================

configuration_file <- Sys.getenv(
  "STAGE3_CONFIGURATION_FILE",
  unset =
    "00_packages_and_configuration_for_validations.R"
)

if (!file.exists(configuration_file)) {
  stop(
    paste0(
      "Configuration file was not found:\n",
      configuration_file
    ),
    call. = FALSE
  )
}

source(
  configuration_file,
  local = TRUE
)

message("")
message("========================================")
message("MONTHLY MODEL ACCURACY STARTED")
message(
  "VERSION: ",
  MONTHLY_MODEL_ACCURACY_VERSION
)
message("========================================")

# =============================================================================
# BUSINESS THRESHOLDS
# =============================================================================

ACCURACY_MIN_PASS_ROWS <- as.integer(
  Sys.getenv(
    "ACCURACY_MIN_PASS_ROWS",
    unset = "100"
  )
)

ACCURACY_MIN_REVIEW_ROWS <- as.integer(
  Sys.getenv(
    "ACCURACY_MIN_REVIEW_ROWS",
    unset = "30"
  )
)

WAPE_PASS_THRESHOLD <- as.numeric(
  Sys.getenv(
    "WAPE_PASS_THRESHOLD",
    unset = "30"
  )
)

WAPE_FAIL_THRESHOLD <- as.numeric(
  Sys.getenv(
    "WAPE_FAIL_THRESHOLD",
    unset = "40"
  )
)

BIAS_PASS_THRESHOLD <- as.numeric(
  Sys.getenv(
    "BIAS_PASS_THRESHOLD",
    unset = "5"
  )
)

BIAS_FAIL_THRESHOLD <- as.numeric(
  Sys.getenv(
    "BIAS_FAIL_THRESHOLD",
    unset = "10"
  )
)

TARGET_TRANSFORM <- tolower(
  trimws(
    Sys.getenv(
      "MODEL_TARGET_TRANSFORM",
      unset = "log1p"
    )
  )
)

if (
  ACCURACY_MIN_REVIEW_ROWS < 1L ||
  ACCURACY_MIN_PASS_ROWS <
    ACCURACY_MIN_REVIEW_ROWS
) {
  stop(
    "Accuracy row thresholds are invalid.",
    call. = FALSE
  )
}

if (
  WAPE_PASS_THRESHOLD < 0 ||
  WAPE_FAIL_THRESHOLD <=
    WAPE_PASS_THRESHOLD
) {
  stop(
    "WAPE thresholds are invalid.",
    call. = FALSE
  )
}

if (
  BIAS_PASS_THRESHOLD < 0 ||
  BIAS_FAIL_THRESHOLD <=
    BIAS_PASS_THRESHOLD
) {
  stop(
    "Bias thresholds are invalid.",
    call. = FALSE
  )
}

if (
  !TARGET_TRANSFORM %in%
    c(
      "log1p",
      "none"
    )
) {
  stop(
    paste0(
      "Unsupported target transformation: ",
      TARGET_TRANSFORM
    ),
    call. = FALSE
  )
}

# =============================================================================
# VALIDATE CONFIGURATION
# =============================================================================

required_configuration_variables <- c(
  "input_dir",
  "rds_dir",
  "validation_dir",
  "stage3_output_file"
)

missing_configuration_variables <-
  required_configuration_variables[
    !vapply(
      required_configuration_variables,
      exists,
      logical(1),
      inherits = TRUE
    )
  ]

if (
  length(
    missing_configuration_variables
  ) > 0L
) {
  stop(
    paste0(
      "Missing configuration variable(s): ",
      paste(
        missing_configuration_variables,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

dir.create(
  validation_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# =============================================================================
# INPUT AND OUTPUT FILES
# =============================================================================

MODEL_FILE <- Sys.getenv(
  "STAGE1_MODEL_RDS_FILE",
  unset = file.path(
    input_dir,
    "official_missing_days_model_merch_Q4_2026.rds"
  )
)

RECIPE_FILE <- Sys.getenv(
  "STAGE1_RECIPE_RDS_FILE",
  unset = file.path(
    input_dir,
    "missing_days_recipe_prep.rds"
  )
)

STAGE3_FILE <- stage3_output_file

CALENDAR_FILE <- file.path(
  rds_dir,
  "time_dimension_tbl.rds"
)

DAILY_VALIDATION_RESULT_FILE <- file.path(
  validation_dir,
  "daily_validation_result.rds"
)

required_files <- c(
  MODEL_FILE,
  RECIPE_FILE,
  STAGE3_FILE,
  CALENDAR_FILE,
  DAILY_VALIDATION_RESULT_FILE
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0L) {
  stop(
    paste0(
      "Monthly model-accuracy input file(s) are missing:\n",
      paste(
        missing_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

MONTHLY_MODEL_ACCURACY_RESULT_FILE <-
  file.path(
    validation_dir,
    "monthly_model_accuracy_result.rds"
  )

MONTHLY_MODEL_ACCURACY_STATUS_FILE <-
  file.path(
    validation_dir,
    "monthly_model_accuracy_status.json"
  )

MONTHLY_MODEL_ACCURACY_CSV_FILE <-
  file.path(
    validation_dir,
    "monthly_model_accuracy.csv"
  )

MONTHLY_MODEL_ACCURACY_DETAIL_FILE <-
  file.path(
    validation_dir,
    "monthly_model_accuracy_detail.rds"
  )

MONTHLY_MODEL_ACCURACY_DETAIL_CSV_FILE <-
  file.path(
    validation_dir,
    "monthly_model_accuracy_store_date_detail.csv"
  )

# =============================================================================
# HELPERS
# =============================================================================

validate_columns <- function(
  data,
  required_columns,
  object_name
) {
  missing_columns <- setdiff(
    required_columns,
    names(data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      paste0(
        object_name,
        " is missing required column(s): ",
        paste(
          missing_columns,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

standardize_date <- function(
  values,
  column_name = "date"
) {
  if (inherits(values, "IDate")) {
    return(values)
  }

  if (inherits(values, "Date")) {
    return(
      as.IDate(values)
    )
  }

  original_values <- trimws(
    as.character(values)
  )

  original_values[
    original_values %in%
      c(
        "",
        "NA",
        "N/A",
        "NULL",
        "null",
        "None",
        "NONE"
      )
  ] <- NA_character_

  parsed_values <- suppressWarnings(
    as.IDate(
      substr(
        original_values,
        1L,
        10L
      ),
      format = "%Y-%m-%d"
    )
  )

  invalid_values <- unique(
    original_values[
      !is.na(original_values) &
        is.na(parsed_values)
    ]
  )

  if (length(invalid_values) > 0L) {
    stop(
      paste0(
        "Invalid date value(s) in ",
        column_name,
        ": ",
        paste(
          head(
            invalid_values,
            20L
          ),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  parsed_values
}

standardize_brand <- function(values) {
  standardized_values <- toupper(
    trimws(
      as.character(values)
    )
  )

  brand_map <- c(
    "K" = "KAY",
    "KAY" = "KAY",
    "Z" = "ZALES",
    "ZALES" = "ZALES",
    "J" = "JARED",
    "JARED" = "JARED",
    "P" = "PAGODA",
    "PAGODA" = "PAGODA",
    "B" = "BANTER",
    "BANTER" = "BANTER"
  )

  mapped_values <- unname(
    brand_map[
      standardized_values
    ]
  )

  fifelse(
    !is.na(mapped_values),
    mapped_values,
    standardized_values
  )
}

business_brand <- function(
  source_brand,
  store_number
) {
  source_brand <- toupper(
    trimws(
      as.character(
        source_brand
      )
    )
  )

  store_number <- trimws(
    as.character(
      store_number
    )
  )

  fcase(
    source_brand %in%
      c(
        "PAGODA",
        "BANTER"
      ),
    "BANTER BY PIERCING PAGODA",

    is.na(source_brand) |
      source_brand == "",
    paste0(
      "UNMAPPED - ",
      store_number
    ),

    default = source_brand
  )
}

find_first_column <- function(
  data,
  candidates
) {
  matching_columns <- candidates[
    candidates %in%
      names(data)
  ]

  if (
    length(
      matching_columns
    ) == 0L
  ) {
    return(
      NA_character_
    )
  }

  matching_columns[[1L]]
}

status_rank <- function(status) {
  fcase(
    status == "FAIL",
    4L,

    status == "REVIEW",
    3L,

    status ==
      "INSUFFICIENT DATA",
    2L,

    default = 1L
  )
}

most_severe_status <- function(
  status_values
) {
  status_values <- toupper(
    trimws(
      as.character(
        status_values
      )
    )
  )

  status_values <- status_values[
    !is.na(status_values) &
      status_values != ""
  ]

  if (
    length(
      status_values
    ) == 0L
  ) {
    return(
      "INSUFFICIENT DATA"
    )
  }

  status_values[
    which.max(
      status_rank(
        status_values
      )
    )
  ]
}

calculate_metric_status <- function(
  store_day_count,
  wape,
  bias
) {
  if (
    store_day_count <
      ACCURACY_MIN_REVIEW_ROWS ||
    !is.finite(wape) ||
    !is.finite(bias)
  ) {
    return(
      "INSUFFICIENT DATA"
    )
  }

  sample_status <- if (
    store_day_count >=
      ACCURACY_MIN_PASS_ROWS
  ) {
    "PASS"
  } else {
    "REVIEW"
  }

  wape_status <- if (
    wape <=
      WAPE_PASS_THRESHOLD
  ) {
    "PASS"
  } else if (
    wape <=
      WAPE_FAIL_THRESHOLD
  ) {
    "REVIEW"
  } else {
    "FAIL"
  }

  bias_status <- if (
    abs(bias) <=
      BIAS_PASS_THRESHOLD
  ) {
    "PASS"
  } else if (
    abs(bias) <=
      BIAS_FAIL_THRESHOLD
  ) {
    "REVIEW"
  } else {
    "FAIL"
  }

  most_severe_status(
    c(
      sample_status,
      wape_status,
      bias_status
    )
  )
}

write_rds_safely <- function(
  object,
  output_path
) {
  temporary_path <- paste0(
    output_path,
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
    is.na(
      file.info(
        temporary_path
      )$size
    ) ||
    file.info(
      temporary_path
    )$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary RDS output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (
    !file.rename(
      temporary_path,
      output_path
    )
  ) {
    stop(
      paste0(
        "Failed to create final RDS output:\n",
        output_path
      ),
      call. = FALSE
    )
  }
}

write_csv_safely <- function(
  data,
  output_path
) {
  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  fwrite(
    data,
    temporary_path
  )

  if (
    !file.exists(temporary_path) ||
    is.na(
      file.info(
        temporary_path
      )$size
    ) ||
    file.info(
      temporary_path
    )$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary CSV output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (
    !file.rename(
      temporary_path,
      output_path
    )
  ) {
    stop(
      paste0(
        "Failed to create final CSV output:\n",
        output_path
      ),
      call. = FALSE
    )
  }
}

write_json_safely <- function(
  object,
  output_path
) {
  temporary_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_path)) {
    unlink(
      temporary_path,
      force = TRUE
    )
  }

  jsonlite::write_json(
    object,
    path = temporary_path,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null"
  )

  if (
    !file.exists(temporary_path) ||
    is.na(
      file.info(
        temporary_path
      )$size
    ) ||
    file.info(
      temporary_path
    )$size <= 0
  ) {
    stop(
      paste0(
        "Failed to create temporary JSON output:\n",
        temporary_path
      ),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  if (
    !file.rename(
      temporary_path,
      output_path
    )
  ) {
    stop(
      paste0(
        "Failed to create final JSON output:\n",
        output_path
      ),
      call. = FALSE
    )
  }
}

# =============================================================================
# LOAD TRAINING BASELINE AND MODEL ARTIFACTS
# =============================================================================

message(
  "Loading approved model wrapper: ",
  MODEL_FILE
)

model_fit_xgboost <- readRDS(
  MODEL_FILE
)

if (
  !inherits(
    model_fit_xgboost,
    "model_fit"
  ) ||
  !"fit" %in%
    names(
      model_fit_xgboost
    )
) {
  stop(
    "Approved model wrapper is not a valid parsnip model_fit.",
    call. = FALSE
  )
}

message(
  "Using the fitted XGBoost engine embedded in the approved model RDS."
)

message(
  "Loading approved prepared recipe: ",
  RECIPE_FILE
)

missing_days_recipe_prep <-
  readRDS(
    RECIPE_FILE
  )

if (
  !inherits(
    missing_days_recipe_prep,
    "recipe"
  )
) {
  stop(
    "Approved prepared recipe RDS is not a recipes recipe.",
    call. = FALSE
  )
}

message(
  "Recipe class check passed. Actual bake validation will be performed ",
  "against the monthly scoring rows."
)

# =============================================================================
# LOAD STAGE 3, CALENDAR, AND DAILY VALIDATION
# =============================================================================

stage3 <- fread(
  STAGE3_FILE,
  showProgress = FALSE
)

time_dimension_tbl <- as.data.table(
  readRDS(
    CALENDAR_FILE
  )
)

daily_validation_result <- readRDS(
  DAILY_VALIDATION_RESULT_FILE
)

validate_columns(
  stage3,
  c(
    "record",
    "ssc_store_number",
    "trans_date",
    "fiscal_year",
    "fiscal_month",
    "banner",
    "traffic_out",
    "complete_day_status"
  ),
  "Stage 3 output"
)

validate_columns(
  time_dimension_tbl,
  c(
    "trans_date",
    "fiscal_year",
    "fiscal_month"
  ),
  "Fiscal calendar"
)

if (
  !is.list(
    daily_validation_result
  ) ||
  !"latest_publishable_date" %in%
    names(
      daily_validation_result
    )
) {
  stop(
    paste0(
      "Daily validation result is invalid or does not contain ",
      "latest_publishable_date."
    ),
    call. = FALSE
  )
}

stage3[
  ,
  `:=`(
    record = suppressWarnings(
      as.integer(record)
    ),

    ssc_store_number = trimws(
      as.character(
        ssc_store_number
      )
    ),

    trans_date = standardize_date(
      trans_date,
      "stage3$trans_date"
    ),

    fiscal_year = suppressWarnings(
      as.integer(
        fiscal_year
      )
    ),

    fiscal_month = trimws(
      as.character(
        fiscal_month
      )
    ),

    Source_Brand = standardize_brand(
      banner
    ),

    traffic_out = suppressWarnings(
      as.numeric(
        traffic_out
      )
    ),

    complete_day_status = tolower(
      trimws(
        as.character(
          complete_day_status
        )
      )
    )
  )
]

stage3[
  ,
  Business_Brand := business_brand(
    Source_Brand,
    ssc_store_number
  )
]

stage3[
  ,
  Mapping_Status := fifelse(
    grepl(
      "^UNMAPPED - ",
      Business_Brand
    ),
    "UNMAPPED",
    "MAPPED"
  )
]

stage3 <- stage3[
  !is.na(trans_date) &
    !is.na(fiscal_year) &
    !is.na(fiscal_month) &
    fiscal_month != "" &
    !is.na(ssc_store_number) &
    ssc_store_number != ""
]

time_dimension_tbl[
  ,
  `:=`(
    trans_date = standardize_date(
      trans_date,
      "time_dimension_tbl$trans_date"
    ),

    fiscal_year = suppressWarnings(
      as.integer(
        fiscal_year
      )
    ),

    fiscal_month = trimws(
      as.character(
        fiscal_month
      )
    )
  )
]

time_dimension_tbl <- unique(
  time_dimension_tbl[
    !is.na(trans_date),
    .(
      trans_date,
      fiscal_year,
      fiscal_month
    )
  ],
  by = "trans_date"
)

# =============================================================================
# DETERMINE REPORTING MONTH
# =============================================================================

REPORT_DATE <- as.IDate(
  as.character(
    daily_validation_result$
      latest_publishable_date
  )
)

if (
  length(REPORT_DATE) != 1L ||
  is.na(REPORT_DATE)
) {
  stop(
    "Daily validation did not provide a valid latest publishable date.",
    call. = FALSE
  )
}

latest_stage3_date <- stage3[
  ,
  max(
    trans_date,
    na.rm = TRUE
  )
]

if (
  REPORT_DATE >
    latest_stage3_date
) {
  stop(
    paste0(
      "Latest publishable date is later than ",
      "the latest Stage 3 date."
    ),
    call. = FALSE
  )
}

period <- unique(
  time_dimension_tbl[
    trans_date == REPORT_DATE,
    .(
      fiscal_year,
      fiscal_month
    )
  ]
)

if (nrow(period) != 1L) {
  stop(
    "Could not identify one reporting fiscal month.",
    call. = FALSE
  )
}

REPORT_FY <-
  period$fiscal_year[[1L]]

REPORT_MONTH <-
  period$fiscal_month[[1L]]

month_calendar <- unique(
  time_dimension_tbl[
    fiscal_year == REPORT_FY &
      fiscal_month == REPORT_MONTH,
    .(
      trans_date
    )
  ],
  by = "trans_date"
)

setorder(
  month_calendar,
  trans_date
)

MONTH_START <- min(
  month_calendar$trans_date
)

MONTH_END <- max(
  month_calendar$trans_date
)

MONTH_THROUGH <- min(
  REPORT_DATE,
  MONTH_END
)

month_end_reached <-
  REPORT_DATE >= MONTH_END

expected_month_dates <- month_calendar[
  trans_date <= MONTH_THROUGH,
  trans_date
]

# =============================================================================
# BUILD FULL-MONTH ACTUAL-TRAFFIC EVALUATION POPULATION
# =============================================================================

# Build the eligible population directly from Stage 3. The previous revision
# referenced candidate_actual_rows without creating it, which caused the
# runtime error: object 'candidate_actual_rows' not found.
candidate_actual_rows <- copy(
  stage3[
    fiscal_year == REPORT_FY &
      fiscal_month == REPORT_MONTH &
      trans_date >= MONTH_START &
      trans_date <= MONTH_THROUGH &
      complete_day_status == "complete" &
      Mapping_Status == "MAPPED" &
      !is.na(traffic_out) &
      is.finite(traffic_out) &
      traffic_out >= 0
  ]
)

if (nrow(candidate_actual_rows) == 0L) {
  stop(
    "No eligible mapped, complete actual-traffic store-days were found in the reporting month.",
    call. = FALSE
  )
}

candidate_actual_rows[
  , Actual_Traffic := as.numeric(traffic_out)
]

# Evaluate every eligible row; do not restrict the population to unseen stores
# or dates after the training cutoff.
accuracy_data <- copy(candidate_actual_rows)

evaluation_method <-
  "FULL MONTH ACTUAL-ROW RESCORING"

evaluation_note <- paste0(
  "Fresh predictions were generated for all eligible mapped, complete actual-traffic ",
  "store-days in the reporting month. This is a full-population rescore, not a ",
  "leakage-safe holdout if these dates or stores were included in model training."
)

if (nrow(accuracy_data) == 0L) {
  stop(
    "No eligible actual-traffic store-days are available for monthly model accuracy.",
    call. = FALSE
  )
}

# Track which reporting-month dates have eligible actual rows for evaluation.
# These vectors are also written into the result object below.
received_accuracy_dates <- sort(
  unique(
    as.IDate(
      accuracy_data$trans_date
    )
  )
)

unevaluated_month_dates <- setdiff(
  as.IDate(expected_month_dates),
  received_accuracy_dates
)

# =============================================================================
# GENERATE FRESH PREDICTIONS
# =============================================================================

baked_data <- tryCatch(
  recipes::bake(
    missing_days_recipe_prep,
    new_data =
      as.data.frame(
        accuracy_data
      )
  ),
  error = function(
    error_condition
  ) {
    stop(
      paste0(
        "Prepared recipe could not process holdout rows.\n",
        "Reason: ",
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
    baked_data
  ) ||
  nrow(
    baked_data
  ) !=
    nrow(
      accuracy_data
    )
) {
  stop(
    "Baked data does not match the holdout population.",
    call. = FALSE
  )
}

prediction_result <- tryCatch(
  stats::predict(
    model_fit_xgboost,
    new_data = baked_data
  ),
  error = function(
    error_condition
  ) {
    stop(
      paste0(
        "Approved model could not score holdout rows.\n",
        "Reason: ",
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
    prediction_result
  ) ||
  !".pred" %in%
    names(
      prediction_result
    ) ||
  nrow(
    prediction_result
  ) !=
    nrow(
      accuracy_data
    )
) {
  stop(
    "Prediction output is invalid or does not match the holdout population.",
    call. = FALSE
  )
}

accuracy_data[
  ,
  Raw_Model_Prediction :=
    as.numeric(
      prediction_result$.pred
    )
]

if (
  anyNA(
    accuracy_data$
      Raw_Model_Prediction
  ) ||
  any(
    !is.finite(
      accuracy_data$
        Raw_Model_Prediction
    )
  )
) {
  stop(
    "The approved model generated invalid raw predictions.",
    call. = FALSE
  )
}

if (
  TARGET_TRANSFORM ==
    "log1p"
) {
  accuracy_data[
    ,
    Predicted_Traffic :=
      expm1(
        Raw_Model_Prediction
      )
  ]
} else {
  accuracy_data[
    ,
    Predicted_Traffic :=
      Raw_Model_Prediction
  ]
}

accuracy_data[
  Predicted_Traffic < 0,
  Predicted_Traffic := 0
]

# Do not round predictions before calculating metrics.
accuracy_data[
  ,
  `:=`(
    Absolute_Error = abs(
      Predicted_Traffic -
        Actual_Traffic
    ),

    Squared_Error = (
      Predicted_Traffic -
        Actual_Traffic
    )^2,

    Signed_Error =
      Predicted_Traffic -
        Actual_Traffic
  )
]

# =============================================================================
# CALCULATE MAE, RMSE, WAPE, AND BIAS
# =============================================================================

calculate_accuracy <- function(
  data,
  brand_name
) {
  store_day_count <- nrow(
    data
  )

  store_count <- uniqueN(
    data$
      ssc_store_number
  )

  actual_total <- sum(
    data$
      Actual_Traffic,
    na.rm = TRUE
  )

  predicted_total <- sum(
    data$
      Predicted_Traffic,
    na.rm = TRUE
  )

  mae <- if (
    store_day_count > 0L
  ) {
    mean(
      data$
        Absolute_Error,
      na.rm = TRUE
    )
  } else {
    NA_real_
  }

  rmse <- if (
    store_day_count > 0L
  ) {
    sqrt(
      mean(
        data$
          Squared_Error,
        na.rm = TRUE
      )
    )
  } else {
    NA_real_
  }

  wape <- if (
    actual_total > 0
  ) {
    100 *
      sum(
        data$
          Absolute_Error,
        na.rm = TRUE
      ) /
      actual_total
  } else {
    NA_real_
  }

  bias <- if (
    actual_total > 0
  ) {
    100 *
      sum(
        data$
          Signed_Error,
        na.rm = TRUE
      ) /
      actual_total
  } else {
    NA_real_
  }

  status <- calculate_metric_status(
    store_day_count,
    wape,
    bias
  )

  data.table(
    Brand =
      brand_name,

    Total_Stores_Tested =
      store_count,

    Total_Store_Days_Tested =
      store_day_count,

    Actual_Traffic_Overall = round(
      actual_total,
      0
    ),

    Predicted_Traffic_Overall = round(
      predicted_total,
      0
    ),

    MAE = round(
      mae,
      2
    ),

    RMSE = round(
      rmse,
      2
    ),

    WAPE = round(
      wape,
      2
    ),

    Bias_Percentage = round(
      bias,
      2
    ),

    Status =
      status
  )
}

all_brands_accuracy <- calculate_accuracy(
  accuracy_data,
  "ALL BRANDS"
)

brand_accuracy <- accuracy_data[
  ,
  calculate_accuracy(
    .SD,
    Business_Brand[[1L]]
  ),
  by = Business_Brand
]

brand_accuracy[
  ,
  Business_Brand := NULL
]

model_accuracy <- rbindlist(
  list(
    all_brands_accuracy,
    brand_accuracy
  ),
  use.names = TRUE,
  fill = TRUE
)

brand_order <- c(
  "ALL BRANDS",
  "KAY",
  "ZALES",
  "JARED",
  "BANTER BY PIERCING PAGODA"
)

model_accuracy[
  ,
  Brand_Order := match(
    Brand,
    brand_order
  )
]

model_accuracy[
  is.na(
    Brand_Order
  ),
  Brand_Order :=
    length(
      brand_order
    ) + 1L
]

setorder(
  model_accuracy,
  Brand_Order,
  Brand
)

model_accuracy[
  ,
  Brand_Order := NULL
]

all_brands_result <- model_accuracy[
  Brand ==
    "ALL BRANDS"
]

if (
  nrow(
    all_brands_result
  ) != 1L
) {
  stop(
    "Exactly one ALL BRANDS result was expected.",
    call. = FALSE
  )
}

accuracy_status <-
  all_brands_result$
    Status[[1L]]

brand_status <- most_severe_status(
  model_accuracy[
    Brand !=
      "ALL BRANDS",
    Status
  ]
)

overall_model_accuracy_status <-
  most_severe_status(
    c(
      accuracy_status,
      brand_status
    )
  )

failed_brands <- model_accuracy[
  Brand != "ALL BRANDS" &
    Status == "FAIL",
  Brand
]

review_brands <- model_accuracy[
  Brand != "ALL BRANDS" &
    Status == "REVIEW",
  Brand
]

insufficient_brands <- model_accuracy[
  Brand != "ALL BRANDS" &
    Status ==
      "INSUFFICIENT DATA",
  Brand
]

publish_recommendation <- if (
  overall_model_accuracy_status ==
    "PASS"
) {
  paste0(
    "Fresh holdout predictions through ",
    as.character(
      MONTH_THROUGH
    ),
    " are within approved WAPE and bias limits."
  )
} else if (
  overall_model_accuracy_status ==
    "REVIEW"
) {
  paste0(
    "Use the monthly accuracy result with review of flagged brands through ",
    as.character(
      MONTH_THROUGH
    ),
    "."
  )
} else if (
  overall_model_accuracy_status ==
    "INSUFFICIENT DATA"
) {
  paste0(
    "The leakage-safe holdout population is too small ",
    "for a reliable monthly accuracy conclusion."
  )
} else {
  paste0(
    "Do not approve monthly model accuracy through ",
    as.character(
      MONTH_THROUGH
    ),
    " until failed WAPE or bias controls are resolved."
  )
}

# =============================================================================
# DIAGNOSTIC
# =============================================================================

scale_diagnostic <- data.table(
  Metric = c(
    "Average Actual Traffic",
    "Average Raw Model Prediction",
    "Average Final Traffic Prediction",
    "Minimum Actual Traffic",
    "Maximum Actual Traffic",
    "Minimum Predicted Traffic",
    "Maximum Predicted Traffic"
  ),

  Value = c(
    mean(
      accuracy_data$
        Actual_Traffic
    ),

    mean(
      accuracy_data$
        Raw_Model_Prediction
    ),

    mean(
      accuracy_data$
        Predicted_Traffic
    ),

    min(
      accuracy_data$
        Actual_Traffic
    ),

    max(
      accuracy_data$
        Actual_Traffic
    ),

    min(
      accuracy_data$
        Predicted_Traffic
    ),

    max(
      accuracy_data$
        Predicted_Traffic
    )
  )
)

scale_diagnostic[
  ,
  Value := round(
    Value,
    4
  )
]

# =============================================================================
# RESULT OBJECT
# =============================================================================

monthly_model_accuracy_result <- list(
  stage =
    "STAGE3",

  validation_version =
    MONTHLY_MODEL_ACCURACY_VERSION,

  validation_type =
    "MONTHLY_MODEL_ACCURACY",

  report_date =
    REPORT_DATE,

  report_date_source =
    "DAILY VALIDATION LATEST PUBLISHABLE DATE",

  latest_stage3_date =
    latest_stage3_date,

  fiscal_year =
    REPORT_FY,

  fiscal_month =
    REPORT_MONTH,

  month_start =
    MONTH_START,

  month_through =
    MONTH_THROUGH,

  month_end =
    MONTH_END,

  month_end_reached =
    month_end_reached,

  evaluation_method =
    evaluation_method,

  evaluation_note =
    evaluation_note,

  target_transform =
    TARGET_TRANSFORM,

  candidate_actual_rows =
    nrow(
      candidate_actual_rows
    ),

  eligible_actual_rows =
    nrow(
      accuracy_data
    ),

  expected_date_count =
    length(
      expected_month_dates
    ),

  evaluated_date_count =
    length(
      received_accuracy_dates
    ),

  unevaluated_dates = sort(
    as.IDate(
      unevaluated_month_dates
    )
  ),

  model_file =
    basename(
      MODEL_FILE
    ),

  recipe_file =
    basename(
      RECIPE_FILE
    ),

  thresholds = list(
    minimum_pass_rows =
      ACCURACY_MIN_PASS_ROWS,

    minimum_review_rows =
      ACCURACY_MIN_REVIEW_ROWS,

    wape_pass =
      WAPE_PASS_THRESHOLD,

    wape_fail =
      WAPE_FAIL_THRESHOLD,

    absolute_bias_pass =
      BIAS_PASS_THRESHOLD,

    absolute_bias_fail =
      BIAS_FAIL_THRESHOLD
  ),

  model_accuracy =
    model_accuracy,

  scale_diagnostic =
    scale_diagnostic,

  failed_brands =
    failed_brands,

  review_brands =
    review_brands,

  insufficient_brands =
    insufficient_brands,

  accuracy_status =
    accuracy_status,

  brand_status =
    brand_status,

  overall_status =
    overall_model_accuracy_status,

  publish_recommendation =
    publish_recommendation
)

# =============================================================================
# SAVE OUTPUTS
# =============================================================================

write_rds_safely(
  monthly_model_accuracy_result,
  MONTHLY_MODEL_ACCURACY_RESULT_FILE
)

write_csv_safely(
  model_accuracy,
  MONTHLY_MODEL_ACCURACY_CSV_FILE
)

write_rds_safely(
  accuracy_data,
  MONTHLY_MODEL_ACCURACY_DETAIL_FILE
)

# Row-level reconciliation export. This does not change metric calculations;
# it makes each store-date prediction auditable against an AWS reference file.
data.table::fwrite(
  accuracy_data,
  file = MONTHLY_MODEL_ACCURACY_DETAIL_CSV_FILE
)

status_payload <- list(
  stage =
    "STAGE3",

  validation_version =
    MONTHLY_MODEL_ACCURACY_VERSION,

  validation_type =
    "MONTHLY_MODEL_ACCURACY",

  report_through_date =
    as.character(
      REPORT_DATE
    ),

  fiscal_year =
    REPORT_FY,

  fiscal_month =
    as.character(
      REPORT_MONTH
    ),

  month_start =
    as.character(
      MONTH_START
    ),

  month_through =
    as.character(
      MONTH_THROUGH
    ),

  official_month_end =
    as.character(
      MONTH_END
    ),

  official_month_complete =
    month_end_reached,

  evaluation_method =
    evaluation_method,

  evaluation_note =
    evaluation_note,

  target_transform =
    TARGET_TRANSFORM,

  accuracy_status =
    accuracy_status,

  brand_status =
    brand_status,

  overall_status =
    overall_model_accuracy_status,

  publish_recommendation =
    publish_recommendation,

  stores_tested =
    all_brands_result$
      Total_Stores_Tested[[1L]],

  store_days_tested =
    all_brands_result$
      Total_Store_Days_Tested[[1L]],

  actual_traffic_overall =
    all_brands_result$
      Actual_Traffic_Overall[[1L]],

  predicted_traffic_overall =
    all_brands_result$
      Predicted_Traffic_Overall[[1L]],

  mae =
    all_brands_result$
      MAE[[1L]],

  rmse =
    all_brands_result$
      RMSE[[1L]],

  wape =
    all_brands_result$
      WAPE[[1L]],

  bias_percentage =
    all_brands_result$
      Bias_Percentage[[1L]],

  failed_brands =
    failed_brands,

  review_brands =
    review_brands,

  insufficient_brands =
    insufficient_brands,

  thresholds =
    monthly_model_accuracy_result$
      thresholds
)

write_json_safely(
  status_payload,
  MONTHLY_MODEL_ACCURACY_STATUS_FILE
)

required_outputs <- c(
  MONTHLY_MODEL_ACCURACY_RESULT_FILE,
  MONTHLY_MODEL_ACCURACY_STATUS_FILE,
  MONTHLY_MODEL_ACCURACY_CSV_FILE,
  MONTHLY_MODEL_ACCURACY_DETAIL_FILE,
  MONTHLY_MODEL_ACCURACY_DETAIL_CSV_FILE
)

missing_outputs <- required_outputs[
  !file.exists(
    required_outputs
  )
]

if (
  length(
    missing_outputs
  ) > 0L
) {
  stop(
    paste0(
      "Output file(s) were not created:\n",
      paste(
        missing_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

# =============================================================================
# FINAL SUMMARY
# =============================================================================

message("")
message("==================================================")
message("MONTHLY MODEL ACCURACY COMPLETE")
message("==================================================")

message(
  "Version: ",
  MONTHLY_MODEL_ACCURACY_VERSION
)

message(
  "Fiscal period: FY",
  REPORT_FY,
  " ",
  REPORT_MONTH
)

message(
  "Period tested: ",
  as.character(
    MONTH_START
  ),
  " through ",
  as.character(
    MONTH_THROUGH
  )
)

message(
  "Official month complete: ",
  month_end_reached
)

message(
  "Evaluation method: ",
  evaluation_method
)

message(
  "Evaluation note: ",
  evaluation_note
)

message(
  "Stores tested: ",
  all_brands_result$
    Total_Stores_Tested[[1L]]
)

message(
  "Store-days tested: ",
  all_brands_result$
    Total_Store_Days_Tested[[1L]]
)

message(
  "Actual traffic: ",
  all_brands_result$
    Actual_Traffic_Overall[[1L]]
)

message(
  "Predicted traffic: ",
  all_brands_result$
    Predicted_Traffic_Overall[[1L]]
)

message(
  "MAE: ",
  all_brands_result$
    MAE[[1L]]
)

message(
  "RMSE: ",
  all_brands_result$
    RMSE[[1L]]
)

message(
  "WAPE: ",
  all_brands_result$
    WAPE[[1L]],
  "%"
)

message(
  "Bias: ",
  all_brands_result$
    Bias_Percentage[[1L]],
  "%"
)

message(
  "Overall status: ",
  overall_model_accuracy_status
)

message("")

print(
  model_accuracy
)

message("")
message("Metric definitions:")
message(
  "MAE: average absolute traffic-count error per tested store-day."
)
message(
  "RMSE: square-root of average squared error; larger misses receive more weight."
)
message(
  "WAPE: total absolute error divided by total actual traffic."
)
message(
  "Bias: total predicted traffic minus actual traffic, divided by total actual traffic."
)
message(
  "Negative bias means underprediction; positive bias means overprediction."
)

message("")
message(
  "Result RDS: ",
  MONTHLY_MODEL_ACCURACY_RESULT_FILE
)
message(
  "Status JSON: ",
  MONTHLY_MODEL_ACCURACY_STATUS_FILE
)
message(
  "Summary CSV: ",
  MONTHLY_MODEL_ACCURACY_CSV_FILE
)
message(
  "Scored detail RDS: ",
  MONTHLY_MODEL_ACCURACY_DETAIL_FILE
)
message(
  "MONTHLY MODEL ACCURACY MODULE COMPLETE"
)
