# =============================================================================
# STAGE 4 MODULE 03: MODEL SCORING AND FINAL OUTPUT
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("========================================")
message("STAGE 4 MODULE 03 STARTED")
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
      "Module 00 not found:\n",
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

module_02_dir <- file.path(
  rds_output_dir,
  "module02"
)

module_03_dir <- file.path(
  rds_output_dir,
  "module03"
)

dir.create(
  module_03_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

for (
  directory_path
  in c(
    module_01_dir,
    module_02_dir,
    module_03_dir,
    data_output_dir
  )
) {
  validate_directory(
    directory_path,
    "Stage 4 Module 03 directory"
  )
}


# =============================================================================
# INPUT HELPER
# =============================================================================

read_module_rds <- function(
  directory,
  object_name
) {
  input_path <- file.path(
    directory,
    paste0(
      object_name,
      ".rds"
    )
  )

  validate_file(
    input_path,
    paste0(
      "Module 03 input ",
      object_name
    )
  )

  tryCatch(
    {
      readRDS(
        input_path
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Module 03 could not read ",
          object_name,
          ":\n",
          input_path,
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
# LOAD MODULE INPUTS
# =============================================================================

traff_tbl_all <- read_module_rds(
  module_02_dir,
  "traff_tbl_all"
)

traff_tbl_all_w_missing_trans <- read_module_rds(
  module_02_dir,
  "traff_tbl_all_w_missing_trans"
)

traff_tbl_all_w_missing_no_trans <- read_module_rds(
  module_02_dir,
  "traff_tbl_all_w_missing_no_trans"
)

avg_traffic_day <- read_module_rds(
  module_02_dir,
  "avg_traffic_day"
)

transactions_master <- read_module_rds(
  module_01_dir,
  "transactions_master"
)

merch_net_sales <- read_module_rds(
  module_01_dir,
  "merch_net_sales"
)


# =============================================================================
# VALIDATE MODULE INPUT OBJECTS
# =============================================================================

required_objects <- list(
  traff_tbl_all =
    traff_tbl_all,

  traff_tbl_all_w_missing_trans =
    traff_tbl_all_w_missing_trans,

  traff_tbl_all_w_missing_no_trans =
    traff_tbl_all_w_missing_no_trans,

  avg_traffic_day =
    avg_traffic_day,

  transactions_master =
    transactions_master,

  merch_net_sales =
    merch_net_sales
)

non_data_frame_objects <- names(
  required_objects
)[
  !vapply(
    required_objects,
    is.data.frame,
    logical(1)
  )
]

if (
  length(
    non_data_frame_objects
  ) > 0L
) {
  stop(
    paste0(
      "Module 03 received non-data-frame inputs: ",
      paste(
        non_data_frame_objects,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

empty_required_objects <- names(
  required_objects
)[
  vapply(
    required_objects,
    nrow,
    integer(1)
  ) == 0L
]

allowed_empty_objects <- c(
  "traff_tbl_all_w_missing_no_trans"
)

invalid_empty_objects <- setdiff(
  empty_required_objects,
  allowed_empty_objects
)

if (
  length(
    invalid_empty_objects
  ) > 0L
) {
  stop(
    paste0(
      "Module 03 received empty required inputs: ",
      paste(
        invalid_empty_objects,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# LOAD APPROVED STAGE 2 MODEL AND RECIPE
# =============================================================================

validate_file(
  imputed_model_rds,
  "Approved Stage 2 model"
)

validate_file(
  imputed_recipe_file,
  "Approved Stage 2 prepared recipe"
)

model_fit_xgboost <- tryCatch(
  {
    readRDS(
      imputed_model_rds
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Approved Stage 2 model could not be read:\n",
        imputed_model_rds,
        "\nReason: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

traffic_recipe_prep <- tryCatch(
  {
    readRDS(
      imputed_recipe_file
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Approved Stage 2 prepared recipe could not be read:\n",
        imputed_recipe_file,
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
    model_fit_xgboost,
    "model_fit"
  ) ||
  !inherits(
    model_fit_xgboost$fit,
    "xgb.Booster"
  )
) {
  stop(
    paste0(
      "Approved Stage 2 model is not a valid ",
      "parsnip XGBoost model_fit."
    ),
    call. = FALSE
  )
}

if (
  !inherits(
    traffic_recipe_prep,
    "recipe"
  )
) {
  stop(
    "Approved Stage 2 prepared recipe is invalid.",
    call. = FALSE
  )
}


# =============================================================================
# NORMALIZE JOIN KEY TYPES
# =============================================================================

normalize_store_date_keys <- function(
  data,
  object_name
) {
  validate_required_columns(
    data,
    c(
      "ssc_store_number",
      "trans_date"
    ),
    object_name
  )

  data <- data %>%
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
      data$trans_date
    )
  ) {
    stop(
      paste0(
        object_name,
        " contains invalid trans_date values."
      ),
      call. = FALSE
    )
  }

  if (
    anyNA(
      data$ssc_store_number
    ) ||
    any(
      !nzchar(
        data$ssc_store_number
      )
    )
  ) {
    stop(
      paste0(
        object_name,
        " contains invalid store numbers."
      ),
      call. = FALSE
    )
  }

  data
}

traff_tbl_all <- normalize_store_date_keys(
  traff_tbl_all,
  "traff_tbl_all"
)

traff_tbl_all_w_missing_trans <-
  normalize_store_date_keys(
    traff_tbl_all_w_missing_trans,
    "traff_tbl_all_w_missing_trans"
  )

traff_tbl_all_w_missing_no_trans <-
  normalize_store_date_keys(
    traff_tbl_all_w_missing_no_trans,
    "traff_tbl_all_w_missing_no_trans"
  )

transactions_master <- normalize_store_date_keys(
  transactions_master,
  "transactions_master"
)

merch_net_sales <- normalize_store_date_keys(
  merch_net_sales,
  "merch_net_sales"
)

avg_traffic_day <- avg_traffic_day %>%
  dplyr::mutate(
    banner = trimws(
      as.character(
        banner
      )
    ),

    channel = trimws(
      as.character(
        channel
      )
    ),

    trans_date = as.Date(
      trans_date
    )
  )

if (
  anyNA(
    avg_traffic_day$trans_date
  )
) {
  stop(
    "avg_traffic_day contains invalid trans_date values.",
    call. = FALSE
  )
}


# =============================================================================
# VALIDATE LOOKUP KEYS
# =============================================================================

validate_required_columns(
  avg_traffic_day,
  c(
    "banner",
    "channel",
    "trans_date",
    "avg_traffic_day"
  ),
  "avg_traffic_day"
)

validate_required_columns(
  transactions_master,
  c(
    "ssc_store_number",
    "trans_date",
    "sales"
  ),
  "transactions_master"
)

validate_required_columns(
  merch_net_sales,
  c(
    "ssc_store_number",
    "trans_date",
    "merch_sales",
    "merch_transactions_cnt"
  ),
  "merch_net_sales"
)

if (
  anyDuplicated(
    avg_traffic_day[
      c(
        "banner",
        "channel",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "avg_traffic_day has duplicate join keys.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    transactions_master[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "transactions_master has duplicate store-date keys.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    merch_net_sales[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "merch_net_sales has duplicate store-date keys.",
    call. = FALSE
  )
}


# =============================================================================
# BUILD NON-COUNTER SCORING POPULATION
# =============================================================================

rows_before_avg_traffic_join <- nrow(
  traff_tbl_all
)

scoring_population <- traff_tbl_all %>%
  dplyr::left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    ),
    relationship = "many-to-one"
  )

if (
  nrow(
    scoring_population
  ) !=
  rows_before_avg_traffic_join
) {
  stop(
    paste0(
      "avg_traffic_day join changed the non-counter row count.\n",
      "Before: ",
      rows_before_avg_traffic_join,
      "\nAfter: ",
      nrow(
        scoring_population
      )
    ),
    call. = FALSE
  )
}

rows_before_transaction_master_join <- nrow(
  scoring_population
)

scoring_population <- scoring_population %>%
  dplyr::left_join(
    transactions_master %>%
      dplyr::rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    ),
    relationship = "many-to-one"
  )

if (
  nrow(
    scoring_population
  ) !=
  rows_before_transaction_master_join
) {
  stop(
    paste0(
      "transactions_master join changed the non-counter row count.\n",
      "Before: ",
      rows_before_transaction_master_join,
      "\nAfter: ",
      nrow(
        scoring_population
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# DETERMINE RECIPE INPUTS
# =============================================================================

recipe_inputs <- character(0)

if (
  is.data.frame(
    traffic_recipe_prep$var_info
  ) &&
  "variable" %in%
    names(
      traffic_recipe_prep$var_info
    )
) {
  recipe_inputs <- unique(
    as.character(
      traffic_recipe_prep$var_info$variable
    )
  )

  recipe_inputs <- recipe_inputs[
    !is.na(recipe_inputs) &
    nzchar(recipe_inputs)
  ]
}

if (
  "x" %in% recipe_inputs &&
  !"x" %in%
    names(
      scoring_population
    )
) {
  scoring_population$x <- 1
}

if (
  "x" %in%
  names(
    scoring_population
  )
) {
  scoring_population$x <- as.numeric(
    scoring_population$x
  )
}


# =============================================================================
# NORMALIZE RECIPE NOMINAL INPUTS
#
# Missing nominal values are replaced with NA. If the approved recipe does
# not include step_unknown() or step_novel(), recipes may still emit warnings.
# The scoring schema is validated against the fitted model afterward.
# =============================================================================

recipe_nominal_inputs <- intersect(
  recipe_inputs,
  names(
    scoring_population
  )[
    vapply(
      scoring_population,
      function(column_values) {
        is.character(column_values) ||
        is.factor(column_values)
      },
      logical(1)
    )
  ]
)

for (
  nominal_input
  in recipe_nominal_inputs
) {
  nominal_values <- trimws(
    as.character(
      scoring_population[[nominal_input]]
    )
  )

  nominal_values[
    is.na(nominal_values) |
    !nzchar(nominal_values)
  ] <- NA_character_

  scoring_population[[nominal_input]] <- nominal_values
}


# =============================================================================
# CLEAN NUMERIC INPUTS
# =============================================================================

numeric_columns <- names(
  scoring_population
)[
  vapply(
    scoring_population,
    is.numeric,
    logical(1)
  )
]

for (
  numeric_column
  in numeric_columns
) {
  numeric_values <- suppressWarnings(
    as.numeric(
      scoring_population[[numeric_column]]
    )
  )

  numeric_values[
    !is.finite(
      numeric_values
    )
  ] <- 0

  scoring_population[[numeric_column]] <- numeric_values
}


# =============================================================================
# VALIDATE SCORING POPULATION
# =============================================================================

validate_required_columns(
  scoring_population,
  c(
    "ssc_store_number",
    "trans_date",
    "transactions_cnt"
  ),
  "Non-counter scoring population"
)

if (
  anyNA(
    scoring_population$transactions_cnt
  ) ||
  any(
    !is.finite(
      scoring_population$transactions_cnt
    )
  )
) {
  stop(
    "Non-counter scoring population contains invalid transactions_cnt values.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    scoring_population[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "Non-counter scoring population contains duplicate store-date keys.",
    call. = FALSE
  )
}


# =============================================================================
# SPLIT ZERO AND SCOREABLE NON-COUNTER ROWS
# =============================================================================

traff_tbl_all_zeros <- scoring_population %>%
  dplyr::filter(
    transactions_cnt == 0
  )

traff_tbl_all_to_score <- scoring_population %>%
  dplyr::filter(
    transactions_cnt != 0
  )

if (
  nrow(
    traff_tbl_all_to_score
  ) == 0L
) {
  stop(
    "No non-counter rows are eligible for model scoring.",
    call. = FALSE
  )
}

missing_recipe_inputs <- setdiff(
  recipe_inputs,
  names(
    traff_tbl_all_to_score
  )
)

if (
  length(
    missing_recipe_inputs
  ) > 0L
) {
  stop(
    paste0(
      "Scoring data is missing recipe inputs: ",
      paste(
        missing_recipe_inputs,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# BAKE STAGE 2 FEATURES
# =============================================================================

traffic_recipe_impute <- tryCatch(
  {
    recipes::bake(
      traffic_recipe_prep,
      new_data =
        traff_tbl_all_to_score
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Stage 2 recipe bake failed: ",
        conditionMessage(
          error_condition
        )
      ),
      call. = FALSE
    )
  }
)

if (
  nrow(
    traffic_recipe_impute
  ) !=
  nrow(
    traff_tbl_all_to_score
  )
) {
  stop(
    paste0(
      "Recipe bake changed the scoring row count.\n",
      "Raw scoreable rows: ",
      nrow(
        traff_tbl_all_to_score
      ),
      "\nBaked rows: ",
      nrow(
        traffic_recipe_impute
      )
    ),
    call. = FALSE
  )
}

if (
  "traffic_out" %in%
  names(
    traffic_recipe_impute
  )
) {
  traffic_recipe_impute <-
    traffic_recipe_impute %>%
    dplyr::select(
      -traffic_out
    )
}

if (
  anyDuplicated(
    names(
      traffic_recipe_impute
    )
  ) > 0L
) {
  stop(
    "Baked scoring data contains duplicate predictor names.",
    call. = FALSE
  )
}

non_numeric_baked_columns <- names(
  traffic_recipe_impute
)[
  !vapply(
    traffic_recipe_impute,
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
      "Baked scoring data contains nonnumeric predictors: ",
      paste(
        non_numeric_baked_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# CLEAN BAKED PREDICTORS
#
# Important syntax correction:
#
# traffic_recipe_impute[[predictor_name]]
#
# Do not separate the two opening brackets.
# =============================================================================

for (
  predictor_name
  in names(
    traffic_recipe_impute
  )
) {
  predictor_values <- suppressWarnings(
    as.numeric(
      traffic_recipe_impute[[predictor_name]]
    )
  )

  predictor_values[
    !is.finite(
      predictor_values
    )
  ] <- NA_real_

  traffic_recipe_impute[[predictor_name]] <- predictor_values
}


# =============================================================================
# IMPORTANT R SYNTAX-SAFE REASSIGNMENT
#
# The preceding code is valid R, but use the direct double-bracket syntax
# below to avoid formatting systems splitting the brackets.
# =============================================================================

for (
  predictor_name
  in names(
    traffic_recipe_impute
  )
) {
  predictor_values <- suppressWarnings(
    as.numeric(
      traffic_recipe_impute[[predictor_name]]
    )
  )

  predictor_values[
    !is.finite(
      predictor_values
    )
  ] <- NA_real_

  traffic_recipe_impute[[predictor_name]] <-
    predictor_values
}


# =============================================================================
# VALIDATE BAKED PREDICTORS
# =============================================================================

entirely_missing_predictors <- names(
  traffic_recipe_impute
)[
  vapply(
    traffic_recipe_impute,
    function(predictor_values) {
      all(
        is.na(
          predictor_values
        )
      )
    },
    logical(1)
  )
]

if (
  length(
    entirely_missing_predictors
  ) > 0L
) {
  stop(
    paste0(
      "Baked predictors are entirely missing: ",
      paste(
        entirely_missing_predictors,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# ALIGN BAKED FEATURES TO FITTED MODEL
# =============================================================================

model_feature_names <-
  model_fit_xgboost$fit$feature_names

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
      traffic_recipe_impute
    )
  )

  extra_recipe_features <- setdiff(
    names(
      traffic_recipe_impute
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
        "Model/recipe feature mismatch.\n",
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

  traffic_recipe_impute <-
    traffic_recipe_impute[
      ,
      model_feature_names,
      drop = FALSE
    ]
}


# =============================================================================
# BUILD XGBOOST PREDICTION MATRIX
# =============================================================================

predictor_matrix <- as.matrix(
  traffic_recipe_impute
)

storage.mode(
  predictor_matrix
) <- "double"

if (
  nrow(
    predictor_matrix
  ) !=
  nrow(
    traff_tbl_all_to_score
  )
) {
  stop(
    "Prediction matrix row count does not match the scoreable population.",
    call. = FALSE
  )
}

if (
  ncol(
    predictor_matrix
  ) == 0L
) {
  stop(
    "Prediction matrix contains zero columns.",
    call. = FALSE
  )
}

prediction_matrix <- xgboost::xgb.DMatrix(
  data = predictor_matrix,
  missing = NA_real_,
  feature_names =
    colnames(
      predictor_matrix
    )
)


# =============================================================================
# SCORE NON-COUNTER ROWS
# =============================================================================

raw_predictions <- tryCatch(
  {
    predict(
      model_fit_xgboost$fit,
      newdata =
        prediction_matrix
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Stage 2 XGBoost scoring failed: ",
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
    raw_predictions
  ) !=
  nrow(
    traff_tbl_all_to_score
  )
) {
  stop(
    paste0(
      "Stage 2 prediction count does not match the scoring population.\n",
      "Predictions: ",
      length(
        raw_predictions
      ),
      "\nScoreable rows: ",
      nrow(
        traff_tbl_all_to_score
      )
    ),
    call. = FALSE
  )
}

if (
  anyNA(
    raw_predictions
  ) ||
  any(
    !is.finite(
      raw_predictions
    )
  )
) {
  stop(
    "Stage 2 model returned missing or non-finite predictions.",
    call. = FALSE
  )
}

train_prediction_xg_missing <-
  traff_tbl_all_to_score

train_prediction_xg_missing$traffic_out <-
  pmax(
    expm1(
      raw_predictions
    ),
    0
  )

train_prediction_xg_missing$complete_day_status <-
  "imputed"

train_prediction_xg_missing$Traffic_Source <-
  "STAGE4_NON_COUNTER_IMPUTATION"


# =============================================================================
# COUNTER TRAFFIC SOURCE PROVENANCE
# =============================================================================

validate_required_columns(
  traff_tbl_all_w_missing_trans,
  "complete_day_status",
  "Counter rows with transactions"
)

traff_tbl_all_w_missing_trans$Traffic_Source <-
  dplyr::case_when(
    traff_tbl_all_w_missing_trans$
      complete_day_status == "complete" ~
      "ACTUAL_COUNTER",

    traff_tbl_all_w_missing_trans$
      complete_day_status == "missing" ~
      "STAGE3_MISSING_DAY_PREDICTION",

    TRUE ~
      "STAGE3_COUNTER_OTHER"
  )

traff_tbl_all_w_missing_no_trans$Traffic_Source <-
  "COMPLETE_ZERO"

traff_tbl_all_zeros$Traffic_Source <-
  "STAGE4_COMPLETE_ZERO"


# =============================================================================
# ENRICH COUNTER POPULATIONS
# =============================================================================

counter_rows_before <- nrow(
  traff_tbl_all_w_missing_trans
)

counter_rows <-
  traff_tbl_all_w_missing_trans %>%
  dplyr::left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    ),
    relationship = "many-to-one"
  ) %>%
  dplyr::left_join(
    transactions_master %>%
      dplyr::rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    ),
    relationship = "many-to-one"
  )

if (
  nrow(
    counter_rows
  ) !=
  counter_rows_before
) {
  stop(
    "Counter-row enrichment changed the row count.",
    call. = FALSE
  )
}

counter_zero_rows_before <- nrow(
  traff_tbl_all_w_missing_no_trans
)

counter_zero_rows <-
  traff_tbl_all_w_missing_no_trans %>%
  dplyr::left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    ),
    relationship = "many-to-one"
  ) %>%
  dplyr::left_join(
    transactions_master %>%
      dplyr::rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    ),
    relationship = "many-to-one"
  )

if (
  nrow(
    counter_zero_rows
  ) !=
  counter_zero_rows_before
) {
  stop(
    "Counter zero-row enrichment changed the row count.",
    call. = FALSE
  )
}


# =============================================================================
# ALIGN POPULATION SCHEMAS
# =============================================================================

all_populations <- list(
  counter_rows,
  counter_zero_rows,
  traff_tbl_all_zeros,
  train_prediction_xg_missing
)

all_columns <- Reduce(
  union,
  lapply(
    all_populations,
    names
  )
)

all_populations <- lapply(
  all_populations,
  function(population_data) {
    missing_columns <- setdiff(
      all_columns,
      names(
        population_data
      )
    )

    for (
      missing_column
      in missing_columns
    ) {
      population_data[[missing_column]] <- NA
    }

    population_data[
      ,
      all_columns,
      drop = FALSE
    ]
  }
)


# =============================================================================
# COMBINE COUNTER AND NON-COUNTER TRAFFIC
# =============================================================================

traff_tbl_complete_missing_imputed <-
  dplyr::bind_rows(
    all_populations
  )

expected_rows <- (
  nrow(counter_rows) +
  nrow(counter_zero_rows) +
  nrow(traff_tbl_all_zeros) +
  nrow(train_prediction_xg_missing)
)

if (
  nrow(
    traff_tbl_complete_missing_imputed
  ) !=
  expected_rows
) {
  stop(
    paste0(
      "Stage 4 final population row count does not reconcile.\n",
      "Expected: ",
      expected_rows,
      "\nActual: ",
      nrow(
        traff_tbl_complete_missing_imputed
      )
    ),
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traff_tbl_complete_missing_imputed[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  duplicate_examples <-
    traff_tbl_complete_missing_imputed %>%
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
    duplicate_examples
  )

  stop(
    "Stage 4 combined output contains duplicate store-date keys.",
    call. = FALSE
  )
}


# =============================================================================
# REPLACE SALES AND TRANSACTIONS WITH MERCH NET
# =============================================================================

rows_before_merch_join <- nrow(
  traff_tbl_complete_missing_imputed
)

traff_tbl_complete_missing_imputed <-
  traff_tbl_complete_missing_imputed %>%
  dplyr::select(
    -dplyr::any_of(
      c(
        "merch_sales",
        "merch_transactions_cnt"
      )
    )
  ) %>%
  dplyr::left_join(
    merch_net_sales,
    by = c(
      "ssc_store_number",
      "trans_date"
    ),
    relationship = "many-to-one"
  )

if (
  nrow(
    traff_tbl_complete_missing_imputed
  ) !=
  rows_before_merch_join
) {
  stop(
    "Merch-net join changed the final Stage 4 row count.",
    call. = FALSE
  )
}

traff_tbl_complete_missing_imputed <-
  traff_tbl_complete_missing_imputed %>%
  dplyr::mutate(
    transactions_cnt =
      dplyr::coalesce(
        merch_transactions_cnt,
        0
      ),

    sales =
      dplyr::coalesce(
        merch_sales,
        0
      )
  ) %>%
  dplyr::select(
    -merch_transactions_cnt,
    -merch_sales
  ) %>%
  dplyr::arrange(
    ssc_store_number,
    trans_date
  )


# =============================================================================
# FINAL OUTPUT VALIDATION
# =============================================================================

validate_required_columns(
  traff_tbl_complete_missing_imputed,
  c(
    "ssc_store_number",
    "trans_date",
    "traffic_out",
    "transactions_cnt",
    "sales",
    "complete_day_status",
    "Traffic_Source"
  ),
  "Stage 4 final output"
)

if (
  nrow(
    traff_tbl_complete_missing_imputed
  ) == 0L
) {
  stop(
    "Stage 4 final output contains zero rows.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_complete_missing_imputed$
      traffic_out
  ) ||
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$
        traffic_out
    )
  ) ||
  any(
    traff_tbl_complete_missing_imputed$
      traffic_out < 0
  )
) {
  stop(
    "Stage 4 final output contains invalid traffic values.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_complete_missing_imputed$
      transactions_cnt
  ) ||
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$
        transactions_cnt
    )
  )
) {
  stop(
    "Stage 4 final output contains invalid transaction values.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_tbl_complete_missing_imputed$
      sales
  ) ||
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$
        sales
    )
  )
) {
  stop(
    "Stage 4 final output contains invalid sales values.",
    call. = FALSE
  )
}


# =============================================================================
# SAVE MODULE 03 RDS CHECKPOINTS
# =============================================================================

final_imputed_rds <- file.path(
  module_03_dir,
  "traff_tbl_complete_missing_imputed.rds"
)

scored_rows_rds <- file.path(
  module_03_dir,
  "stage2_scored_non_counter_rows.rds"
)

zero_rows_rds <- file.path(
  module_03_dir,
  "stage4_non_counter_zero_rows.rds"
)

write_rds_safely(
  object =
    traff_tbl_complete_missing_imputed,
  path =
    final_imputed_rds
)

write_rds_safely(
  object =
    train_prediction_xg_missing,
  path =
    scored_rows_rds
)

write_rds_safely(
  object =
    traff_tbl_all_zeros,
  path =
    zero_rows_rds
)


# =============================================================================
# WRITE EXACT PRODUCTION STAGE 4 CSV
#
# Module 00 defines imputed_output_file as:
#
# /opt/ml/processing/output/data/
# traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv
#
# No versioned output variable is used.
# =============================================================================

readr::write_csv(
  traff_tbl_complete_missing_imputed,
  imputed_output_file,
  na = ""
)


# =============================================================================
# VALIDATE MODULE 03 OUTPUT FILES
# =============================================================================

module_03_output_files <- c(
  final_imputed_rds,
  scored_rows_rds,
  zero_rows_rds,
  imputed_output_file
)

for (
  output_path
  in module_03_output_files
) {
  validate_file(
    output_path,
    "Module 03 output"
  )
}


# =============================================================================
# READ-BACK VALIDATE FINAL RDS
# =============================================================================

saved_final_rds <- tryCatch(
  {
    readRDS(
      final_imputed_rds
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "Module 03 final RDS could not be read:\n",
        final_imputed_rds,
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
    "Saved Module 03 final RDS is not a data frame.",
    call. = FALSE
  )
}

if (
  nrow(
    saved_final_rds
  ) !=
  nrow(
    traff_tbl_complete_missing_imputed
  )
) {
  stop(
    paste0(
      "Saved Module 03 RDS row count does not match.\n",
      "Expected rows: ",
      format(
        nrow(
          traff_tbl_complete_missing_imputed
        ),
        big.mark = ","
      ),
      "\nSaved rows: ",
      format(
        nrow(
          saved_final_rds
        ),
        big.mark = ","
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
      traff_tbl_complete_missing_imputed
    )
  )
) {
  stop(
    "Saved Module 03 RDS columns do not match the in-memory output.",
    call. = FALSE
  )
}

if (
  anyDuplicated(
    saved_final_rds[
      c(
        "ssc_store_number",
        "trans_date"
      )
    ]
  ) > 0L
) {
  stop(
    "Saved Module 03 final RDS contains duplicate store-date keys.",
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
# Read only the header, not the complete multi-million-row CSV.
# =============================================================================

saved_csv_columns <- names(
  readr::read_csv(
    imputed_output_file,
    n_max = 0,
    show_col_types = FALSE,
    progress = FALSE
  )
)

required_csv_columns <- c(
  "ssc_store_number",
  "trans_date",
  "traffic_out",
  "transactions_cnt",
  "sales",
  "complete_day_status",
  "Traffic_Source"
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
      "Production Stage 4 CSV is missing required columns: ",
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
    "Production Stage 4 CSV contains duplicate column names.",
    call. = FALSE
  )
}


# =============================================================================
# WRITE MODULE 03 OUTPUT MANIFEST
# =============================================================================

module_03_manifest <- tibble::tibble(
  artifact = c(
    "final_imputed_rds",
    "scored_non_counter_rows_rds",
    "non_counter_zero_rows_rds",
    "production_final_csv"
  ),

  path = module_03_output_files,

  bytes = file.info(
    module_03_output_files
  )$size,

  rows = c(
    nrow(
      traff_tbl_complete_missing_imputed
    ),

    nrow(
      train_prediction_xg_missing
    ),

    nrow(
      traff_tbl_all_zeros
    ),

    nrow(
      traff_tbl_complete_missing_imputed
    )
  )
)

module_03_manifest_file <- file.path(
  module_03_dir,
  "module_03_output_manifest.csv"
)

readr::write_csv(
  module_03_manifest,
  module_03_manifest_file,
  na = ""
)

validate_file(
  module_03_manifest_file,
  "Module 03 output manifest"
)


# =============================================================================
# MODULE 03 SUMMARY
# =============================================================================

message("")
message("========================================")
message("STAGE 4 MODULE 03 COMPLETE")
message("========================================")

message(
  "Counter rows with transactions: ",
  format(
    nrow(
      counter_rows
    ),
    big.mark = ","
  )
)

message(
  "Counter zero-transaction rows: ",
  format(
    nrow(
      counter_zero_rows
    ),
    big.mark = ","
  )
)

message(
  "Non-counter zero-transaction rows: ",
  format(
    nrow(
      traff_tbl_all_zeros
    ),
    big.mark = ","
  )
)

message(
  "Non-counter modeled rows: ",
  format(
    nrow(
      train_prediction_xg_missing
    ),
    big.mark = ","
  )
)

message(
  "Final combined rows: ",
  format(
    nrow(
      traff_tbl_complete_missing_imputed
    ),
    big.mark = ","
  )
)

message(
  "Production final CSV: ",
  imputed_output_file
)

message(
  "Production final CSV bytes: ",
  format(
    file.info(
      imputed_output_file
    )$size,
    big.mark = ","
  )
)

message(
  "Final combined RDS: ",
  final_imputed_rds
)

message(
  "Scored non-counter RDS: ",
  scored_rows_rds
)

message(
  "Non-counter zero rows RDS: ",
  zero_rows_rds
)

message(
  "Output manifest: ",
  module_03_manifest_file
)

message(
  "MODULE 03 FINISHED"
)