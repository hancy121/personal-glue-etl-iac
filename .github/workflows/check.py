# =============================================================================
# MODULE 07
# LOAD MISSING-DAYS RDS MODEL AND PREPARED RECIPE
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 07 STARTED")
message("Stage 1 model RDS: ", stage1_model_rds)
message("Stage 1 prepared recipe: ", stage1_recipe_rds)
message("Stage 1 model S3 URI: ", stage1_model_s3_uri)
message("Stage 1 recipe S3 URI: ", stage1_recipe_s3_uri)
message("RDS directory: ", rds_dir)
message("Model loading mode: direct parsnip model_fit RDS; no UBJ restoration")


# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

validate_file <- function(
  file_path,
  object_name
) {
  if (
    length(file_path) != 1L ||
    is.na(file_path) ||
    !nzchar(file_path)
  ) {
    stop(
      paste0(
        object_name,
        " path is invalid."
      ),
      call. = FALSE
    )
  }

  if (!file.exists(file_path)) {
    stop(
      paste0(
        object_name,
        " was not found:\n",
        file_path
      ),
      call. = FALSE
    )
  }

  file_information <- file.info(
    file_path
  )

  if (
    is.na(file_information$size) ||
    file_information$size <= 0
  ) {
    stop(
      paste0(
        object_name,
        " is empty or unreadable:\n",
        file_path
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


read_required_rds <- function(
  file_path,
  object_name
) {
  validate_file(
    file_path,
    object_name
  )

  tryCatch(
    readRDS(file_path),
    error = function(error_condition) {
      stop(
        paste0(
          "Failed to read ",
          object_name,
          ":\n",
          file_path,
          "\nReason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )
}


write_rds_safely <- function(
  object,
  output_path
) {
  dir.create(
    dirname(output_path),
    recursive = TRUE,
    showWarnings = FALSE
  )

  temporary_output_path <- paste0(
    output_path,
    ".tmp"
  )

  if (file.exists(temporary_output_path)) {
    unlink(
      temporary_output_path,
      force = TRUE
    )
  }

  saveRDS(
    object,
    temporary_output_path,
    compress = TRUE
  )

  validate_file(
    temporary_output_path,
    "Temporary RDS output"
  )

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  rename_successful <- file.rename(
    temporary_output_path,
    output_path
  )

  if (!rename_successful) {
    if (file.exists(temporary_output_path)) {
      unlink(
        temporary_output_path,
        force = TRUE
      )
    }

    stop(
      paste0(
        "Failed to create final RDS output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  validate_file(
    output_path,
    "Final RDS output"
  )

  invisible(output_path)
}


# =============================================================================
# VALIDATE CONFIGURATION
# =============================================================================

required_path_variables <- c(
  "stage1_model_rds",
  "stage1_recipe_rds",
  "rds_dir"
)

missing_path_variables <- required_path_variables[
  !vapply(
    required_path_variables,
    exists,
    logical(1),
    inherits = TRUE
  )
]

if (length(missing_path_variables) > 0L) {
  stop(
    paste0(
      "Required configuration variable(s) are missing: ",
      paste(
        missing_path_variables,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

configured_paths <- list(
  stage1_model_rds = stage1_model_rds,
  stage1_recipe_rds = stage1_recipe_rds,
  rds_dir = rds_dir
)

invalid_path_variables <- names(configured_paths)[
  !vapply(
    configured_paths,
    function(path_value) {
      is.character(path_value) &&
        length(path_value) == 1L &&
        !is.na(path_value) &&
        nzchar(path_value)
    },
    logical(1)
  )
]

if (length(invalid_path_variables) > 0L) {
  stop(
    paste0(
      "Invalid configuration path(s): ",
      paste(
        invalid_path_variables,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# REQUIRED INPUT FILES
# =============================================================================

required_artifact_files <- c(
  model_wrapper = stage1_model_rds,
  prepared_recipe = stage1_recipe_rds,
  missing_scoring_data = file.path(
    rds_dir,
    "traff_tbl_missing.rds"
  )
)

missing_artifact_files <- required_artifact_files[
  !file.exists(required_artifact_files)
]

if (length(missing_artifact_files) > 0L) {
  stop(
    paste0(
      "Required Module 07 artifact file(s) were not found:\n",
      paste(
        missing_artifact_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

artifact_file_information <- file.info(
  required_artifact_files
)

empty_artifact_files <- required_artifact_files[
  is.na(artifact_file_information$size) |
    artifact_file_information$size <= 0
]

if (length(empty_artifact_files) > 0L) {
  stop(
    paste0(
      "Required Module 07 artifact file(s) are empty:\n",
      paste(
        empty_artifact_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# LOAD STAGE 1 RDS MODEL DIRECTLY
# =============================================================================

model_fit_xgboost <- read_required_rds(
  required_artifact_files[["model_wrapper"]],
  "Stage 1 model RDS"
)

if (!inherits(model_fit_xgboost, "model_fit")) {
  stop(
    paste0(
      "The Stage 1 RDS is not a valid model_fit object.\n",
      "Artifact: ",
      stage1_model_rds,
      "\nActual class: ",
      paste(
        class(model_fit_xgboost),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

if (!"fit" %in% names(model_fit_xgboost)) {
  stop(
    "The Stage 1 RDS model does not contain the fit element.",
    call. = FALSE
  )
}

if (
  !any(
    class(model_fit_xgboost$fit) %in%
      c(
        "xgb.Booster",
        "_xgb.Booster"
      )
  )
) {
  stop(
    paste0(
      "The Stage 1 RDS contains an invalid XGBoost booster.\n",
      "Model wrapper class: ",
      paste(
        class(model_fit_xgboost),
        collapse = ", "
      ),
      "\nInternal booster class: ",
      paste(
        class(model_fit_xgboost$fit),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message("Stage 1 RDS model loaded successfully")

message(
  "Model wrapper class: ",
  paste(
    class(model_fit_xgboost),
    collapse = ", "
  )
)

message(
  "Internal booster class: ",
  paste(
    class(model_fit_xgboost$fit),
    collapse = ", "
  )
)


# =============================================================================
# LOAD STAGE 1 RECIPE
#
# Do not use recipe$trained as an acceptance test.
# Successful bake() is the functional recipe validation.
# =============================================================================

traffic_recipe_prep_missing <- read_required_rds(
  required_artifact_files[["prepared_recipe"]],
  "Stage 1 prepared recipe"
)

if (!inherits(traffic_recipe_prep_missing, "recipe")) {
  stop(
    paste0(
      "The Stage 1 recipe is not a recipe object.\n",
      "Artifact: ",
      stage1_recipe_rds,
      "\nActual class: ",
      paste(
        class(traffic_recipe_prep_missing),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message(
  "Stage 1 recipe object loaded successfully"
)


# =============================================================================
# LOAD MISSING-DAY SCORING POPULATION
# =============================================================================

traff_tbl_missing <- read_required_rds(
  required_artifact_files[["missing_scoring_data"]],
  "Missing-day scoring population"
)

if (!is.data.frame(traff_tbl_missing)) {
  stop(
    "traff_tbl_missing.rds does not contain a data frame.",
    call. = FALSE
  )
}

if (nrow(traff_tbl_missing) == 0L) {
  stop(
    "The missing-day scoring population contains no rows.",
    call. = FALSE
  )
}

message(
  "Missing-day scoring rows: ",
  format(
    nrow(traff_tbl_missing),
    big.mark = ","
  )
)


# =============================================================================
# IDENTIFY RECIPE INPUT VARIABLES
# =============================================================================

recipe_input_variables <- character(0)

if (
  is.data.frame(
    traffic_recipe_prep_missing$var_info
  ) &&
    "variable" %in%
      names(
        traffic_recipe_prep_missing$var_info
      )
) {
  recipe_input_variables <- unique(
    as.character(
      traffic_recipe_prep_missing$var_info$variable
    )
  )

  recipe_input_variables <- recipe_input_variables[
    !is.na(recipe_input_variables) &
      nzchar(recipe_input_variables)
  ]
}


# =============================================================================
# CREATE TEST POPULATION
# =============================================================================

test_row_count <- min(
  5L,
  nrow(traff_tbl_missing)
)

test_scoring_data <- traff_tbl_missing[
  seq_len(test_row_count),
  ,
  drop = FALSE
]

x_compatibility_applied <- FALSE

if (
  "x" %in% recipe_input_variables &&
    !"x" %in% names(test_scoring_data)
) {
  if (!"record" %in% names(test_scoring_data)) {
    stop(
      paste0(
        "The Stage 1 recipe requires predictor x, ",
        "but Stage 3 data contains neither x nor record."
      ),
      call. = FALSE
    )
  }

  test_scoring_data <- test_scoring_data %>%
    dplyr::mutate(
      x = record
    )

  x_compatibility_applied <- TRUE

  message(
    "Applied recipe compatibility mapping: x = record"
  )
}


# =============================================================================
# FUNCTIONALLY VALIDATE STAGE 1 RECIPE
# =============================================================================

test_baked_data <- tryCatch(
  {
    recipes::bake(
      traffic_recipe_prep_missing,
      new_data = test_scoring_data
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The Stage 1 recipe could not bake Stage 3 test data.\n",
        "Reason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (!is.data.frame(test_baked_data)) {
  test_baked_data <- as.data.frame(
    test_baked_data
  )
}

if (nrow(test_baked_data) != test_row_count) {
  stop(
    paste0(
      "The Stage 1 recipe changed the test row count.\n",
      "Expected: ",
      test_row_count,
      "\nActual: ",
      nrow(test_baked_data)
    ),
    call. = FALSE
  )
}

if (!"traffic_out" %in% names(test_baked_data)) {
  stop(
    "The baked test data does not contain traffic_out.",
    call. = FALSE
  )
}

message(
  "Prepared recipe functional bake test passed",
  "\nRows tested: ",
  test_row_count,
  "\nBaked columns: ",
  ncol(test_baked_data)
)


# =============================================================================
# TEST DIRECT RDS MODEL PREDICTION
#
# No UBJ is loaded or inserted.
# =============================================================================

test_prediction <- tryCatch(
  {
    predict(
      model_fit_xgboost,
      new_data = test_baked_data
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The Stage 1 RDS model failed direct prediction.\n",
        "UBJ was not loaded or used.\n",
        "Reason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (
  !is.data.frame(test_prediction) ||
    !".pred" %in% names(test_prediction) ||
    nrow(test_prediction) != test_row_count ||
    any(
      !is.finite(
        test_prediction$.pred
      )
    )
) {
  stop(
    "The Stage 1 RDS model returned invalid test predictions.",
    call. = FALSE
  )
}

message(
  "Direct RDS model prediction passed for ",
  test_row_count,
  " rows"
)


# =============================================================================
# SAVE MODEL AND RECIPE FOR MODULE 08
# =============================================================================

dir.create(
  rds_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!dir.exists(rds_dir)) {
  stop(
    paste0(
      "Unable to create or access RDS directory:\n",
      rds_dir
    ),
    call. = FALSE
  )
}

module_07_model_output <- file.path(
  rds_dir,
  "model_fit_xgboost.rds"
)

module_07_recipe_output <- file.path(
  rds_dir,
  "traffic_recipe_prep_missing.rds"
)

write_rds_safely(
  model_fit_xgboost,
  module_07_model_output
)

write_rds_safely(
  traffic_recipe_prep_missing,
  module_07_recipe_output
)


# =============================================================================
# RELOAD SAVED ARTIFACTS
# =============================================================================

saved_model <- read_required_rds(
  module_07_model_output,
  "Saved Module 07 model"
)

saved_recipe <- read_required_rds(
  module_07_recipe_output,
  "Saved Module 07 recipe"
)

if (!inherits(saved_model, "model_fit")) {
  stop(
    "The saved Module 07 model is not a model_fit object.",
    call. = FALSE
  )
}

if (
  !"fit" %in% names(saved_model) ||
    !any(
      class(saved_model$fit) %in%
        c(
          "xgb.Booster",
          "_xgb.Booster"
        )
    )
) {
  stop(
    paste0(
      "The saved Module 07 model contains an invalid booster.\n",
      "Internal class: ",
      paste(
        class(saved_model$fit),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

if (!inherits(saved_recipe, "recipe")) {
  stop(
    "The saved Module 07 recipe is not a recipe object.",
    call. = FALSE
  )
}


# =============================================================================
# RETEST SAVED RECIPE
# =============================================================================

saved_recipe_test_baked <- tryCatch(
  {
    recipes::bake(
      saved_recipe,
      new_data = test_scoring_data
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The saved Module 07 recipe failed its reload bake test.\n",
        "Reason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (!is.data.frame(saved_recipe_test_baked)) {
  saved_recipe_test_baked <- as.data.frame(
    saved_recipe_test_baked
  )
}

if (
  nrow(saved_recipe_test_baked) !=
    test_row_count
) {
  stop(
    paste0(
      "The saved recipe changed the test row count.\n",
      "Expected: ",
      test_row_count,
      "\nActual: ",
      nrow(saved_recipe_test_baked)
    ),
    call. = FALSE
  )
}


# =============================================================================
# RETEST SAVED RDS MODEL
# =============================================================================

saved_model_test_prediction <- tryCatch(
  {
    predict(
      saved_model,
      new_data = saved_recipe_test_baked
    )
  },
  error = function(error_condition) {
    stop(
      paste0(
        "The saved Module 07 RDS failed its reload prediction test.\n",
        "Reason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

if (
  !is.data.frame(saved_model_test_prediction) ||
    !".pred" %in%
      names(saved_model_test_prediction) ||
    nrow(saved_model_test_prediction) !=
      test_row_count ||
    any(
      !is.finite(
        saved_model_test_prediction$.pred
      )
    )
) {
  stop(
    "The saved Module 07 model returned invalid reload predictions.",
    call. = FALSE
  )
}

maximum_reload_difference <- max(
  abs(
    test_prediction$.pred -
      saved_model_test_prediction$.pred
  )
)

if (
  !is.finite(maximum_reload_difference) ||
    maximum_reload_difference > 1e-10
) {
  stop(
    paste0(
      "The saved Module 07 RDS changed predictions.\n",
      "Maximum difference: ",
      maximum_reload_difference
    ),
    call. = FALSE
  )
}


# =============================================================================
# FINAL OUTPUT VALIDATION
# =============================================================================

module_07_output_files <- c(
  model = module_07_model_output,
  recipe = module_07_recipe_output
)

missing_module_07_outputs <- module_07_output_files[
  !file.exists(module_07_output_files)
]

if (length(missing_module_07_outputs) > 0L) {
  stop(
    paste0(
      "Module 07 output file(s) are missing:\n",
      paste(
        missing_module_07_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

module_07_output_information <- file.info(
  module_07_output_files
)

empty_module_07_outputs <- module_07_output_files[
  is.na(module_07_output_information$size) |
    module_07_output_information$size <= 0
]

if (length(empty_module_07_outputs) > 0L) {
  stop(
    paste0(
      "Module 07 output file(s) are empty:\n",
      paste(
        empty_module_07_outputs,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# MODULE SUMMARY
# =============================================================================

message("")
message("========================================")
message("MODULE 07 COMPLETE")
message("========================================")

message(
  "Stage 1 model source: ",
  stage1_model_rds
)

message(
  "Stage 1 recipe source: ",
  stage1_recipe_rds
)

message(
  "Model output: ",
  module_07_model_output
)

message(
  "Recipe output: ",
  module_07_recipe_output
)

message(
  "Model wrapper class: ",
  paste(
    class(saved_model),
    collapse = ", "
  )
)

message(
  "Internal booster class: ",
  paste(
    class(saved_model$fit),
    collapse = ", "
  )
)

message(
  "Recipe functional bake test: PASSED"
)

message(
  "Direct RDS prediction test: PASSED"
)

message(
  "Saved RDS reload prediction test: PASSED"
)

message(
  "x = record compatibility mapping applied: ",
  ifelse(
    x_compatibility_applied,
    "YES",
    "NO"
  )
)

message(
  "Maximum reload prediction difference: ",
  maximum_reload_difference
)

message(
  "UBJ loaded or used: NO"
)

message(
  "Stage 3 Module 08 may use RDS directly: YES"
)
