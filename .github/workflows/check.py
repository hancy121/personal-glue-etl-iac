# =============================================================================
# MODULE 08
# MISSING-DAYS RDS MODEL PREDICTION
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 08 STARTED")
message("RDS directory: ", rds_dir)
message("Stage 3 output file: ", stage3_output_file)


# =============================================================================
# FILE HELPERS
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

  validate_file(
    temporary_path,
    "Temporary RDS output"
  )

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  rename_successful <- file.rename(
    temporary_path,
    output_path
  )

  if (!rename_successful) {
    if (file.exists(temporary_path)) {
      unlink(
        temporary_path,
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


write_csv_safely <- function(
  object,
  output_path
) {
  dir.create(
    dirname(output_path),
    recursive = TRUE,
    showWarnings = FALSE
  )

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

  utils::write.csv(
    object,
    temporary_path,
    row.names = FALSE
  )

  validate_file(
    temporary_path,
    "Temporary CSV output"
  )

  if (file.exists(output_path)) {
    unlink(
      output_path,
      force = TRUE
    )
  }

  rename_successful <- file.rename(
    temporary_path,
    output_path
  )

  if (!rename_successful) {
    if (file.exists(temporary_path)) {
      unlink(
        temporary_path,
        force = TRUE
      )
    }

    stop(
      paste0(
        "Failed to create final CSV output:\n",
        output_path
      ),
      call. = FALSE
    )
  }

  validate_file(
    output_path,
    "Final CSV output"
  )

  invisible(output_path)
}


# =============================================================================
# INPUT FILES
# =============================================================================

traff_tbl_missing_file <- file.path(
  rds_dir,
  "traff_tbl_missing.rds"
)

traff_tbl_complete_file <- file.path(
  rds_dir,
  "traff_tbl_complete.rds"
)

traff_tbl_zero_trans_file <- file.path(
  rds_dir,
  "traff_tbl_zero_trans.rds"
)

model_rds_file <- file.path(
  rds_dir,
  "model_fit_xgboost.rds"
)

prepared_recipe_file <- file.path(
  rds_dir,
  "traffic_recipe_prep_missing.rds"
)

required_module_08_files <- c(
  missing_rows = traff_tbl_missing_file,
  complete_rows = traff_tbl_complete_file,
  zero_rows = traff_tbl_zero_trans_file,
  model_rds = model_rds_file,
  prepared_recipe = prepared_recipe_file
)

missing_module_08_files <- required_module_08_files[
  !file.exists(required_module_08_files)
]

if (length(missing_module_08_files) > 0L) {
  stop(
    paste0(
      "Required Module 08 input file(s) are missing:\n",
      paste(
        missing_module_08_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# LOAD SCORING POPULATIONS
# =============================================================================

traff_tbl_missing <- read_required_rds(
  traff_tbl_missing_file,
  "Missing-day scoring population"
)

traff_tbl_complete <- read_required_rds(
  traff_tbl_complete_file,
  "Complete-day population"
)

traff_tbl_zero_trans <- read_required_rds(
  traff_tbl_zero_trans_file,
  "Zero-transaction population"
)

if (!is.data.frame(traff_tbl_missing)) {
  stop(
    "traff_tbl_missing is not a data frame.",
    call. = FALSE
  )
}

if (!is.data.frame(traff_tbl_complete)) {
  stop(
    "traff_tbl_complete is not a data frame.",
    call. = FALSE
  )
}

if (!is.data.frame(traff_tbl_zero_trans)) {
  stop(
    "traff_tbl_zero_trans is not a data frame.",
    call. = FALSE
  )
}

message(
  "Missing-day rows: ",
  format(
    nrow(traff_tbl_missing),
    big.mark = ","
  )
)

message(
  "Complete-day rows: ",
  format(
    nrow(traff_tbl_complete),
    big.mark = ","
  )
)

message(
  "Zero-transaction rows: ",
  format(
    nrow(traff_tbl_zero_trans),
    big.mark = ","
  )
)


# =============================================================================
# LOAD RDS MODEL DIRECTLY
# =============================================================================

model_fit_xgboost <- read_required_rds(
  model_rds_file,
  "Stage 1 RDS model"
)

if (!inherits(model_fit_xgboost, "model_fit")) {
  stop(
    paste0(
      "The Stage 1 RDS is not a valid model_fit object.\n",
      "Actual class: ",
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
      "The Stage 1 RDS does not contain a valid XGBoost booster.\n",
      "Internal class: ",
      paste(
        class(model_fit_xgboost$fit),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message("Stage 1 model loaded directly from RDS")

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
# LOAD STAGE 1 PREPARED RECIPE
#
# Do not test recipe$trained. That field is not reliable across
# recipes package versions. Successful bake() is the functional test.
# =============================================================================

traffic_recipe_prep_missing <- read_required_rds(
  prepared_recipe_file,
  "Stage 1 prepared recipe"
)

if (!inherits(traffic_recipe_prep_missing, "recipe")) {
  stop(
    paste0(
      "The prepared recipe artifact is invalid.\n",
      "Actual class: ",
      paste(
        class(traffic_recipe_prep_missing),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message(
  "Stage 1 recipe object loaded successfully. ",
  "The recipe will be validated by bake()."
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
      traffic_recipe_prep_missing$
        var_info$variable
    )
  )

  recipe_input_variables <- recipe_input_variables[
    !is.na(recipe_input_variables) &
      nzchar(recipe_input_variables)
  ]
}


# =============================================================================
# SCORE MISSING DAYS
# =============================================================================

x_compatibility_applied <- FALSE
recipe_bake_passed <- FALSE
direct_rds_prediction_passed <- FALSE

if (nrow(traff_tbl_missing) == 0L) {

  message(
    "No missing traffic days require prediction"
  )

  train_prediction_xg_missing <-
    traff_tbl_missing %>%
    dplyr::mutate(
      complete_day_status =
        character(0)
    )

} else {

  # ---------------------------------------------------------------------------
  # CREATE TEMPORARY SCORING COPY
  #
  # Never add compatibility columns directly to traff_tbl_missing.
  # The original schema must be preserved for final row binding.
  # ---------------------------------------------------------------------------

  traff_tbl_missing_for_scoring <-
    traff_tbl_missing


  # ---------------------------------------------------------------------------
  # X COMPATIBILITY
  #
  # The saved recipe can retain temporary predictor x.
  # Recreate x from record only in the temporary scoring copy.
  # ---------------------------------------------------------------------------

  if (
    "x" %in% recipe_input_variables &&
      !"x" %in%
        names(
          traff_tbl_missing_for_scoring
        )
  ) {
    if (
      !"record" %in%
        names(
          traff_tbl_missing_for_scoring
        )
    ) {
      stop(
        paste0(
          "The Stage 1 recipe requires predictor x, ",
          "but Stage 3 data contains neither x nor record."
        ),
        call. = FALSE
      )
    }

    traff_tbl_missing_for_scoring <-
      traff_tbl_missing_for_scoring %>%
      dplyr::mutate(
        x = record
      )

    x_compatibility_applied <- TRUE

    message(
      "Applied recipe compatibility mapping: x = record"
    )
  }


  # ---------------------------------------------------------------------------
  # BAKE USING SAVED STAGE 1 RECIPE
  #
  # Stage 3 must not call prep().
  # ---------------------------------------------------------------------------

  traffic_recipe_train_missing <- tryCatch(
    {
      recipes::bake(
        traffic_recipe_prep_missing,
        new_data =
          traff_tbl_missing_for_scoring
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "The Stage 1 recipe could not bake Stage 3 data.\n",
          "Reason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )

  if (
    !is.data.frame(
      traffic_recipe_train_missing
    )
  ) {
    traffic_recipe_train_missing <-
      as.data.frame(
        traffic_recipe_train_missing
      )
  }

  if (
    nrow(traffic_recipe_train_missing) !=
      nrow(traff_tbl_missing)
  ) {
    stop(
      paste0(
        "Recipe baking changed the missing-day row count.\n",
        "Input rows: ",
        nrow(traff_tbl_missing),
        "\nBaked rows: ",
        nrow(traffic_recipe_train_missing)
      ),
      call. = FALSE
    )
  }

  recipe_bake_passed <- TRUE

  message(
    "Prepared recipe functional bake test passed"
  )

  message(
    "Baked missing-day rows: ",
    format(
      nrow(
        traffic_recipe_train_missing
      ),
      big.mark = ","
    )
  )

  message(
    "Baked model columns: ",
    ncol(
      traffic_recipe_train_missing
    )
  )


  # ---------------------------------------------------------------------------
  # TEST DIRECT RDS MODEL
  # ---------------------------------------------------------------------------

  test_row_count <- min(
    5L,
    nrow(
      traffic_recipe_train_missing
    )
  )

  model_test_prediction <- tryCatch(
    {
      predict(
        model_fit_xgboost,
        new_data =
          traffic_recipe_train_missing[
            seq_len(test_row_count),
            ,
            drop = FALSE
          ]
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "The RDS model failed its test prediction.\n",
          "UBJ was not loaded or used.\n",
          "Reason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )

  if (
    !is.data.frame(model_test_prediction) ||
      !".pred" %in%
        names(model_test_prediction) ||
      nrow(model_test_prediction) !=
        test_row_count ||
      any(
        !is.finite(
          model_test_prediction$.pred
        )
      )
  ) {
    stop(
      "The RDS model returned invalid test predictions.",
      call. = FALSE
    )
  }

  direct_rds_prediction_passed <- TRUE

  message(
    "Direct RDS model test passed for ",
    test_row_count,
    " rows"
  )


  # ---------------------------------------------------------------------------
  # SCORE COMPLETE MISSING-DAY POPULATION
  # ---------------------------------------------------------------------------

  prediction_result <- tryCatch(
    {
      predict(
        model_fit_xgboost,
        new_data =
          traffic_recipe_train_missing
      )
    },
    error = function(error_condition) {
      stop(
        paste0(
          "Missing-day RDS model prediction failed.\n",
          "Reason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )

  if (
    !is.data.frame(prediction_result) ||
      !".pred" %in%
        names(prediction_result)
  ) {
    stop(
      "Model prediction output does not contain .pred.",
      call. = FALSE
    )
  }

  if (
    nrow(prediction_result) !=
      nrow(traff_tbl_missing)
  ) {
    stop(
      paste0(
        "Prediction row count is incorrect.\n",
        "Expected: ",
        nrow(traff_tbl_missing),
        "\nReceived: ",
        nrow(prediction_result)
      ),
      call. = FALSE
    )
  }

  if (
    anyNA(prediction_result$.pred) ||
      any(
        !is.finite(
          prediction_result$.pred
        )
      )
  ) {
    stop(
      "Model produced missing or non-finite log predictions.",
      call. = FALSE
    )
  }


  # ---------------------------------------------------------------------------
  # BACK-TRANSFORM PREDICTIONS
  #
  # expm1(.pred) is equivalent to exp(.pred) - 1.
  # ---------------------------------------------------------------------------

  predicted_traffic_values <- expm1(
    prediction_result$.pred
  )

  # Traffic counts cannot be negative. Apply the same zero-floor
  # post-processing used by the monthly model-accuracy validation.
  predicted_traffic_values <- pmax(
    predicted_traffic_values,
    0
  )

  if (
    anyNA(predicted_traffic_values) ||
      any(
        !is.finite(
          predicted_traffic_values
        )
      ) ||
      any(
        predicted_traffic_values < 0
      )
  ) {
    stop(
      "Back-transformed traffic predictions are invalid.",
      call. = FALSE
    )
  }


  # ---------------------------------------------------------------------------
  # CREATE FINAL MISSING-DAY OUTPUT
  #
  # Use original traff_tbl_missing so temporary x does not enter
  # the final output or break rbind().
  # ---------------------------------------------------------------------------

  train_prediction_xg_missing <-
    traff_tbl_missing %>%
    dplyr::mutate(
      traffic_out =
        predicted_traffic_values,
      complete_day_status =
        "missing"
    )

  message(
    "Missing-day predictions completed successfully"
  )
}


# =============================================================================
# VALIDATE SCHEMA BEFORE FINAL ROW BINDING
# =============================================================================

complete_output <- traff_tbl_complete %>%
  dplyr::mutate(
    complete_day_status = "complete"
  )

zero_transaction_output <-
  traff_tbl_zero_trans %>%
  dplyr::mutate(
    complete_day_status =
      "complete_zero"
  )

complete_columns <- names(
  complete_output
)

zero_columns <- names(
  zero_transaction_output
)

missing_columns <- names(
  train_prediction_xg_missing
)

if (!setequal(complete_columns, zero_columns)) {
  stop(
    paste0(
      "Complete and complete-zero schemas do not match.",
      "\nOnly in complete: ",
      paste(
        setdiff(
          complete_columns,
          zero_columns
        ),
        collapse = ", "
      ),
      "\nOnly in complete-zero: ",
      paste(
        setdiff(
          zero_columns,
          complete_columns
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

if (!setequal(complete_columns, missing_columns)) {
  stop(
    paste0(
      "Complete and predicted-missing schemas do not match.",
      "\nOnly in complete: ",
      paste(
        setdiff(
          complete_columns,
          missing_columns
        ),
        collapse = ", "
      ),
      "\nOnly in predicted missing: ",
      paste(
        setdiff(
          missing_columns,
          complete_columns
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

zero_transaction_output <-
  zero_transaction_output[
    complete_columns
  ]

train_prediction_xg_missing <-
  train_prediction_xg_missing[
    complete_columns
  ]


# =============================================================================
# REJOIN COMPLETE, ZERO-TRANSACTION, AND MISSING DAYS
# =============================================================================

traff_tbl_all_w_missing <- dplyr::bind_rows(
  complete_output,
  zero_transaction_output,
  train_prediction_xg_missing
)


# =============================================================================
# VALIDATE FINAL OUTPUT
# =============================================================================

expected_final_rows <- (
  nrow(traff_tbl_complete) +
    nrow(traff_tbl_zero_trans) +
    nrow(train_prediction_xg_missing)
)

if (
  nrow(traff_tbl_all_w_missing) !=
    expected_final_rows
) {
  stop(
    paste0(
      "Final Stage 3 row count is incorrect.\n",
      "Expected: ",
      expected_final_rows,
      "\nActual: ",
      nrow(traff_tbl_all_w_missing)
    ),
    call. = FALSE
  )
}

if (
  !"traffic_out" %in%
    names(traff_tbl_all_w_missing)
) {
  stop(
    "Final Stage 3 output does not contain traffic_out.",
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
    )
) {
  stop(
    "Final Stage 3 output contains invalid traffic values.",
    call. = FALSE
  )
}

allowed_statuses <- c(
  "complete",
  "complete_zero",
  "missing"
)

invalid_statuses <- setdiff(
  unique(
    traff_tbl_all_w_missing$
      complete_day_status
  ),
  allowed_statuses
)

if (
  length(invalid_statuses) > 0L ||
    anyNA(
      traff_tbl_all_w_missing$
        complete_day_status
    )
) {
  stop(
    paste0(
      "Final output contains invalid statuses: ",
      paste(
        invalid_statuses,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message(
  "Final Stage 3 output validation passed"
)


# =============================================================================
# SAVE FINAL OUTPUTS
# =============================================================================

write_csv_safely(
  traff_tbl_all_w_missing,
  stage3_output_file
)

if (
  exists(
    "stage3_output_rds",
    inherits = TRUE
  ) &&
    is.character(stage3_output_rds) &&
    length(stage3_output_rds) == 1L &&
    !is.na(stage3_output_rds) &&
    nzchar(stage3_output_rds)
) {
  final_stage3_rds_file <-
    stage3_output_rds
} else {
  final_stage3_rds_file <- file.path(
    rds_dir,
    "traff_tbl_all_w_missing.rds"
  )
}

write_rds_safely(
  traff_tbl_all_w_missing,
  final_stage3_rds_file
)


# =============================================================================
# COPY APPROVED STAGE 3 OUTPUT TO STABLE S3 LOCATION
# =============================================================================

stage3_current_s3_uri <- paste0(
  "s3://analytics-ea-ds-dev/",
  "ELASTICITY/Missing_Days_Imputation/output/output/",
  "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
)

aws_cli_path <- Sys.which(
  "aws"
)

if (!nzchar(aws_cli_path)) {
  stop(
    "AWS CLI is not available in the Stage 3 container.",
    call. = FALSE
  )
}

copy_result <- system2(
  command = aws_cli_path,
  args = c(
    "s3",
    "cp",
    stage3_output_file,
    stage3_current_s3_uri,
    "--only-show-errors"
  ),
  stdout = TRUE,
  stderr = TRUE
)

copy_exit_status <- attr(
  copy_result,
  "status"
)

if (is.null(copy_exit_status)) {
  copy_exit_status <- 0L
}

if (copy_exit_status != 0L) {
  stop(
    paste0(
      "Stage 3 output was created, but S3 upload failed.\n",
      paste(
        copy_result,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# PUBLISH STABLE INPUTS FOR STAGE 4 AND VALIDATION
# =============================================================================

validation_input_s3_prefix <- paste0(
  "s3://analytics-ea-ds-dev/",
  "ELASTICITY/Missing_Days_Imputation/output/output/"
)

full_traffic_history_file <- file.path(
  rds_dir,
  "full_traffic_history.rds"
)

traffic_locations_file <- file.path(
  rds_dir,
  "traff_locs_tbl.rds"
)

calendar_file <- file.path(
  rds_dir,
  "time_dimension_tbl.rds"
)

sales_file <- file.path(
  rds_dir,
  "sales.rds"
)

transactions_file <- file.path(
  rds_dir,
  "transactions.rds"
)

training_baseline_file <- file.path(
  stage1_rds_dir,
  "traffic_training.rds"
)


# =============================================================================
# DEFINE FILES TO PUBLISH
#
# UBJ is intentionally excluded.
# =============================================================================

publish_files <- data.frame(
  object_name = c(
    "Stage 3 final traffic",
    "Full traffic history",
    "Traffic locations",
    "Fiscal calendar",
    "Sales",
    "Transactions",
    "Stage 1 training baseline",
    "Approved model RDS",
    "Approved prepared recipe"
  ),
  local_file = c(
    stage3_output_file,
    full_traffic_history_file,
    traffic_locations_file,
    calendar_file,
    sales_file,
    transactions_file,
    training_baseline_file,
    stage1_model_rds,
    stage1_recipe_rds
  ),
  s3_filename = c(
    "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv",
    "full_traffic_history.rds",
    "traff_locs_tbl.rds",
    "time_dimension_tbl.rds",
    "sales.rds",
    "transactions.rds",
    "traffic_training.rds",
    "model_fit_xgboost.rds",
    "missing_days_recipe_prep.rds"
  ),
  stringsAsFactors = FALSE
)


# =============================================================================
# VALIDATE PUBLISH FILES
# =============================================================================

missing_publish_files <- publish_files[
  !file.exists(
    publish_files$local_file
  ),
  ,
  drop = FALSE
]

if (nrow(missing_publish_files) > 0L) {
  stop(
    paste0(
      "Required publish file(s) are missing:\n",
      paste(
        paste0(
          missing_publish_files$object_name,
          ": ",
          missing_publish_files$local_file
        ),
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

publish_file_information <- file.info(
  publish_files$local_file
)

invalid_publish_files <- (
  is.na(
    publish_file_information$size
  ) |
    publish_file_information$size <= 0
)

if (any(invalid_publish_files)) {
  stop(
    paste0(
      "One or more publish files are empty:\n",
      paste(
        publish_files$local_file[
          invalid_publish_files
        ],
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# UPLOAD STABLE FILES
# =============================================================================

upload_stable_file <- function(
  local_file,
  s3_filename,
  object_name
) {
  destination_s3_uri <- paste0(
    validation_input_s3_prefix,
    s3_filename
  )

  message(
    "Uploading ",
    object_name,
    " to ",
    destination_s3_uri
  )

  upload_result <- system2(
    command = aws_cli_path,
    args = c(
      "s3",
      "cp",
      local_file,
      destination_s3_uri,
      "--only-show-errors"
    ),
    stdout = TRUE,
    stderr = TRUE
  )

  upload_exit_status <- attr(
    upload_result,
    "status"
  )

  if (is.null(upload_exit_status)) {
    upload_exit_status <- 0L
  }

  if (upload_exit_status != 0L) {
    stop(
      paste0(
        "Failed to upload ",
        object_name,
        ".\n",
        paste(
          upload_result,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  destination_s3_uri
}


published_s3_uris <- character(
  nrow(publish_files)
)

for (
  file_index in
    seq_len(nrow(publish_files))
) {
  published_s3_uris[
    file_index
  ] <- upload_stable_file(
    local_file =
      publish_files$local_file[
        file_index
      ],
    s3_filename =
      publish_files$s3_filename[
        file_index
      ],
    object_name =
      publish_files$object_name[
        file_index
      ]
  )
}

publish_files$s3_uri <-
  published_s3_uris

publish_files$size_bytes <- as.numeric(
  file.info(
    publish_files$local_file
  )$size
)


# =============================================================================
# SAVE AND UPLOAD MANIFEST
# =============================================================================

publish_manifest_file <- file.path(
  rds_dir,
  "stage3_validation_input_manifest.csv"
)

write_csv_safely(
  publish_files,
  publish_manifest_file
)

publish_manifest_s3_uri <- paste0(
  validation_input_s3_prefix,
  "stage3_validation_input_manifest.csv"
)

manifest_result <- system2(
  command = aws_cli_path,
  args = c(
    "s3",
    "cp",
    publish_manifest_file,
    publish_manifest_s3_uri,
    "--only-show-errors"
  ),
  stdout = TRUE,
  stderr = TRUE
)

manifest_exit_status <- attr(
  manifest_result,
  "status"
)

if (is.null(manifest_exit_status)) {
  manifest_exit_status <- 0L
}

if (manifest_exit_status != 0L) {
  stop(
    paste0(
      "Manifest upload failed.\n",
      paste(
        manifest_result,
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
message("MODULE 08 COMPLETE")
message("========================================")

message(
  "Model source: Stage 1 RDS"
)

message(
  "UBJ loaded or used: NO"
)

message(
  "Prepared recipe functional bake test: ",
  ifelse(
    nrow(traff_tbl_missing) == 0L,
    "NOT REQUIRED",
    ifelse(
      recipe_bake_passed,
      "PASSED",
      "FAILED"
    )
  )
)

message(
  "Direct RDS prediction test: ",
  ifelse(
    nrow(traff_tbl_missing) == 0L,
    "NOT REQUIRED",
    ifelse(
      direct_rds_prediction_passed,
      "PASSED",
      "FAILED"
    )
  )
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
  "Final rows: ",
  format(
    nrow(traff_tbl_all_w_missing),
    big.mark = ","
  )
)

message(
  "Complete rows: ",
  format(
    nrow(traff_tbl_complete),
    big.mark = ","
  )
)

message(
  "Complete-zero rows: ",
  format(
    nrow(traff_tbl_zero_trans),
    big.mark = ","
  )
)

message(
  "Missing rows scored: ",
  format(
    nrow(train_prediction_xg_missing),
    big.mark = ","
  )
)

message(
  "CSV output: ",
  stage3_output_file
)

message(
  "RDS output: ",
  final_stage3_rds_file
)

message(
  "Stable S3 output: ",
  stage3_current_s3_uri
)

message(
  "Manifest: ",
  publish_manifest_s3_uri
)

print("Finished")
