# =============================================================================
# STAGE 3 VALIDATION REPORT PIPELINE RUNNER
# FILE: run_validation_reports.R
# AWS SAGEMAKER
# =============================================================================

options(
  warn = 1,
  stringsAsFactors = FALSE
)


# =============================================================================
# RUNNER START
# =============================================================================

pipeline_start_time <- Sys.time()

message("")
message("==================================================")
message("STAGE 3 VALIDATION REPORT PIPELINE STARTED")
message("==================================================")
message(
  "Pipeline start time: ",
  format(
    pipeline_start_time,
    "%Y-%m-%d %H:%M:%S %Z"
  )
)


# =============================================================================
# DETERMINE RUNNER LOCATION
# =============================================================================

command_arguments <- commandArgs(
  trailingOnly = FALSE
)

script_arguments <- grep(
  "^--file=",
  command_arguments,
  value = TRUE
)

if (length(script_arguments) == 1L) {
  runner_file <- sub(
    "^--file=",
    "",
    script_arguments[[1L]]
  )

  runner_file <- normalizePath(
    runner_file,
    winslash = "/",
    mustWork = TRUE
  )

  runner_code_dir <- dirname(
    runner_file
  )

} else {
  runner_code_dir <- normalizePath(
    getwd(),
    winslash = "/",
    mustWork = TRUE
  )

  runner_file <- file.path(
    runner_code_dir,
    "run_validation_reports.R"
  )
}

setwd(
  runner_code_dir
)

Sys.setenv(
  STAGE3_VALIDATION_CODE_DIR =
    runner_code_dir
)

message(
  "Runner file: ",
  runner_file
)

message(
  "Validation code directory: ",
  runner_code_dir
)


# =============================================================================
# LOAD VALIDATION CONFIGURATION
# =============================================================================

configuration_file <- file.path(
  runner_code_dir,
  "00_packages_and_configuration_for_validations.R"
)

if (!file.exists(configuration_file)) {
  stop(
    paste0(
      "Validation configuration file was not found:\n",
      configuration_file
    ),
    call. = FALSE
  )
}

configuration_information <- file.info(
  configuration_file
)

if (
  is.na(configuration_information$size) ||
    configuration_information$size <= 0
) {
  stop(
    paste0(
      "Validation configuration file is empty:\n",
      configuration_file
    ),
    call. = FALSE
  )
}

Sys.setenv(
  STAGE3_CONFIGURATION_FILE =
    configuration_file
)

source(
  configuration_file,
  local = FALSE,
  chdir = TRUE
)


# =============================================================================
# VERIFY CONFIGURATION FUNCTIONS
# =============================================================================

required_configuration_functions <- c(
  "verify_validation_input_files",
  "verify_validation_code_files"
)

missing_configuration_functions <-
  required_configuration_functions[
    !vapply(
      required_configuration_functions,
      exists,
      logical(1),
      mode = "function",
      inherits = TRUE
    )
  ]

if (length(missing_configuration_functions) > 0L) {
  stop(
    paste0(
      "Configuration is missing required verification function(s): ",
      paste(
        missing_configuration_functions,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# VERIFY INPUT AND CODE FILES
# =============================================================================

message("")
message("==================================================")
message("VERIFYING VALIDATION PIPELINE FILES")
message("==================================================")

verify_validation_input_files(
  stop_on_failure = TRUE
)

message(
  "Validation input verification passed: ",
  length(required_validation_input_files),
  " files."
)

verify_validation_code_files(
  stop_on_failure = TRUE
)

message(
  "Validation code verification passed: ",
  length(required_validation_code_files),
  " files."
)


# =============================================================================
# VALIDATE MODULE EXECUTION ORDER
# =============================================================================

expected_module_filenames <- c(
  "daily_validation.R",
  "daily_report.R",
  "weekly_validation.R",
  "weekly_report.R",
  "monthly_feature_drift.R",
  "monthly_prediction_drift.R",
  "monthly_model_accuracy.R",
  "monthly_report.R",
  "12_year_over_year_validation.R",
  "12_year_over_year_report.R"
)

configured_module_filenames <- basename(
  validation_module_execution_order
)

if (!identical(
  configured_module_filenames,
  expected_module_filenames
)) {
  stop(
    paste0(
      "Validation module execution order is incorrect.\n",
      "Expected:\n",
      paste(
        expected_module_filenames,
        collapse = "\n"
      ),
      "\nConfigured:\n",
      paste(
        configured_module_filenames,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

message("")
message("Module execution order verified:")

for (
  module_index in seq_along(
    validation_module_execution_order
  )
) {
  message(
    "  ",
    module_index,
    ". ",
    basename(
      validation_module_execution_order[
        module_index
      ]
    )
  )
}


# =============================================================================
# CLEAR PREVIOUS TEMPORARY VALIDATION ARTIFACTS
# =============================================================================

# This removes only temporary outputs from earlier runs.
# It does not delete source inputs or final Excel reports.

temporary_output_patterns <- c(
  "^daily_.*\\.(rds|csv|json|xlsx|tmp)$",
  "^weekly_.*\\.(rds|csv|json|xlsx|tmp)$",
  "^monthly_.*\\.(rds|csv|json|xlsx|tmp)$",
  "^year_over_year_.*\\.(rds|csv|json|xlsx|tmp)$",
  "^yoy_.*\\.(rds|csv|json|xlsx|tmp)$",
  "^seasonal_.*\\.(rds|csv|json|xlsx|tmp)$"
)

existing_temporary_files <- list.files(
  validation_dir,
  full.names = TRUE,
  recursive = FALSE
)

temporary_files_to_remove <- existing_temporary_files[
  vapply(
    basename(existing_temporary_files),
    function(file_name) {
      any(
        vapply(
          temporary_output_patterns,
          function(pattern_value) {
            grepl(
              pattern_value,
              file_name,
              ignore.case = TRUE
            )
          },
          logical(1)
        )
      )
    },
    logical(1)
  )
]

if (length(temporary_files_to_remove) > 0L) {
  removal_status <- file.remove(
    temporary_files_to_remove
  )

  failed_removals <- temporary_files_to_remove[
    !removal_status
  ]

  if (length(failed_removals) > 0L) {
    stop(
      paste0(
        "Unable to remove previous temporary validation file(s):\n",
        paste(
          failed_removals,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  message(
    "Previous temporary validation files removed: ",
    length(temporary_files_to_remove)
  )

} else {
  message(
    "No previous temporary validation files required removal."
  )
}


# =============================================================================
# MODULE EXECUTION LOG
# =============================================================================

module_execution_log <- data.frame(
  module_number =
    seq_along(
      validation_module_execution_order
    ),

  module_name =
    basename(
      validation_module_execution_order
    ),

  module_file =
    unname(
      validation_module_execution_order
    ),

  status =
    rep(
      "NOT_STARTED",
      length(
        validation_module_execution_order
      )
    ),

  start_time =
    rep(
      NA_character_,
      length(
        validation_module_execution_order
      )
    ),

  end_time =
    rep(
      NA_character_,
      length(
        validation_module_execution_order
      )
    ),

  duration_seconds =
    rep(
      NA_real_,
      length(
        validation_module_execution_order
      )
    ),

  error_message =
    rep(
      NA_character_,
      length(
        validation_module_execution_order
      )
    ),

  stringsAsFactors = FALSE
)

module_execution_log_file <- file.path(
  validation_dir,
  "validation_module_execution_log.csv"
)


# =============================================================================
# EXECUTE VALIDATION MODULES
# =============================================================================

for (
  module_index in seq_along(
    validation_module_execution_order
  )
) {
  module_file <-
    validation_module_execution_order[
      module_index
    ]

  module_name <- basename(
    module_file
  )

  module_start_time <- Sys.time()

  module_execution_log$status[
    module_index
  ] <- "RUNNING"

  module_execution_log$start_time[
    module_index
  ] <- format(
    module_start_time,
    "%Y-%m-%d %H:%M:%S %Z"
  )

  message("")
  message("==================================================")
  message(
    "STARTING MODULE ",
    module_index,
    " OF ",
    length(
      validation_module_execution_order
    )
  )
  message("==================================================")
  message(
    "Module: ",
    module_name
  )
  message(
    "File: ",
    module_file
  )
  message(
    "Start time: ",
    module_execution_log$start_time[
      module_index
    ]
  )

  module_error <- NULL

  tryCatch(
    {
      source(
        module_file,
        local = new.env(
          parent = globalenv()
        ),
        chdir = TRUE,
        echo = FALSE,
        print.eval = FALSE
      )
    },
    error = function(error_condition) {
      module_error <<- error_condition
    }
  )

  module_end_time <- Sys.time()

  module_execution_log$end_time[
    module_index
  ] <- format(
    module_end_time,
    "%Y-%m-%d %H:%M:%S %Z"
  )

  module_execution_log$duration_seconds[
    module_index
  ] <- round(
    as.numeric(
      difftime(
        module_end_time,
        module_start_time,
        units = "secs"
      )
    ),
    2
  )

  if (!is.null(module_error)) {
    module_execution_log$status[
      module_index
    ] <- "FAILED"

    module_execution_log$error_message[
      module_index
    ] <- conditionMessage(
      module_error
    )

    utils::write.csv(
      module_execution_log,
      module_execution_log_file,
      row.names = FALSE
    )

    stop(
      paste0(
        "Validation pipeline stopped because ",
        module_name,
        " failed.\n",
        "Reason: ",
        conditionMessage(
          module_error
        ),
        "\nExecution log: ",
        module_execution_log_file
      ),
      call. = FALSE
    )
  }

  module_execution_log$status[
    module_index
  ] <- "COMPLETED"

  message(
    "Module completed: ",
    module_name
  )

  message(
    "Duration: ",
    module_execution_log$duration_seconds[
      module_index
    ],
    " seconds"
  )

  utils::write.csv(
    module_execution_log,
    module_execution_log_file,
    row.names = FALSE
  )
}


# =============================================================================
# VERIFY FINAL EXCEL REPORTS
# =============================================================================

message("")
message("==================================================")
message("VERIFYING FINAL EXCEL REPORTS")
message("==================================================")

if (
  length(expected_final_report_files) !=
    expected_final_report_count
) {
  stop(
    paste0(
      "Final report configuration is incorrect. Expected ",
      expected_final_report_count,
      " report paths but configured ",
      length(expected_final_report_files),
      "."
    ),
    call. = FALSE
  )
}

missing_final_reports <- expected_final_report_files[
  !file.exists(
    expected_final_report_files
  )
]

if (length(missing_final_reports) > 0L) {
  stop(
    paste0(
      "Required final Excel report(s) were not created:\n",
      paste(
        missing_final_reports,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

final_report_information <- file.info(
  expected_final_report_files
)

empty_final_reports <- expected_final_report_files[
  is.na(final_report_information$size) |
    final_report_information$size <= 0
]

if (length(empty_final_reports) > 0L) {
  stop(
    paste0(
      "Required final Excel report(s) are empty:\n",
      paste(
        empty_final_reports,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

unexpected_excel_files <- setdiff(
  list.files(
    combined_reports_dir,
    pattern = "\\.xlsx$",
    full.names = TRUE,
    ignore.case = TRUE
  ),
  unname(
    expected_final_report_files
  )
)

if (length(unexpected_excel_files) > 0L) {
  message(
    "Warning: additional Excel files exist in combined_reports:"
  )

  for (
    unexpected_file in unexpected_excel_files
  ) {
    message(
      "  ",
      unexpected_file
    )
  }
}

final_report_md5 <- unname(
  tools::md5sum(
    expected_final_report_files
  )
)

for (
  report_index in seq_along(
    expected_final_report_files
  )
) {
  message(
    names(
      expected_final_report_files
    )[report_index],
    ": ",
    expected_final_report_files[
      report_index
    ],
    " | ",
    format(
      final_report_information$size[
        report_index
      ],
      big.mark = ",",
      scientific = FALSE
    ),
    " bytes | MD5 ",
    final_report_md5[
      report_index
    ]
  )
}


# =============================================================================
# SAVE PIPELINE EXECUTION SUMMARY
# =============================================================================

pipeline_end_time <- Sys.time()

pipeline_duration_seconds <- round(
  as.numeric(
    difftime(
      pipeline_end_time,
      pipeline_start_time,
      units = "secs"
    )
  ),
  2
)

pipeline_execution_summary <- list(
  stage =
    "STAGE3",

  pipeline_type =
    "VALIDATION_REPORTS",

  status =
    "COMPLETED",

  business_date_mode =
    validation_business_date,

  report_execution_date =
    as.character(
      report_execution_date
    ),

  report_execution_date_source =
    report_execution_date_source,

  input_s3_uri =
    validation_s3_input_uri,

  report_s3_uri =
    validation_s3_report_uri,

  code_directory =
    runner_code_dir,

  input_file_count =
    length(
      required_validation_input_files
    ),

  module_count =
    length(
      validation_module_execution_order
    ),

  final_report_count =
    length(
      expected_final_report_files
    ),

  final_reports =
    lapply(
      seq_along(
        expected_final_report_files
      ),
      function(report_index) {
        list(
          report_type =
            names(
              expected_final_report_files
            )[report_index],

          file_name =
            basename(
              expected_final_report_files[
                report_index
              ]
            ),

          local_path =
            unname(
              expected_final_report_files[
                report_index
              ]
            ),

          size_bytes =
            unname(
              final_report_information$size[
                report_index
              ]
            ),

          md5 =
            unname(
              final_report_md5[
                report_index
              ]
            )
        )
      }
    ),

  start_time =
    format(
      pipeline_start_time,
      "%Y-%m-%d %H:%M:%S %Z"
    ),

  end_time =
    format(
      pipeline_end_time,
      "%Y-%m-%d %H:%M:%S %Z"
    ),

  duration_seconds =
    pipeline_duration_seconds
)

pipeline_execution_summary_file <- file.path(
  validation_dir,
  "validation_pipeline_execution_summary.rds"
)

pipeline_execution_status_file <- file.path(
  validation_dir,
  "validation_pipeline_execution_status.json"
)

saveRDS(
  pipeline_execution_summary,
  pipeline_execution_summary_file,
  compress = TRUE
)

if (
  !requireNamespace(
    "jsonlite",
    quietly = TRUE
  )
) {
  stop(
    paste0(
      "jsonlite is required to save the final pipeline ",
      "execution status."
    ),
    call. = FALSE
  )
}

jsonlite::write_json(
  pipeline_execution_summary,
  path =
    pipeline_execution_status_file,
  pretty = TRUE,
  auto_unbox = TRUE,
  na = "null"
)

required_runner_outputs <- c(
  module_execution_log_file,
  pipeline_execution_summary_file,
  pipeline_execution_status_file
)

missing_runner_outputs <- required_runner_outputs[
  !file.exists(
    required_runner_outputs
  )
]

if (length(missing_runner_outputs) > 0L) {
  stop(
    paste0(
      "Runner output file(s) were not created:\n",
      paste(
        missing_runner_outputs,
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
message("STAGE 3 VALIDATION REPORT PIPELINE COMPLETE")
message("==================================================")

message(
  "Pipeline status: COMPLETED"
)

message(
  "Business-date mode: ",
  validation_business_date
)

message(
  "Report execution date: ",
  as.character(
    report_execution_date
  )
)

message(
  "Modules completed: ",
  sum(
    module_execution_log$status ==
      "COMPLETED"
  ),
  " of ",
  nrow(
    module_execution_log
  )
)

message(
  "Final reports created: ",
  length(
    expected_final_report_files
  )
)

message(
  "Combined reports directory: ",
  combined_reports_dir
)

message(
  "Pipeline duration: ",
  pipeline_duration_seconds,
  " seconds"
)

message(
  "Module execution log: ",
  module_execution_log_file
)

message(
  "Pipeline status JSON: ",
  pipeline_execution_status_file
)

message("VALIDATION RUNNER COMPLETE")
