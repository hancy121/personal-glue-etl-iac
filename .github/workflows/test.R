# =============================================================================
# MODULE 10
# STAGE 3 BUSINESS DAILY TRAFFIC REPORT
# AWS SAGEMAKER
# =============================================================================

options(warn = 1, stringsAsFactors = FALSE)

DAILY_REPORT_VERSION <- "BUSINESS_REPORT_V9"

required_packages <- c("data.table", "openxlsx")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
]

if (length(missing_packages) > 0L) {
  stop(
    paste0(
      "Module 10 cannot start because required R package(s) are not installed: ",
      paste(missing_packages, collapse = ", "),
      "."
    ),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(data.table)
  library(openxlsx)
})

# =============================================================================
# CONFIGURATION
# =============================================================================

configuration_file <- Sys.getenv(
  "STAGE3_CONFIGURATION_FILE",
  unset = "00_packages_and_configuration_for_validations.R"
)

if (!file.exists(configuration_file)) {
  stop(
    paste0("Module 10 configuration file was not found:\n", configuration_file),
    call. = FALSE
  )
}

source(configuration_file, local = TRUE)

message("")
message("========================================")
message("MODULE 10 STARTED")
message("MODULE 10 CODE VERSION: ", DAILY_REPORT_VERSION)
message("STAGE 3 BUSINESS DAILY REPORT STARTED")
message("========================================")

# =============================================================================
# HELPERS
# =============================================================================

validate_columns <- function(data, required_columns, object_name) {
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      paste0(
        object_name,
        " is missing required column(s): ",
        paste(missing_columns, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

safe_integer <- function(value) {
  if (length(value) == 0L || is.na(value[[1L]])) return(0L)
  as.integer(value[[1L]])
}

safe_numeric <- function(value) {
  if (length(value) == 0L || is.na(value[[1L]])) return(NA_real_)
  suppressWarnings(as.numeric(value[[1L]]))
}

format_integer_text <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Unavailable")
  format(round(value, 0), big.mark = ",", scientific = FALSE, trim = TRUE)
}

format_percent_text <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Unavailable")
  paste0(format(round(value, 2), nsmall = 2, trim = TRUE), "%")
}

format_date_text <- function(value) {
  parsed_date <- suppressWarnings(as.Date(as.character(value)))
  if (length(parsed_date) != 1L || is.na(parsed_date)) return("Unavailable")
  format(parsed_date, "%B %d, %Y")
}

get_central_execution_date <- function() {
  if (exists("report_execution_date", inherits = TRUE)) {
    configured_date <- suppressWarnings(as.Date(report_execution_date))
    if (!is.na(configured_date)) return(configured_date)
  }

  parameter_date <- trimws(
    Sys.getenv("VALIDATION_REPORT_EXECUTION_DATE", unset = "")
  )
  if (nzchar(parameter_date)) {
    parsed_parameter_date <- suppressWarnings(as.Date(parameter_date))
    if (!is.na(parsed_parameter_date)) return(parsed_parameter_date)
  }

  as.Date(
    format(
      Sys.time(),
      tz = "America/Chicago",
      format = "%Y-%m-%d"
    )
  )
}

write_rds_safely <- function(object, output_path) {
  temporary_path <- paste0(output_path, ".tmp")
  if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE)

  saveRDS(object, temporary_path, compress = TRUE)

  if (
    !file.exists(temporary_path) ||
      is.na(file.info(temporary_path)$size) ||
      file.info(temporary_path)$size <= 0
  ) {
    stop(
      paste0("Failed to create temporary metadata file:\n", temporary_path),
      call. = FALSE
    )
  }

  if (file.exists(output_path)) unlink(output_path, force = TRUE)

  if (!file.rename(temporary_path, output_path)) {
    stop(
      paste0("Failed to create report metadata:\n", output_path),
      call. = FALSE
    )
  }

  invisible(output_path)
}

prepare_report_data <- function(data, empty_message = "No issues were found.") {
  report_data <- copy(as.data.table(data))
  if (ncol(report_data) == 0L || nrow(report_data) == 0L) {
    return(data.table(Message = empty_message))
  }
  report_data
}

# =============================================================================
# CONFIGURATION AND PATHS
# =============================================================================

required_configuration_variables <- c("validation_dir", "output_dir")
missing_configuration_variables <- required_configuration_variables[
  !vapply(required_configuration_variables, exists, logical(1), inherits = TRUE)
]

if (length(missing_configuration_variables) > 0L) {
  stop(
    paste0(
      "Missing Module 10 configuration variable(s): ",
      paste(missing_configuration_variables, collapse = ", ")
    ),
    call. = FALSE
  )
}

daily_validation_result_file <- file.path(
  validation_dir,
  "daily_validation_result.rds"
)

if (!file.exists(daily_validation_result_file)) {
  stop(
    paste0(
      "Daily validation result was not found:\n",
      daily_validation_result_file
    ),
    call. = FALSE
  )
}

normalized_output_dir <- normalizePath(
  output_dir,
  winslash = "/",
  mustWork = FALSE
)

combined_report_dir <- if (basename(normalized_output_dir) == "combined_reports") {
  normalized_output_dir
} else {
  file.path(normalized_output_dir, "combined_reports")
}

dir.create(combined_report_dir, recursive = TRUE, showWarnings = FALSE)

# =============================================================================
# LOAD MODULE 09 RESULT
# =============================================================================

result <- readRDS(daily_validation_result_file)

if (!is.list(result)) {
  stop("Module 09 validation result is not a list.", call. = FALSE)
}

required_result_objects <- c(
  "executive",
  "checks",
  "date_completeness",
  "daily_brand_traffic",
  "missing_store_detail",
  "persistent_store_exceptions",
  "brand_feed_failures",
  "missing_stage3_expected_stores",
  "output_quality",
  "pipeline_status",
  "overall_status",
  "publish_recommendation",
  "validation_date",
  "latest_publishable_date",
  "traffic_feed_through_date",
  "expected_store_definition"
)

missing_result_objects <- setdiff(required_result_objects, names(result))
if (length(missing_result_objects) > 0L) {
  stop(
    paste0(
      "Module 09 result is missing required object(s): ",
      paste(missing_result_objects, collapse = ", "),
      ". Run the updated daily_validation.R first."
    ),
    call. = FALSE
  )
}

executive <- as.data.table(result$executive)
checks <- as.data.table(result$checks)
date_completeness <- as.data.table(result$date_completeness)
daily_brand_traffic <- as.data.table(result$daily_brand_traffic)
missing_store_detail <- as.data.table(result$missing_store_detail)
persistent_store_exceptions <- as.data.table(result$persistent_store_exceptions)
brand_feed_failures <- as.data.table(result$brand_feed_failures)
missing_stage3_expected_stores <- as.data.table(result$missing_stage3_expected_stores)
output_quality <- as.data.table(result$output_quality)

pipeline_status <- as.character(result$pipeline_status)
overall_status <- as.character(result$overall_status)
publish_recommendation <- as.character(result$publish_recommendation)
validation_date <- as.IDate(as.character(result$validation_date))
latest_publishable_date <- as.IDate(as.character(result$latest_publishable_date))
traffic_feed_through_date <- as.IDate(as.character(result$traffic_feed_through_date))
expected_store_definition <- as.character(result$expected_store_definition)

if (is.na(validation_date) || is.na(latest_publishable_date)) {
  stop("Module 09 did not identify a valid publishable date.", call. = FALSE)
}

if (validation_date != latest_publishable_date) {
  stop(
    paste0(
      "The validation date ",
      validation_date,
      " does not match the latest publishable date ",
      latest_publishable_date,
      "."
    ),
    call. = FALSE
  )
}

report_date <- latest_publishable_date
report_execution_date_value <- get_central_execution_date()

# =============================================================================
# VALIDATE TABLE STRUCTURES
# =============================================================================

validate_columns(
  daily_brand_traffic,
  c(
    "Business_Brand",
    "Expected_Stores",
    "Stores_Received",
    "Missing_Stores",
    "Coverage_Percent",
    "Actual_Rows",
    "Predicted_Rows",
    "Complete_Zero_Rows",
    "Actual_Traffic",
    "Predicted_Traffic",
    "Final_Traffic",
    "Reconciliation_Gap",
    "Predicted_Share_Percent"
  ),
  "Daily brand traffic"
)

validate_columns(
  date_completeness,
  c(
    "trans_date",
    "Expected_Stores",
    "Received_Stores",
    "Missing_Stores",
    "Coverage_Percent",
    "Total_Source_Traffic",
    "Issue_Type",
    "Status"
  ),
  "Date completeness"
)

validate_columns(
  output_quality,
  c(
    "Final_Rows",
    "Expected_Stores",
    "Final_Expected_Stores",
    "Missing_Final_Expected_Stores",
    "Stage3_Store_Coverage_Percent",
    "Actual_Rows",
    "Predicted_Rows",
    "Complete_Zero_Rows",
    "Actual_Traffic",
    "Predicted_Traffic",
    "Final_Traffic",
    "Duplicate_Store_Dates",
    "Missing_Traffic_Rows",
    "Negative_Traffic_Rows",
    "Unknown_Status_Rows",
    "Extreme_Traffic_Rows",
    "Predicted_Share_Percent"
  ),
  "Output quality"
)

# =============================================================================
# BUSINESS DECISION AND SUMMARY
# =============================================================================

pipeline_successful <- identical(pipeline_status, "PASS")

if (!pipeline_successful) {
  report_status <- "DO NOT USE"
  status_explanation <- paste0(
    "Stage 3 completed with a technical output problem for ",
    format_date_text(report_date),
    "."
  )
  next_action <- "Correct the failed controls, rerun Stage 3, and confirm all checks pass."
} else {
  report_status <- "READY TO USE"
  status_explanation <- paste0(
    "Stage 3 traffic through ",
    format_date_text(report_date),
    " passed source-coverage and output-quality controls."
  )
  next_action <- paste0(
    "Use Stage 3 traffic through ",
    format_date_text(report_date),
    ". Resolve the unmapped store separately."
  )
}

quality_row <- output_quality[1L]
all_brands_row <- daily_brand_traffic[Business_Brand == "ALL BRANDS"]

if (nrow(all_brands_row) != 1L) {
  stop("Exactly one ALL BRANDS daily traffic row was expected.", call. = FALSE)
}

unmapped_population <- daily_brand_traffic[
  grepl("^UNMAPPED - ", Business_Brand),
  Business_Brand
]

summary_metrics <- data.table(
  Metric = c(
    "Pipeline Run",
    "Business Decision",
    "Recommended Action",
    "Traffic Report Through",
    "Counter Feed Through",
    "Expected Counter Stores",
    "Stores Received",
    "Raw Source Coverage",
    "Stores in Final Output",
    "Actual Counter Rows",
    "Model-Predicted Rows",
    "Complete-Zero Rows",
    "Predicted Share",
    "Actual Traffic",
    "Predicted Traffic",
    "Final Traffic",
    "Unmapped Stores",
    "Persistent Store Exceptions",
    "Brand Feed Failures"
  ),
  Result = c(
    ifelse(pipeline_successful, "Successful", "Failed"),
    report_status,
    next_action,
    format_date_text(report_date),
    format_date_text(traffic_feed_through_date),
    format_integer_text(all_brands_row$Expected_Stores[[1L]]),
    format_integer_text(all_brands_row$Stores_Received[[1L]]),
    format_percent_text(all_brands_row$Coverage_Percent[[1L]]),
    format_integer_text(quality_row$Final_Expected_Stores[[1L]]),
    format_integer_text(all_brands_row$Actual_Rows[[1L]]),
    format_integer_text(all_brands_row$Predicted_Rows[[1L]]),
    format_integer_text(all_brands_row$Complete_Zero_Rows[[1L]]),
    format_percent_text(all_brands_row$Predicted_Share_Percent[[1L]]),
    format_integer_text(all_brands_row$Actual_Traffic[[1L]]),
    format_integer_text(all_brands_row$Predicted_Traffic[[1L]]),
    format_integer_text(all_brands_row$Final_Traffic[[1L]]),
    ifelse(length(unmapped_population) == 0L, "None", paste(unmapped_population, collapse = ", ")),
    format_integer_text(uniqueN(persistent_store_exceptions$ssc_store_number)),
    format_integer_text(nrow(brand_feed_failures))
  )
)

# =============================================================================
# LATEST-DATE DAILY TRAFFIC BY BRAND
# Source PAGODA is displayed as BANTER BY PIERCING PAGODA by Module 09
# =============================================================================

daily_brand_report <- daily_brand_traffic[
  ,
  .(
    brand = Business_Brand,
    total_stores = Expected_Stores,
    received_stores = Stores_Received,
    missing_stores = Missing_Stores,
    actual_rows = Actual_Rows,
    predicted_rows = Predicted_Rows,
    complete_zero_rows = Complete_Zero_Rows,
    actual_traffic = Actual_Traffic,
    predicted_traffic = Predicted_Traffic,
    total_traffic = Final_Traffic,
    average_traffic = fifelse(
      Stores > 0L,
      round(Final_Traffic / Stores, 2),
      NA_real_
    )
  )
]

# =============================================================================
# CONTROLS AND COVERAGE
# =============================================================================

technical_checks_report <- checks[
  ,
  .(
    Check = Validation_Check,
    Status,
    Result,
    Required_Action = Decision
  )
]

coverage_trend_report <- date_completeness[
  trans_date <= report_date,
  .(
    Business_Date = as.Date(trans_date),
    Expected_Stores,
    Stores_Received = Received_Stores,
    Missing_Stores,
    Coverage_Percent = round(Coverage_Percent, 2),
    Raw_Traffic = round(Total_Source_Traffic, 0),
    Status
  )
]
setorder(coverage_trend_report, -Business_Date)

# =============================================================================
# HIGH-LEVEL DEFINITIONS
# =============================================================================

summary_definitions <- data.table(
  Field = c(
    "Expected Counter Stores",
    "Stores Received",
    "Raw Source Coverage",
    "Actual Counter Rows",
    "Model-Predicted Rows",
    "Complete-Zero Rows",
    "Predicted Share",
    "Actual Traffic",
    "Predicted Traffic",
    "Final Traffic",
    "Unmapped Store"
  ),
  Business_Meaning = c(
    "Active physical-counter stores expected to report on the business date.",
    "Expected stores found in the raw counter feed.",
    "Stores received divided by expected stores.",
    "Rows using directly observed counter traffic.",
    "Rows populated by the approved missing-days model.",
    "Rows confirmed as legitimate zero-traffic days.",
    "Model-predicted rows divided by all final rows.",
    "Traffic directly observed from valid counter rows.",
    "Traffic generated by the missing-days model.",
    "Official Stage 3 traffic after actual, predicted, and zero-row handling.",
    "Store with traffic data but missing banner or other business classification."
  )
)

brand_definitions <- data.table(
  Field = c(
    "brand",
    "total_stores",
    "received_stores",
    "missing_stores",
    "actual_rows",
    "predicted_rows",
    "complete_zero_rows",
    "actual_traffic",
    "predicted_traffic",
    "total_traffic",
    "average_traffic"
  ),
  Business_Meaning = c(
    "Business population being evaluated.",
    "Number of stores expected to report for the business date.",
    "Number of expected stores received in the raw counter feed.",
    "Number of expected stores not received in the raw counter feed.",
    "Number of rows using directly observed counter traffic.",
    "Number of rows populated by the approved missing-days model.",
    "Number of rows confirmed as legitimate zero-traffic days.",
    "Total traffic directly observed from valid counter rows.",
    "Total traffic generated by the missing-days model.",
    "Final reported traffic after actual, predicted, and complete-zero rows are combined.",
    "Total traffic divided by the number of stores represented in the final output."
  )
)

control_definitions <- data.table(
  Field = c(
    "Pipeline Technical Integrity",
    "Latest Counter-Feed Coverage",
    "Final Expected-Store Coverage",
    "Brand Feed Failure",
    "Unmapped Store",
    "Predicted Traffic Share",
    "Extreme Traffic Value"
  ),
  Business_Meaning = c(
    "Checks duplicates, missing traffic, negative traffic, and unknown statuses.",
    "Checks whether expected stores reported in the latest raw counter feed.",
    "Checks whether expected stores are present in final Stage 3 output.",
    "A business population failed its expected-store coverage threshold.",
    "Traffic exists, but enterprise store attributes are incomplete.",
    "Percentage of final rows populated by the model.",
    "Traffic value above the configured daily monitoring threshold."
  )
)

# =============================================================================
# REPORT PATHS
# =============================================================================

report_execution_date_text <- format(report_execution_date_value, "%m_%d_%Y")
daily_report_file <- file.path(
  combined_report_dir,
  paste0("daily_", report_execution_date_text, ".xlsx")
)
temporary_report_file <- file.path(
  validation_dir,
  paste0("daily_", report_execution_date_text, "_temporary.xlsx")
)
daily_report_metadata_file <- file.path(validation_dir, "daily_report_metadata.rds")

# =============================================================================
# WORKBOOK AND STYLES
# =============================================================================

wb <- createWorkbook(creator = "Stage 3 Daily Validation")

title_blue <- "#4472C4"
light_blue <- "#D9EAF7"
light_green <- "#E2F0D9"
light_cream <- "#FFF2CC"
light_rose <- "#F4CCCC"
light_grey <- "#F2F2F2"
medium_blue <- "#D9E1F2"
dark_text <- "#333333"
white <- "#FFFFFF"
border_grey <- "#B7C9E2"

title_style <- createStyle(
  fontName = "Calibri",
  fontSize = 16,
  fontColour = white,
  fgFill = title_blue,
  textDecoration = "bold",
  halign = "left",
  valign = "center"
)
subtitle_style <- createStyle(
  fontName = "Calibri",
  fontSize = 11,
  fontColour = dark_text,
  fgFill = light_blue,
  halign = "left",
  valign = "center",
  wrapText = TRUE
)
section_style <- createStyle(
  fontName = "Calibri",
  fontSize = 11,
  fontColour = dark_text,
  fgFill = light_blue,
  textDecoration = "bold",
  halign = "left",
  valign = "center"
)
header_style <- createStyle(
  fontName = "Calibri",
  fontSize = 10,
  fontColour = dark_text,
  fgFill = medium_blue,
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "Bottom",
  borderColour = border_grey
)
body_style <- createStyle(
  fontName = "Calibri",
  fontSize = 10,
  fontColour = dark_text,
  valign = "top",
  wrapText = TRUE
)
status_ready_style <- createStyle(
  fontName = "Calibri",
  fontSize = 15,
  fontColour = dark_text,
  fgFill = light_green,
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "TopBottomLeftRight",
  borderColour = "#A9D18E"
)
status_fail_style <- createStyle(
  fontName = "Calibri",
  fontSize = 15,
  fontColour = dark_text,
  fgFill = light_rose,
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "TopBottomLeftRight",
  borderColour = "#E6B8B7"
)
label_style <- createStyle(
  fontName = "Calibri",
  fontSize = 10,
  fontColour = dark_text,
  fgFill = light_grey,
  textDecoration = "bold",
  valign = "center",
  wrapText = TRUE
)
value_style <- createStyle(
  fontName = "Calibri",
  fontSize = 10,
  fontColour = dark_text,
  valign = "center",
  wrapText = TRUE
)
date_style <- createStyle(numFmt = "mmm d, yyyy")
integer_style <- createStyle(numFmt = "#,##0")
decimal_style <- createStyle(numFmt = "#,##0.00")

# =============================================================================
# WORKBOOK HELPERS
# =============================================================================

write_title <- function(sheet_name, title, subtitle, last_column) {
  writeData(wb, sheet_name, title, startRow = 1L, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(last_column), rows = 1L)
  addStyle(
    wb,
    sheet_name,
    title_style,
    rows = 1L,
    cols = seq_len(last_column),
    gridExpand = TRUE
  )

  writeData(wb, sheet_name, subtitle, startRow = 2L, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(last_column), rows = 2L)
  addStyle(
    wb,
    sheet_name,
    subtitle_style,
    rows = 2L,
    cols = seq_len(last_column),
    gridExpand = TRUE
  )
  setRowHeights(wb, sheet_name, rows = 1L, heights = 28)
  setRowHeights(wb, sheet_name, rows = 2L, heights = 34)
}

write_section <- function(sheet_name, title, row, last_column) {
  writeData(wb, sheet_name, title, startRow = row, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(last_column), rows = row)
  addStyle(
    wb,
    sheet_name,
    section_style,
    rows = row,
    cols = seq_len(last_column),
    gridExpand = TRUE
  )
}

write_report_table <- function(
  sheet_name,
  data,
  start_row,
  table_name,
  widths,
  empty_message = "No issues were found."
) {
  report_data <- prepare_report_data(data, empty_message)

  writeDataTable(
    wb,
    sheet_name,
    report_data,
    startRow = start_row,
    startCol = 1L,
    tableName = table_name,
    tableStyle = "TableStyleLight9",
    withFilter = TRUE
  )

  addStyle(
    wb,
    sheet_name,
    header_style,
    rows = start_row,
    cols = seq_len(ncol(report_data)),
    gridExpand = TRUE
  )

  if (nrow(report_data) > 0L) {
    addStyle(
      wb,
      sheet_name,
      body_style,
      rows = seq.int(start_row + 1L, start_row + nrow(report_data)),
      cols = seq_len(ncol(report_data)),
      gridExpand = TRUE
    )
  }

  width_count <- min(length(widths), ncol(report_data))
  if (width_count > 0L) {
    setColWidths(
      wb,
      sheet_name,
      cols = seq_len(width_count),
      widths = widths[seq_len(width_count)]
    )
  }

  invisible(report_data)
}

format_columns <- function(sheet_name, data, start_row, columns, style) {
  column_numbers <- match(columns, names(data))
  column_numbers <- column_numbers[!is.na(column_numbers)]
  if (nrow(data) > 0L && length(column_numbers) > 0L) {
    addStyle(
      wb,
      sheet_name,
      style,
      rows = seq.int(start_row + 1L, start_row + nrow(data)),
      cols = column_numbers,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
}

color_status <- function(sheet_name, data, start_row, status_column = "Status") {
  if (nrow(data) == 0L || !status_column %in% names(data)) return(invisible(NULL))

  status_column_number <- match(status_column, names(data))
  status_values <- toupper(trimws(as.character(data[[status_column]])))

  for (status_name in c("PASS", "REVIEW", "FAIL")) {
    rows <- which(status_values == status_name)
    if (length(rows) > 0L) {
      status_style <- switch(
        status_name,
        PASS = createStyle(fgFill = light_green),
        REVIEW = createStyle(fgFill = light_cream),
        FAIL = createStyle(fgFill = light_rose)
      )
      addStyle(
        wb,
        sheet_name,
        status_style,
        rows = start_row + rows,
        cols = status_column_number,
        gridExpand = TRUE,
        stack = TRUE
      )
    }
  }
}

append_definitions <- function(sheet_name, data_end_row, definitions, last_column) {
  definition_row <- data_end_row + 3L
  write_section(sheet_name, "How to Read This Sheet", definition_row, last_column)

  writeDataTable(
    wb,
    sheet_name,
    definitions,
    startRow = definition_row + 1L,
    startCol = 1L,
    tableStyle = "TableStyleLight9",
    withFilter = FALSE
  )

  addStyle(
    wb,
    sheet_name,
    body_style,
    rows = seq.int(
      definition_row + 2L,
      definition_row + 1L + nrow(definitions)
    ),
    cols = 1:2,
    gridExpand = TRUE
  )

  setColWidths(wb, sheet_name, cols = 1L, widths = 36)
  setColWidths(wb, sheet_name, cols = 2L, widths = 88)
}

# =============================================================================
# SHEET 1: BUSINESS SUMMARY
# =============================================================================

summary_sheet <- "1 Business Summary"
addWorksheet(wb, summary_sheet, gridLines = FALSE)
write_title(
  summary_sheet,
  "Stage 3 Daily Traffic Report",
  paste0(
    "Traffic report through: ",
    format_date_text(report_date),
    " | Counter feed through: ",
    format_date_text(traffic_feed_through_date)
  ),
  last_column = 6L
)

write_section(summary_sheet, "Business Decision", 4L, 6L)
writeData(wb, summary_sheet, report_status, startRow = 5L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 5:6)
addStyle(
  wb,
  summary_sheet,
  if (report_status == "READY TO USE") status_ready_style else status_fail_style,
  rows = 5:6,
  cols = 1:6,
  gridExpand = TRUE
)

write_section(summary_sheet, "What Happened", 8L, 6L)
writeData(wb, summary_sheet, status_explanation, startRow = 9L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 9:10)
addStyle(wb, summary_sheet, body_style, rows = 9:10, cols = 1:6, gridExpand = TRUE)

write_section(summary_sheet, "Required Action", 12L, 6L)
writeData(wb, summary_sheet, next_action, startRow = 13L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 13:14)
addStyle(
  wb,
  summary_sheet,
  if (report_status == "READY TO USE") status_ready_style else status_fail_style,
  rows = 13:14,
  cols = 1:6,
  gridExpand = TRUE
)

write_section(summary_sheet, "Key Business Metrics", 16L, 6L)
summary_start_row <- 17L
write_report_table(
  summary_sheet,
  summary_metrics,
  summary_start_row,
  "DailyBusinessSummaryTable",
  c(38, 38)
)
addStyle(
  wb,
  summary_sheet,
  label_style,
  rows = seq.int(summary_start_row + 1L, summary_start_row + nrow(summary_metrics)),
  cols = 1L,
  gridExpand = TRUE
)
addStyle(
  wb,
  summary_sheet,
  value_style,
  rows = seq.int(summary_start_row + 1L, summary_start_row + nrow(summary_metrics)),
  cols = 2L,
  gridExpand = TRUE
)

append_definitions(
  summary_sheet,
  summary_start_row + nrow(summary_metrics),
  summary_definitions,
  6L
)
freezePane(wb, summary_sheet, firstActiveRow = 4L)

# =============================================================================
# SHEET 2: DAILY TRAFFIC BY BRAND
# =============================================================================

brand_sheet <- "2 Daily Traffic by Brand"
addWorksheet(wb, brand_sheet, gridLines = FALSE)
write_title(
  brand_sheet,
  "Daily Traffic by Brand",
  paste0(
    "Latest publishable date: ",
    format_date_text(report_date),
    ". Actual and predicted traffic are shown by business population."
  ),
  last_column = ncol(daily_brand_report)
)

brand_start_row <- 4L
write_report_table(
  brand_sheet,
  daily_brand_report,
  brand_start_row,
  "DailyTrafficByBrandTable",
  c(34, 14, 16, 15, 14, 16, 18, 18, 20, 18, 18)
)
format_columns(
  brand_sheet,
  daily_brand_report,
  brand_start_row,
  c(
    "total_stores",
    "received_stores",
    "missing_stores",
    "actual_rows",
    "predicted_rows",
    "complete_zero_rows",
    "actual_traffic",
    "predicted_traffic",
    "total_traffic"
  ),
  integer_style
)
format_columns(
  brand_sheet,
  daily_brand_report,
  brand_start_row,
  "average_traffic",
  decimal_style
)
append_definitions(
  brand_sheet,
  brand_start_row + nrow(daily_brand_report),
  brand_definitions,
  ncol(daily_brand_report)
)
freezePane(wb, brand_sheet, firstActiveRow = brand_start_row + 1L)

# =============================================================================
# SHEET 3: VALIDATION AND COVERAGE
# =============================================================================

controls_sheet <- "3 Validation & Coverage"
addWorksheet(wb, controls_sheet, gridLines = FALSE)
write_title(
  controls_sheet,
  "Daily Validation & Coverage",
  paste0(
    "Validation checks and 15-day all-brands source coverage through ",
    format_date_text(report_date),
    "."
  ),
  last_column = max(7L, ncol(technical_checks_report))
)

write_section(controls_sheet, "Validation Checks", 4L, max(7L, ncol(technical_checks_report)))
checks_start_row <- 5L
write_report_table(
  controls_sheet,
  technical_checks_report,
  checks_start_row,
  "DailyValidationChecksTable",
  c(38, 14, 70, 70)
)
color_status(controls_sheet, technical_checks_report, checks_start_row, "Status")

coverage_section_row <- checks_start_row + nrow(technical_checks_report) + 3L
write_section(
  controls_sheet,
  "All-Brands Source Coverage Trend",
  coverage_section_row,
  max(7L, ncol(coverage_trend_report))
)
coverage_start_row <- coverage_section_row + 1L
write_report_table(
  controls_sheet,
  coverage_trend_report,
  coverage_start_row,
  "DailyCoverageTrendTable",
  c(18, 18, 18, 18, 18, 20, 14)
)
format_columns(
  controls_sheet,
  coverage_trend_report,
  coverage_start_row,
  "Business_Date",
  date_style
)
format_columns(
  controls_sheet,
  coverage_trend_report,
  coverage_start_row,
  c("Expected_Stores", "Stores_Received", "Missing_Stores", "Raw_Traffic"),
  integer_style
)
format_columns(
  controls_sheet,
  coverage_trend_report,
  coverage_start_row,
  "Coverage_Percent",
  decimal_style
)
color_status(controls_sheet, coverage_trend_report, coverage_start_row, "Status")

append_definitions(
  controls_sheet,
  coverage_start_row + nrow(coverage_trend_report),
  control_definitions,
  max(7L, ncol(coverage_trend_report))
)
freezePane(wb, controls_sheet, firstActiveRow = 5L)

# =============================================================================
# PAGE SETTINGS
# =============================================================================

pageSetup(wb, summary_sheet, orientation = "portrait", fitToWidth = 1L, fitToHeight = 0L)
pageSetup(wb, brand_sheet, orientation = "landscape", fitToWidth = 1L, fitToHeight = 0L)
pageSetup(wb, controls_sheet, orientation = "landscape", fitToWidth = 1L, fitToHeight = 0L)

# =============================================================================
# SAVE REPORT
# =============================================================================

report_execution_date_text <- format(report_execution_date_value, "%m_%d_%Y")

if (file.exists(temporary_report_file)) unlink(temporary_report_file, force = TRUE)
saveWorkbook(wb, temporary_report_file, overwrite = TRUE)

if (
  !file.exists(temporary_report_file) ||
    is.na(file.info(temporary_report_file)$size) ||
    file.info(temporary_report_file)$size <= 0
) {
  stop("Temporary daily report was not created correctly.", call. = FALSE)
}

if (file.exists(daily_report_file)) unlink(daily_report_file, force = TRUE)
if (!file.copy(temporary_report_file, daily_report_file, overwrite = TRUE)) {
  stop(paste0("Daily report could not be published:\n", daily_report_file), call. = FALSE)
}
unlink(temporary_report_file, force = TRUE)

daily_report_information <- file.info(daily_report_file)
daily_report_md5 <- unname(tools::md5sum(daily_report_file))

# =============================================================================
# SAVE METADATA
# =============================================================================

daily_report_metadata <- list(
  stage = "STAGE3",
  report_type = "DAILY",
  report_version = DAILY_REPORT_VERSION,
  pipeline_status = pipeline_status,
  business_status = overall_status,
  report_status = report_status,
  report_execution_date = report_execution_date_value,
  report_business_date = report_date,
  traffic_feed_through_date = traffic_feed_through_date,
  expected_store_count = safe_integer(all_brands_row$Expected_Stores),
  received_store_count = safe_integer(all_brands_row$Stores_Received),
  source_coverage_percent = safe_numeric(all_brands_row$Coverage_Percent),
  actual_traffic = safe_numeric(all_brands_row$Actual_Traffic),
  predicted_traffic = safe_numeric(all_brands_row$Predicted_Traffic),
  final_traffic = safe_numeric(all_brands_row$Final_Traffic),
  unmapped_stores = unmapped_population,
  report_file = daily_report_file,
  report_size_bytes = daily_report_information$size,
  report_md5 = daily_report_md5,
  sheet_names = names(wb),
  created_at = Sys.time()
)

write_rds_safely(daily_report_metadata, daily_report_metadata_file)

# =============================================================================
# FINAL SUMMARY
# =============================================================================

message("")
message("========================================")
message("STAGE 3 BUSINESS DAILY REPORT CREATED")
message("========================================")
message("Report version: ", DAILY_REPORT_VERSION)
message("Pipeline status: ", pipeline_status)
message("Business status: ", overall_status)
message("Report status: ", report_status)
message("Report execution date: ", report_execution_date_value)
message("Traffic report through: ", report_date)
message("Traffic feed through: ", traffic_feed_through_date)
message("Actual traffic: ", format_integer_text(all_brands_row$Actual_Traffic))
message("Predicted traffic: ", format_integer_text(all_brands_row$Predicted_Traffic))
message("Final traffic: ", format_integer_text(all_brands_row$Final_Traffic))
message("Unmapped stores: ", ifelse(length(unmapped_population) == 0L, "NONE", paste(unmapped_population, collapse = ", ")))
message("Workbook sheets: ", length(names(wb)))
message("Daily report: ", daily_report_file)
message("Report metadata: ", daily_report_metadata_file)
message("Report bytes: ", daily_report_information$size)
message("Report MD5: ", daily_report_md5)
message("MODULE 10 COMPLETE")
