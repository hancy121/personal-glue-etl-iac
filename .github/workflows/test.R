# =============================================================================
# WEEKLY BUSINESS REPORT
# STAGE 3 BUSINESS-READY VALIDATION PIPELINE
# AWS SAGEMAKER
# =============================================================================

options(warn = 1, stringsAsFactors = FALSE)

WEEKLY_REPORT_VERSION <- "WEEKLY_BUSINESS_REPORT_V8"

required_packages <- c("data.table", "openxlsx")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
]
if (length(missing_packages) > 0L) {
  stop(
    paste0("Required R package(s) are not installed: ", paste(missing_packages, collapse = ", ")),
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
  stop(paste0("Weekly report configuration file was not found:\n", configuration_file), call. = FALSE)
}
source(configuration_file, local = TRUE)

message("")
message("========================================")
message("WEEKLY BUSINESS REPORT STARTED")
message("REPORT VERSION: ", WEEKLY_REPORT_VERSION)
message("========================================")

# =============================================================================
# HELPERS
# =============================================================================

validate_columns <- function(data, required_columns, object_name) {
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      paste0(object_name, " is missing required column(s): ", paste(missing_columns, collapse = ", ")),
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

safe_character <- function(value, default_value = "Unavailable") {
  if (length(value) == 0L || is.na(value[[1L]]) || !nzchar(trimws(as.character(value[[1L]])))) {
    return(default_value)
  }
  as.character(value[[1L]])
}

format_date_text <- function(value) {
  parsed_date <- suppressWarnings(as.Date(as.character(value)))
  if (length(parsed_date) != 1L || is.na(parsed_date)) return("Unavailable")
  format(parsed_date, "%B %d, %Y")
}

format_percent_text <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Unavailable")
  paste0(format(round(value, 2), nsmall = 2, trim = TRUE), "%")
}

format_number_text <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Unavailable")
  format(round(value, 0), big.mark = ",", scientific = FALSE, trim = TRUE)
}

write_rds_safely <- function(object, output_path) {
  temporary_path <- paste0(output_path, ".tmp")
  if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE)
  saveRDS(object, temporary_path, compress = TRUE)
  if (!file.exists(temporary_path) || is.na(file.info(temporary_path)$size) || file.info(temporary_path)$size <= 0) {
    stop(paste0("Failed to create temporary metadata:\n", temporary_path), call. = FALSE)
  }
  if (file.exists(output_path)) unlink(output_path, force = TRUE)
  if (!file.rename(temporary_path, output_path)) {
    stop(paste0("Failed to create report metadata:\n", output_path), call. = FALSE)
  }
  invisible(output_path)
}

prepare_report_data <- function(data, empty_message = "No records were found.") {
  report_data <- copy(as.data.table(data))
  if (ncol(report_data) == 0L || nrow(report_data) == 0L) {
    return(data.table(Message = empty_message))
  }
  report_data
}

# =============================================================================
# CONFIGURATION AND INPUT
# =============================================================================

required_configuration_variables <- c(
  "validation_dir", "combined_reports_dir", "weekly_report_file",
  "report_execution_date", "report_execution_date_suffix", "overwrite_same_day_reports"
)
missing_configuration_variables <- required_configuration_variables[
  !vapply(required_configuration_variables, exists, logical(1), inherits = TRUE)
]
if (length(missing_configuration_variables) > 0L) {
  stop(
    paste0("Missing weekly report configuration variable(s): ", paste(missing_configuration_variables, collapse = ", ")),
    call. = FALSE
  )
}

dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(combined_reports_dir, recursive = TRUE, showWarnings = FALSE)

weekly_validation_result_file <- file.path(validation_dir, "weekly_validation_result.rds")
weekly_report_metadata_file <- file.path(validation_dir, "weekly_report_metadata.rds")

if (!file.exists(weekly_validation_result_file)) {
  stop(paste0("Weekly validation result was not found:\n", weekly_validation_result_file), call. = FALSE)
}

result <- readRDS(weekly_validation_result_file)
if (!is.list(result)) stop("Weekly validation result is not a list.", call. = FALSE)

required_result_objects <- c(
  "executive", "checks", "weekly_summary", "daily_trend",
  "missing_store_detail", "missing_final_store_days", "output_quality",
  "overall_status", "publish_recommendation", "report_date", "report_date_source",
  "fiscal_year", "fiscal_week", "week_start", "week_through", "week_end",
  "week_end_reached", "raw_expected_store_days", "raw_received_store_days",
  "raw_missing_store_days", "raw_store_day_coverage_percent",
  "final_expected_store_days", "final_received_store_days",
  "final_missing_store_days", "final_store_day_coverage_percent",
  "missing_required_brands", "unmapped_stores", "isolated_store_exception_count"
)
missing_result_objects <- setdiff(required_result_objects, names(result))
if (length(missing_result_objects) > 0L) {
  stop(
    paste0(
      "Weekly validation result is missing object(s): ",
      paste(missing_result_objects, collapse = ", "),
      ". Run the matching weekly validation script first."
    ),
    call. = FALSE
  )
}

executive <- as.data.table(result$executive)
checks <- as.data.table(result$checks)
weekly_summary <- as.data.table(result$weekly_summary)
daily_trend <- as.data.table(result$daily_trend)
missing_store_detail <- as.data.table(result$missing_store_detail)
missing_final_store_days <- as.data.table(result$missing_final_store_days)
output_quality <- as.data.table(result$output_quality)

overall_status <- toupper(trimws(as.character(result$overall_status)))
publish_recommendation <- safe_character(result$publish_recommendation)
report_date <- as.IDate(as.character(result$report_date))
report_date_source <- safe_character(result$report_date_source)
REPORT_FY <- suppressWarnings(as.integer(result$fiscal_year))
REPORT_WEEK <- trimws(as.character(result$fiscal_week))
WEEK_START <- as.IDate(as.character(result$week_start))
WEEK_THROUGH <- as.IDate(as.character(result$week_through))
WEEK_END <- as.IDate(as.character(result$week_end))
week_end_reached <- isTRUE(result$week_end_reached)

raw_expected_store_days <- safe_integer(result$raw_expected_store_days)
raw_received_store_days <- safe_integer(result$raw_received_store_days)
raw_missing_store_days <- safe_integer(result$raw_missing_store_days)
raw_store_day_coverage_percent <- safe_numeric(result$raw_store_day_coverage_percent)
final_expected_store_days <- safe_integer(result$final_expected_store_days)
final_received_store_days <- safe_integer(result$final_received_store_days)
final_missing_store_days_count <- safe_integer(result$final_missing_store_days)
final_store_day_coverage_percent <- safe_numeric(result$final_store_day_coverage_percent)
missing_required_brands <- as.character(result$missing_required_brands)
missing_required_brands <- missing_required_brands[!is.na(missing_required_brands) & nzchar(missing_required_brands)]
unmapped_stores <- as.character(result$unmapped_stores)
unmapped_stores <- unmapped_stores[!is.na(unmapped_stores) & nzchar(unmapped_stores)]
isolated_store_exception_count <- safe_integer(result$isolated_store_exception_count)

attention_store_ids <- character()
if ("ssc_store_number" %in% names(missing_store_detail) && nrow(missing_store_detail) > 0L) {
  attention_store_ids <- sort(unique(as.character(missing_store_detail$ssc_store_number)))
  attention_store_ids <- attention_store_ids[
    !is.na(attention_store_ids) & nzchar(trimws(attention_store_ids))
  ]
}
attention_items <- unique(c(
  attention_store_ids,
  unmapped_stores
))
stores_requiring_attention <- if (length(attention_items) > 0L) {
  paste(attention_items, collapse = ", ")
} else if (isolated_store_exception_count > 0L) {
  paste0(isolated_store_exception_count, " store(s) with recurring missing data")
} else {
  "None"
}

# =============================================================================
# VALIDATE TABLES
# =============================================================================

validate_columns(
  checks,
  c("Validation_Check", "Status", "Result", "Business_Meaning"),
  "Weekly checks"
)
validate_columns(
  weekly_summary,
  c(
    "Fiscal_Year", "Fiscal_Week", "Week_Start", "Week_Through",
    "Official_Week_End", "Business_Brand", "Mapping_Status", "Stores",
    "Store_Days", "Expected_Store_Days", "Received_Store_Days",
    "Missing_Store_Days", "Coverage_Percent", "Actual_Rows",
    "Predicted_Rows", "Complete_Zero_Rows", "Actual_Traffic",
    "Predicted_Traffic", "Final_Traffic", "Reconciliation_Gap",
    "Predicted_Share_Percent", "Status", "Business_Note"
  ),
  "Weekly summary"
)
validate_columns(
  daily_trend,
  c(
    "Business_Date", "Fiscal_Day", "Expected_Stores", "Stores_Received",
    "Missing_Stores", "Coverage_Percent", "Actual_Rows", "Predicted_Rows",
    "Complete_Zero_Rows", "Actual_Traffic", "Predicted_Traffic",
    "Final_Traffic", "Predicted_Share_Percent", "Source_Status", "Output_Status"
  ),
  "Weekly daily trend"
)

checks[, Status := toupper(trimws(as.character(Status)))]
weekly_summary[, `:=`(
  Week_Start = as.Date(Week_Start),
  Week_Through = as.Date(Week_Through),
  Official_Week_End = as.Date(Official_Week_End),
  Status = toupper(trimws(as.character(Status)))
)]
daily_trend[, `:=`(
  Business_Date = as.Date(Business_Date),
  Source_Status = toupper(trimws(as.character(Source_Status))),
  Output_Status = toupper(trimws(as.character(Output_Status)))
)]

# =============================================================================
# PERIOD AND BUSINESS DECISION
# =============================================================================

period_label <- if (week_end_reached) "Complete Fiscal Week" else "Week-to-Date"

failed_checks <- unique(checks[Status == "FAIL", Business_Meaning])
review_checks <- unique(checks[Status == "REVIEW", Business_Meaning])

format_check_list <- function(check_names) {
  if (length(check_names) == 0L) return("")
  paste(check_names, collapse = "; ")
}

if (overall_status == "FAIL") {
  report_status <- "DO NOT USE"
  decision_explanation <- paste0(
    "FAIL: Weekly traffic must not be used because blocking validation checks failed: ",
    format_check_list(failed_checks),
    ". Resolve these issues and rerun the weekly validation."
  )
  required_action <- paste0(
    "Do not use FY", REPORT_FY, " Week ", REPORT_WEEK,
    " traffic through ", format_date_text(WEEK_THROUGH),
    " until the failed checks are resolved and validation passes."
  )
} else if (overall_status == "REVIEW") {
  report_status <- "READY WITH EXCEPTIONS"
  decision_explanation <- paste0(
    "REVIEW: Weekly traffic is available, but follow-up is required for: ",
    format_check_list(review_checks),
    ". These checks are non-blocking under the current validation rules."
  )
  required_action <- paste0(
    "Review the listed exceptions before using FY", REPORT_FY,
    " Week ", REPORT_WEEK, " traffic for business decisions."
  )
} else {
  report_status <- "READY TO USE"
  decision_explanation <- paste0(
    "PASS: All weekly validation checks passed. Expected dates, source coverage, ",
    "final output completeness, traffic integrity, and model-usage checks met ",
    "their configured acceptance criteria."
  )
  required_action <- paste0(
    "Weekly Stage 3 traffic for FY", REPORT_FY, " Week ", REPORT_WEEK,
    " through ", format_date_text(WEEK_THROUGH),
    " is ready for business use."
  )
}

all_brands_row <- weekly_summary[Business_Brand == "ALL BRANDS"]
if (nrow(all_brands_row) != 1L) {
  stop("Exactly one ALL BRANDS row was expected in weekly_summary.", call. = FALSE)
}

actual_row_count <- safe_integer(all_brands_row$Actual_Rows)
predicted_row_count <- safe_integer(all_brands_row$Predicted_Rows)
complete_zero_row_count <- safe_integer(all_brands_row$Complete_Zero_Rows)
predicted_share_percent <- safe_numeric(all_brands_row$Predicted_Share_Percent)
actual_weekly_traffic <- safe_numeric(all_brands_row$Actual_Traffic)
predicted_weekly_traffic <- safe_numeric(all_brands_row$Predicted_Traffic)
total_final_weekly_traffic <- safe_numeric(all_brands_row$Final_Traffic)
other_final_traffic <- safe_numeric(all_brands_row$Reconciliation_Gap)

business_conclusion <- paste0(
  "FY", REPORT_FY, " Week ", REPORT_WEEK, " is reported as ", period_label,
  " because the official week ends on ", format_date_text(WEEK_END),
  ". Through ", format_date_text(WEEK_THROUGH), ", actual traffic was ",
  format_number_text(actual_weekly_traffic), ", predicted traffic was ",
  format_number_text(predicted_weekly_traffic), ", and final traffic was ",
  format_number_text(total_final_weekly_traffic),
  ". Final store-day coverage was ",
  format_percent_text(final_store_day_coverage_percent),
  "."
)

summary_metrics <- data.table(
  Metric = c(
    "Reporting Period", "Fiscal Period", "Week Start", "Week Through",
    "Official Week End", "Expected Store-Days", "Received Store-Days",
    "Missing Store-Days", "Store-Day Coverage", "Actual Counter Rows",
    "Model-Predicted Rows", "Complete-Zero Rows", "Predicted Share",
    "Actual Weekly Traffic", "Predicted Weekly Traffic",
    "Other Final Traffic", "Final Weekly Traffic",
    "Unmapped Stores", "Stores Requiring Attention"
  ),
  Result = c(
    period_label,
    paste0("FY", REPORT_FY, " Week ", REPORT_WEEK),
    format_date_text(WEEK_START),
    format_date_text(WEEK_THROUGH),
    format_date_text(WEEK_END),
    format_number_text(final_expected_store_days),
    format_number_text(final_received_store_days),
    format_number_text(final_missing_store_days_count),
    format_percent_text(final_store_day_coverage_percent),
    format_number_text(actual_row_count),
    format_number_text(predicted_row_count),
    format_number_text(complete_zero_row_count),
    format_percent_text(predicted_share_percent),
    format_number_text(actual_weekly_traffic),
    format_number_text(predicted_weekly_traffic),
    format_number_text(other_final_traffic),
    format_number_text(total_final_weekly_traffic),
    ifelse(length(unmapped_stores) == 0L, "None", paste(unmapped_stores, collapse = ", ")),
    stores_requiring_attention
  )
)

# =============================================================================
# BUSINESS TABLES
# =============================================================================

weekly_brand_report <- weekly_summary[, .(
  Brand = Business_Brand,
  Expected_Store_Days,
  Received_Store_Days,
  Missing_Store_Days,
  Coverage_Percent,
  Actual_Traffic,
  Predicted_Traffic,
  Final_Traffic,
  Predicted_Share_Percent,
  Status,
  Business_Note
)]

daily_business_report <- daily_trend[, .(
  Business_Date,
  Fiscal_Day,
  Expected_Stores,
  Stores_Received,
  Missing_Stores,
  Coverage_Percent,
  Actual_Rows,
  Predicted_Rows,
  Complete_Zero_Rows,
  Actual_Traffic,
  Predicted_Traffic,
  Final_Traffic,
  Predicted_Share_Percent,
  Status = Source_Status
)]
setorder(daily_business_report, Business_Date)

technical_control_report <- checks[, .(
  Control = Validation_Check,
  Status,
  Result,
  Business_Meaning
)]
technical_control_report[Control == "Persistent store exceptions", Control := "Stores Requiring Attention"]

# =============================================================================
# DEFINITIONS
# =============================================================================

summary_definitions <- data.table(
  Field = c(
    "Week-to-Date", "Store-Day Coverage", "Actual Counter Rows",
    "Model-Predicted Rows", "Complete-Zero Rows", "Actual Traffic",
    "Predicted Traffic", "Other Final Traffic", "Final Traffic",
    "Unmapped Stores", "Stores Requiring Attention"
  ),
  Business_Meaning = c(
    "The fiscal week has not officially ended; values include completed dates only through the report-through date.",
    "Expected store-days present in final Stage 3 output divided by expected store-days.",
    "Rows using directly observed physical-counter traffic.",
    "Rows populated by the approved missing-days model.",
    "Rows classified as legitimate zero-traffic days.",
    "Traffic directly observed from valid counter rows.",
    "Traffic generated by the approved missing-days model.",
    "Final traffic not classified as actual or predicted. A nonzero value should be understood as a separate traffic classification.",
    "Official Stage 3 traffic after all row classifications are applied.",
    "Business populations with traffic data but incomplete enterprise classification.",
    "Store identifiers or business populations flagged in the weekly missing-store or mapping details."
  )
)

brand_definitions <- data.table(
  Field = c(
    "Brand", "Expected Store-Days", "Received Store-Days",
    "Missing Store-Days", "Coverage Percent", "Actual Traffic",
    "Predicted Traffic", "Final Traffic", "Predicted Share Percent",
    "Status", "Business Notes"
  ),
  Business_Meaning = c(
    "Business population being evaluated.",
    "Total store-date records expected during the selected fiscal week.",
    "Total expected store-date records received during the selected fiscal week.",
    "Expected store-date records not received during the selected fiscal week.",
    "Received store-days divided by expected store-days.",
    "Total traffic directly observed from valid counter rows during the week.",
    "Total traffic generated by the approved missing-days model during the week.",
    "Official Stage 3 traffic for the week after all row classifications are applied.",
    "Percentage of weekly final store-day rows populated by the model.",
    "PASS is acceptable, REVIEW requires attention, and FAIL blocks use.",
    "Business-facing explanation of the brand's weekly result."
  )
)

control_definitions <- data.table(
  Field = c(
    "Expected Fiscal Dates", "Raw Counter Coverage", "Final Output Coverage",
    "Source Failure", "Stores Requiring Attention", "Required Business Population",
    "Unmapped Store", "Pipeline Output Integrity", "Predicted Traffic Share",
    "Extreme Traffic Value"
  ),
  Business_Meaning = c(
    "Confirms every fiscal date through the report-through date is present.",
    "Checks physical-counter completeness before modeling.",
    "Checks expected store-days are present after Stage 3 processing.",
    "A date or business population failed source coverage thresholds.",
    "Identifies store or business-population records that need follow-up for missing data or mapping.",
    "Confirms KAY, ZALES, JARED, and Banter by Piercing Pagoda are represented.",
    "Traffic exists, but enterprise store attributes are incomplete.",
    "Checks duplicates, missing traffic, negative traffic, unknown statuses, and unresolved predictions.",
    "Percentage of final rows populated by the model.",
    "Traffic value above the weekly monitoring threshold."
  )
)

# =============================================================================
# WORKBOOK
# =============================================================================

wb <- createWorkbook(creator = "Stage 3 Weekly Business Report")

title_blue <- "#203864"
section_blue <- "#4472C4"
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
  fontName = "Calibri", fontSize = 16, fontColour = white,
  fgFill = title_blue, textDecoration = "bold", halign = "left", valign = "center"
)
subtitle_style <- createStyle(
  fontName = "Calibri", fontSize = 11, fontColour = dark_text,
  fgFill = light_blue, halign = "left", valign = "center", wrapText = TRUE
)
section_style <- createStyle(
  fontName = "Calibri", fontSize = 11, fontColour = white,
  fgFill = section_blue, textDecoration = "bold", halign = "left", valign = "center"
)
header_style <- createStyle(
  fontName = "Calibri", fontSize = 10, fontColour = dark_text,
  fgFill = medium_blue, textDecoration = "bold", halign = "center",
  valign = "center", wrapText = TRUE, border = "Bottom", borderColour = border_grey
)
body_style <- createStyle(
  fontName = "Calibri", fontSize = 10, fontColour = dark_text,
  valign = "top", wrapText = TRUE
)
label_style <- createStyle(
  fontName = "Calibri", fontSize = 10, fontColour = dark_text,
  fgFill = light_grey, textDecoration = "bold", valign = "center", wrapText = TRUE
)
value_style <- createStyle(
  fontName = "Calibri", fontSize = 10, fontColour = dark_text,
  valign = "center", wrapText = TRUE
)
status_ready_style <- createStyle(
  fontName = "Calibri", fontSize = 15, fontColour = dark_text,
  fgFill = light_green, textDecoration = "bold", halign = "center",
  valign = "center", wrapText = TRUE, border = "TopBottomLeftRight",
  borderColour = "#A9D18E"
)
status_review_style <- createStyle(
  fontName = "Calibri", fontSize = 15, fontColour = dark_text,
  fgFill = light_cream, textDecoration = "bold", halign = "center",
  valign = "center", wrapText = TRUE, border = "TopBottomLeftRight",
  borderColour = "#D6B656"
)
status_fail_style <- createStyle(
  fontName = "Calibri", fontSize = 15, fontColour = dark_text,
  fgFill = light_rose, textDecoration = "bold", halign = "center",
  valign = "center", wrapText = TRUE, border = "TopBottomLeftRight",
  borderColour = "#E6B8B7"
)
pass_cell_style <- createStyle(
  fontColour = "#006100", fgFill = "#C6EFCE",
  textDecoration = "bold", halign = "center"
)
review_cell_style <- createStyle(
  fontColour = "#9C6500", fgFill = "#FFEB9C",
  textDecoration = "bold", halign = "center"
)
fail_cell_style <- createStyle(
  fontColour = "#9C0006", fgFill = "#FFC7CE",
  textDecoration = "bold", halign = "center"
)
date_style <- createStyle(numFmt = "mmm d, yyyy")
integer_style <- createStyle(numFmt = "#,##0")
decimal_style <- createStyle(numFmt = "#,##0.00")

write_title <- function(sheet_name, title, subtitle, last_column) {
  last_column <- max(as.integer(last_column), 1L)
  writeData(wb, sheet_name, title, startRow = 1L, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(last_column), rows = 1L)
  addStyle(wb, sheet_name, title_style, rows = 1L, cols = seq_len(last_column), gridExpand = TRUE)
  writeData(wb, sheet_name, subtitle, startRow = 2L, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(last_column), rows = 2L)
  addStyle(wb, sheet_name, subtitle_style, rows = 2L, cols = seq_len(last_column), gridExpand = TRUE)
  setRowHeights(wb, sheet_name, rows = 1L, heights = 28)
  setRowHeights(wb, sheet_name, rows = 2L, heights = 38)
}

write_section <- function(sheet_name, title, row, last_column) {
  writeData(wb, sheet_name, title, startRow = row, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(last_column), rows = row)
  addStyle(wb, sheet_name, section_style, rows = row, cols = seq_len(last_column), gridExpand = TRUE)
}

write_report_table <- function(
  sheet_name, data, start_row, table_name, widths,
  empty_message = "No records were found."
) {
  report_data <- prepare_report_data(data, empty_message)
  writeDataTable(
    wb, sheet_name, report_data, startRow = start_row, startCol = 1L,
    tableName = table_name, tableStyle = "TableStyleLight9", withFilter = TRUE
  )
  addStyle(
    wb, sheet_name, header_style, rows = start_row,
    cols = seq_len(ncol(report_data)), gridExpand = TRUE
  )
  if (nrow(report_data) > 0L) {
    addStyle(
      wb, sheet_name, body_style,
      rows = seq.int(start_row + 1L, start_row + nrow(report_data)),
      cols = seq_len(ncol(report_data)), gridExpand = TRUE
    )
  }
  width_count <- min(length(widths), ncol(report_data))
  if (width_count > 0L) {
    setColWidths(
      wb, sheet_name, cols = seq_len(width_count),
      widths = widths[seq_len(width_count)]
    )
  }
  invisible(report_data)
}

format_columns <- function(sheet_name, data, start_row, column_names, style) {
  if (nrow(data) == 0L) return(invisible(NULL))
  column_numbers <- match(column_names, names(data))
  column_numbers <- column_numbers[!is.na(column_numbers)]
  if (length(column_numbers) == 0L) return(invisible(NULL))
  addStyle(
    wb, sheet_name, style,
    rows = seq.int(start_row + 1L, start_row + nrow(data)),
    cols = column_numbers, gridExpand = TRUE, stack = TRUE
  )
}

color_status_cells <- function(sheet_name, data, start_row, status_column = "Status") {
  if (nrow(data) == 0L || !status_column %in% names(data)) return(invisible(NULL))
  status_column_number <- match(status_column, names(data))
  status_values <- toupper(trimws(as.character(data[[status_column]])))
  style_map <- list(PASS = pass_cell_style, REVIEW = review_cell_style, FAIL = fail_cell_style)
  for (status_name in names(style_map)) {
    rows <- which(status_values == status_name)
    if (length(rows) > 0L) {
      addStyle(
        wb, sheet_name, style_map[[status_name]],
        rows = start_row + rows, cols = status_column_number,
        gridExpand = TRUE, stack = TRUE
      )
    }
  }
}

append_definitions <- function(sheet_name, data_end_row, definitions, last_column) {
  definition_row <- data_end_row + 3L
  write_section(sheet_name, "How to Read This Sheet", definition_row, last_column)
  writeDataTable(
    wb, sheet_name, definitions, startRow = definition_row + 1L, startCol = 1L,
    tableStyle = "TableStyleLight9", withFilter = FALSE
  )
  addStyle(
    wb, sheet_name, body_style,
    rows = seq.int(definition_row + 2L, definition_row + 1L + nrow(definitions)),
    cols = 1:2, gridExpand = TRUE
  )
  setColWidths(wb, sheet_name, cols = 1L, widths = 36)
  setColWidths(wb, sheet_name, cols = 2L, widths = 88)
}

report_subtitle <- paste0(
  "Fiscal Year ", REPORT_FY, " | Fiscal Week ", REPORT_WEEK,
  " | ", period_label, " | ", format_date_text(WEEK_START),
  " through ", format_date_text(WEEK_THROUGH)
)

# =============================================================================
# SHEET 1: WEEKLY SUMMARY
# =============================================================================

summary_sheet <- "1 Weekly Summary"
addWorksheet(wb, summary_sheet, gridLines = FALSE)
write_title(
  summary_sheet,
  "Stage 3 Weekly Traffic Report",
  report_subtitle,
  6L
)

write_section(summary_sheet, "Weekly Decision", 4L, 6L)
writeData(wb, summary_sheet, report_status, startRow = 5L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 5L)
writeData(wb, summary_sheet, decision_explanation, startRow = 6L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 6:7)
decision_style <- if (report_status == "READY TO USE") {
  status_ready_style
} else if (report_status == "READY WITH EXCEPTIONS") {
  status_review_style
} else {
  status_fail_style
}
addStyle(wb, summary_sheet, decision_style, rows = 5L, cols = 1:6, gridExpand = TRUE)
addStyle(wb, summary_sheet, body_style, rows = 6:7, cols = 1:6, gridExpand = TRUE)

write_section(summary_sheet, "Business Conclusion", 8L, 6L)
writeData(wb, summary_sheet, business_conclusion, startRow = 9L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 9:11)
addStyle(wb, summary_sheet, body_style, rows = 9:11, cols = 1:6, gridExpand = TRUE)

write_section(summary_sheet, "Required Action", 13L, 6L)
writeData(wb, summary_sheet, required_action, startRow = 14L, startCol = 1L)
mergeCells(wb, summary_sheet, cols = 1:6, rows = 14:16)
addStyle(wb, summary_sheet, decision_style, rows = 14:16, cols = 1:6, gridExpand = TRUE)

write_section(summary_sheet, "Key Weekly Metrics", 18L, 6L)
summary_start_row <- 19L
write_report_table(
  summary_sheet,
  summary_metrics,
  summary_start_row,
  "WeeklySummaryMetricsTable",
  c(40, 38)
)
addStyle(
  wb, summary_sheet, label_style,
  rows = seq.int(summary_start_row + 1L, summary_start_row + nrow(summary_metrics)),
  cols = 1L, gridExpand = TRUE
)
addStyle(
  wb, summary_sheet, value_style,
  rows = seq.int(summary_start_row + 1L, summary_start_row + nrow(summary_metrics)),
  cols = 2L, gridExpand = TRUE
)
append_definitions(
  summary_sheet,
  summary_start_row + nrow(summary_metrics),
  summary_definitions,
  6L
)
freezePane(wb, summary_sheet, firstActiveRow = 4L)

# =============================================================================
# SHEET 2: WEEKLY TRAFFIC BY BRAND
# =============================================================================

brand_sheet <- "2 Weekly Traffic by Brand"
addWorksheet(wb, brand_sheet, gridLines = FALSE)
write_title(
  brand_sheet,
  "Weekly Traffic by Brand",
  paste0(
    report_subtitle,
    ". Weekly actual, model-predicted, and final traffic are shown by business population."
  ),
  ncol(weekly_brand_report)
)
brand_start_row <- 4L
write_report_table(
  brand_sheet,
  weekly_brand_report,
  brand_start_row,
  "WeeklyTrafficByBrandTable",
  c(30, 20, 20, 20, 16, 20, 20, 20, 18, 14, 72)
)
format_columns(
  brand_sheet,
  weekly_brand_report,
  brand_start_row,
  c(
    "Expected_Store_Days", "Received_Store_Days", "Missing_Store_Days",
    "Actual_Traffic", "Predicted_Traffic", "Final_Traffic"
  ),
  integer_style
)
format_columns(
  brand_sheet,
  weekly_brand_report,
  brand_start_row,
  c("Coverage_Percent", "Predicted_Share_Percent"),
  decimal_style
)
color_status_cells(brand_sheet, weekly_brand_report, brand_start_row, "Status")
append_definitions(
  brand_sheet,
  brand_start_row + nrow(weekly_brand_report),
  brand_definitions,
  ncol(weekly_brand_report)
)
freezePane(wb, brand_sheet, firstActiveRow = brand_start_row + 1L)

# =============================================================================
# SHEET 3: VALIDATION AND COVERAGE
# =============================================================================

controls_sheet <- "3 Validation & Coverage"
addWorksheet(wb, controls_sheet, gridLines = FALSE)
write_title(
  controls_sheet,
  "Weekly Validation and Coverage",
  paste0(
    report_subtitle,
    ". This sheet contains weekly validation controls and the daily breakdown within the selected fiscal week."
  ),
  14L
)

write_section(controls_sheet, "Weekly Validation Controls", 4L, 14L)
controls_start_row <- 5L
write_report_table(
  controls_sheet,
  technical_control_report,
  controls_start_row,
  "WeeklyValidationControlsTable",
  c(40, 14, 70, 72)
)
color_status_cells(controls_sheet, technical_control_report, controls_start_row, "Status")

daily_section_row <- controls_start_row + max(nrow(technical_control_report), 1L) + 3L
write_section(controls_sheet, "Daily Breakdown Within the Week", daily_section_row, 14L)
daily_start_row <- daily_section_row + 1L
write_report_table(
  controls_sheet,
  daily_business_report,
  daily_start_row,
  "WeeklyDailyBreakdownTable",
  c(18, 14, 18, 18, 18, 18, 14, 16, 18, 18, 20, 18, 20, 14)
)
format_columns(controls_sheet, daily_business_report, daily_start_row, "Business_Date", date_style)
format_columns(
  controls_sheet,
  daily_business_report,
  daily_start_row,
  c(
    "Expected_Stores", "Stores_Received", "Missing_Stores",
    "Actual_Rows", "Predicted_Rows", "Complete_Zero_Rows",
    "Actual_Traffic", "Predicted_Traffic", "Final_Traffic"
  ),
  integer_style
)
format_columns(
  controls_sheet,
  daily_business_report,
  daily_start_row,
  c("Coverage_Percent", "Predicted_Share_Percent"),
  decimal_style
)
color_status_cells(controls_sheet, daily_business_report, daily_start_row, "Status")
append_definitions(
  controls_sheet,
  daily_start_row + nrow(daily_business_report),
  control_definitions,
  14L
)
freezePane(wb, controls_sheet, firstActiveRow = 5L)

# =============================================================================
# PAGE SETTINGS AND SAVE
# =============================================================================

pageSetup(wb, summary_sheet, orientation = "portrait", fitToWidth = 1L, fitToHeight = 0L)
pageSetup(wb, brand_sheet, orientation = "landscape", fitToWidth = 1L, fitToHeight = 0L)
pageSetup(wb, controls_sheet, orientation = "landscape", fitToWidth = 1L, fitToHeight = 0L)

temporary_weekly_report_file <- file.path(
  validation_dir,
  paste0("weekly_", report_execution_date_suffix, "_temporary.xlsx")
)

if (file.exists(temporary_weekly_report_file)) unlink(temporary_weekly_report_file, force = TRUE)
saveWorkbook(wb, temporary_weekly_report_file, overwrite = TRUE)

if (
  !file.exists(temporary_weekly_report_file) ||
    is.na(file.info(temporary_weekly_report_file)$size) ||
    file.info(temporary_weekly_report_file)$size <= 0
) {
  stop("Temporary weekly report was not created correctly.", call. = FALSE)
}

if (file.exists(weekly_report_file) && !isTRUE(overwrite_same_day_reports)) {
  stop(paste0("Same-day weekly report exists and overwrite is disabled:\n", weekly_report_file), call. = FALSE)
}
if (file.exists(weekly_report_file)) unlink(weekly_report_file, force = TRUE)
if (!file.copy(temporary_weekly_report_file, weekly_report_file, overwrite = TRUE)) {
  stop(paste0("Weekly report could not be published:\n", weekly_report_file), call. = FALSE)
}
unlink(temporary_weekly_report_file, force = TRUE)

weekly_report_information <- file.info(weekly_report_file)
weekly_report_md5 <- unname(tools::md5sum(weekly_report_file))

failed_check_count <- checks[Status == "FAIL", .N]
review_check_count <- checks[Status == "REVIEW", .N]

weekly_report_metadata <- list(
  stage = "STAGE3",
  report_type = "WEEKLY",
  report_version = WEEKLY_REPORT_VERSION,
  report_execution_date = report_execution_date,
  fiscal_year = REPORT_FY,
  fiscal_week = REPORT_WEEK,
  reporting_period = period_label,
  report_through_date = WEEK_THROUGH,
  report_date_source = report_date_source,
  week_start = WEEK_START,
  week_through = WEEK_THROUGH,
  official_week_end = WEEK_END,
  official_week_complete = week_end_reached,
  validation_status = overall_status,
  report_status = report_status,
  decision_explanation = decision_explanation,
  required_action = required_action,
  business_conclusion = business_conclusion,
  raw_expected_store_days = raw_expected_store_days,
  raw_received_store_days = raw_received_store_days,
  raw_store_day_coverage_percent = raw_store_day_coverage_percent,
  final_expected_store_days = final_expected_store_days,
  final_received_store_days = final_received_store_days,
  final_store_day_coverage_percent = final_store_day_coverage_percent,
  predicted_share_percent = predicted_share_percent,
  actual_weekly_traffic = actual_weekly_traffic,
  predicted_weekly_traffic = predicted_weekly_traffic,
  other_final_traffic = other_final_traffic,
  total_final_weekly_traffic = total_final_weekly_traffic,
  unmapped_stores = unmapped_stores,
  failed_check_count = failed_check_count,
  review_check_count = review_check_count,
  report_file = weekly_report_file,
  report_size_bytes = weekly_report_information$size,
  report_md5 = weekly_report_md5,
  sheet_names = names(wb),
  created_at = Sys.time()
)
write_rds_safely(weekly_report_metadata, weekly_report_metadata_file)

expected_weekly_filename <- paste0("weekly_", report_execution_date_suffix, ".xlsx")
if (basename(weekly_report_file) != expected_weekly_filename) {
  stop(
    paste0(
      "Weekly report filename is incorrect. Expected ", expected_weekly_filename,
      " but received ", basename(weekly_report_file), "."
    ),
    call. = FALSE
  )
}

message("")
message("========================================")
message("WEEKLY BUSINESS REPORT CREATED")
message("========================================")
message("Report version: ", WEEKLY_REPORT_VERSION)
message("Report execution date: ", report_execution_date)
message("Fiscal period: FY", REPORT_FY, " Week ", REPORT_WEEK)
message("Reporting period: ", period_label)
message("Report period: ", WEEK_START, " through ", WEEK_THROUGH)
message("Official week end: ", WEEK_END)
message("Official week complete: ", week_end_reached)
message("Validation status: ", overall_status)
message("Business report status: ", report_status)
message("Raw counter coverage: ", format_percent_text(raw_store_day_coverage_percent))
message("Final output coverage: ", format_percent_text(final_store_day_coverage_percent))
message("Predicted share: ", format_percent_text(predicted_share_percent))
message("Actual weekly traffic: ", format_number_text(actual_weekly_traffic))
message("Predicted weekly traffic: ", format_number_text(predicted_weekly_traffic))
message("Other final traffic: ", format_number_text(other_final_traffic))
message("Final weekly traffic: ", format_number_text(total_final_weekly_traffic))
message("Unmapped stores: ", ifelse(length(unmapped_stores) == 0L, "NONE", paste(unmapped_stores, collapse = ", ")))
message("Failed checks: ", failed_check_count)
message("Review checks: ", review_check_count)
message("Workbook sheets: ", length(names(wb)))
message("Weekly report: ", weekly_report_file)
message("Report metadata: ", weekly_report_metadata_file)
message("Report MD5: ", weekly_report_md5)
message("Report bytes: ", weekly_report_information$size)
message("WEEKLY REPORT MODULE COMPLETE")
