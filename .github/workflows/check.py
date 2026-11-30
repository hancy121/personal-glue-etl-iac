# =============================================================================
# MODULE 12 REPORT
# YEAR-OVER-YEAR TRAFFIC VALIDATION REPORT
# STAGE 3 BUSINESS-READY VALIDATION FRAMEWORK
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(openxlsx)
})

YOY_REPORT_VERSION <- "YEAR_OVER_YEAR_REPORT_V10"
message("MODULE 12 YEAR-OVER-YEAR REPORT STARTED")
message("VERSION: ", YOY_REPORT_VERSION)

# =============================================================================
# CONFIGURATION
# =============================================================================

validation_code_dir <- Sys.getenv("STAGE3_VALIDATION_CODE_DIR", unset = getwd())
configuration_file <- Sys.getenv(
  "STAGE3_CONFIGURATION_FILE",
  unset = file.path(validation_code_dir, "00_packages_and_configuration_for_validations.R")
)
if (!file.exists(configuration_file)) {
  stop(paste0("Validation configuration file was not found:\n", configuration_file), call. = FALSE)
}
source(configuration_file, local = TRUE)

validation_dir <- Sys.getenv(
  "STAGE3_VALIDATION_WORK_DIR",
  unset = file.path(dirname(validation_code_dir), "work", "validation")
)
report_dir <- Sys.getenv(
  "STAGE3_COMBINED_REPORTS_DIR",
  unset = file.path(dirname(validation_code_dir), "output", "combined_reports")
)
validation_time_zone <- Sys.getenv("VALIDATION_TIME_ZONE", unset = "America/Chicago")
overwrite_reports <- tolower(trimws(
  Sys.getenv("VALIDATION_OVERWRITE_REPORTS", unset = "true")
)) %in% c("true", "1", "yes", "y")

dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)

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
}

safe_numeric <- function(value) {
  if (length(value) == 0L || is.na(value[[1L]])) return(NA_real_)
  suppressWarnings(as.numeric(value[[1L]]))
}

safe_integer <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return(NA_integer_)
  as.integer(round(value, 0))
}

format_integer <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Not available")
  format(round(value, 0), big.mark = ",", scientific = FALSE, trim = TRUE)
}

format_percent <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Not available")
  sprintf("%+.1f%%", value)
}

format_unsigned_percent <- function(value) {
  value <- safe_numeric(value)
  if (is.na(value) || !is.finite(value)) return("Not available")
  sprintf("%.1f%%", value)
}

clean_status <- function(value) {
  if (length(value) == 0L || is.na(value[[1L]]) || !nzchar(trimws(as.character(value[[1L]])))) {
    return("INSUFFICIENT DATA")
  }
  toupper(trimws(as.character(value[[1L]])))
}

get_report_date <- function() {
  configured_date <- trimws(Sys.getenv("VALIDATION_REPORT_EXECUTION_DATE", unset = ""))
  if (nzchar(configured_date)) {
    parsed <- suppressWarnings(as.Date(configured_date))
    if (!is.na(parsed)) return(parsed)
  }
  if (exists("report_execution_date", inherits = TRUE)) {
    parsed <- suppressWarnings(as.Date(report_execution_date))
    if (!is.na(parsed)) return(parsed)
  }
  as.Date(format(Sys.time(), tz = validation_time_zone, format = "%Y-%m-%d"))
}

# =============================================================================
# LOAD VALIDATION RESULT
# =============================================================================

result_file <- file.path(validation_dir, "year_over_year_validation_result.rds")
if (!file.exists(result_file)) {
  stop(paste0("Year-over-year validation result was not found:\n", result_file), call. = FALSE)
}
yoy_result <- readRDS(result_file)
if (!is.list(yoy_result)) stop("Year-over-year validation result is not a list.", call. = FALSE)

required_result_fields <- c(
  "prior_year", "current_year", "comparable_fiscal_weeks",
  "expected_comparison_days", "same_store_count", "minimum_coverage_percent",
  "maximum_pass_gap_points", "scope_note", "business_summary", "overall_status"
)
missing_result_fields <- setdiff(required_result_fields, names(yoy_result))
if (length(missing_result_fields) > 0L) {
  stop(
    paste0(
      "YoY validation result is missing field(s): ",
      paste(missing_result_fields, collapse = ", "),
      ". Run the matching year-over-year validation script first."
    ),
    call. = FALSE
  )
}

brand_summary <- as.data.table(yoy_result$business_summary)
prior_year <- as.integer(yoy_result$prior_year)
current_year <- as.integer(yoy_result$current_year)
comparable_fiscal_weeks <- yoy_result$comparable_fiscal_weeks
expected_comparison_days <- as.integer(yoy_result$expected_comparison_days)
same_store_count <- as.integer(yoy_result$same_store_count)
minimum_coverage_percent <- as.numeric(yoy_result$minimum_coverage_percent)
maximum_pass_gap_points <- as.numeric(yoy_result$maximum_pass_gap_points)
scope_note <- as.character(yoy_result$scope_note)
overall_status <- clean_status(yoy_result$overall_status)

required_brand_columns <- c(
  "Business Brand", "Prior Final Traffic", "Current Final Traffic",
  "Total Traffic Change", "Prior Actual Traffic", "Current Actual Traffic",
  "Actual Traffic Change", "Prior Predicted Traffic", "Current Predicted Traffic",
  "Number of Stores Participated",
  "Final Traffic YoY Percent", "Actual Traffic YoY Percent",
  "Final vs Actual Gap Points", "Direction Aligned", "Magnitude Within Threshold",
  "Comparable Stores", "Expected Store-Days", "Comparable Store-Days",
  "Coverage Percent", "Coverage Status", "Result", "Business Interpretation"
)
validate_columns(brand_summary, required_brand_columns, "YoY business summary")

brand_order <- c(
  "ALL BRANDS", "KAY", "ZALES", "JARED", "BANTER BY PIERCING PAGODA"
)
brand_summary <- brand_summary[`Business Brand` %in% brand_order]
brand_summary[, Brand_Order := match(`Business Brand`, brand_order)]
setorder(brand_summary, Brand_Order)
brand_summary[, Brand_Order := NULL]

all_brands <- brand_summary[`Business Brand` == "ALL BRANDS"]
if (nrow(all_brands) != 1L) stop("Exactly one ALL BRANDS row was expected.", call. = FALSE)

# =============================================================================
# REPORT DATE AND OUTPUT PATH
# =============================================================================

report_date <- get_report_date()
report_file <- file.path(report_dir, paste0("yoy_", format(report_date, "%m_%d_%Y"), ".xlsx"))
if (file.exists(report_file) && !overwrite_reports) {
  stop(paste0("YoY report exists and overwrite is disabled:\n", report_file), call. = FALSE)
}

# =============================================================================
# BUSINESS CONCLUSION AND TABLES
# =============================================================================

overall_final_yoy <- safe_numeric(all_brands$`Final Traffic YoY Percent`)
overall_actual_yoy <- safe_numeric(all_brands$`Actual Traffic YoY Percent`)
overall_direction <- as.character(all_brands$`Direction Aligned`[[1L]])
overall_magnitude <- as.character(all_brands$`Magnitude Within Threshold`[[1L]])
overall_coverage <- safe_numeric(all_brands$`Coverage Percent`)

exception_rows <- brand_summary[Result %in% c("REVIEW", "FAIL", "INSUFFICIENT DATA")]
exception_text <- if (nrow(exception_rows) == 0L) {
  "No brand-level exceptions"
} else {
  paste(
    paste0(exception_rows$`Business Brand`, " (", exception_rows$Result, ")"),
    collapse = "; "
  )
}

business_conclusion <- paste0(
  "Across the same-store group, final traffic changed ", format_percent(overall_final_yoy),
  " and observed counter traffic changed ", format_percent(overall_actual_yoy),
  ". The two traffic measures ",
  if (overall_direction == "Yes") "moved in the same direction. " else "did not move in the same direction. ",
  if (overall_magnitude == "Yes") {
    paste0("Their difference was within the allowed range of ", maximum_pass_gap_points, " percentage points. ")
  } else {
    paste0("Their difference was outside the allowed range of ", maximum_pass_gap_points, " percentage points. ")
  },
  "Lowest data coverage was ", format_unsigned_percent(overall_coverage), "."
)

required_action <- if (overall_status == "PASS") {
  "The year-over-year results met the configured validation checks and are ready for downstream Stage 3 reporting."
} else if (overall_status == "REVIEW") {
  paste0("Review the brands listed below before relying on the comparison. Brands requiring attention: ", exception_text, ".")
} else {
  paste0("Do not use the year-over-year results until the failed validation checks are resolved. Brands requiring attention: ", exception_text, ".")
}

executive_summary <- data.table(
  `Business Metric` = c(
    "Overall Validation Status", "Key Business Finding", "Recommended Action",
    "Fiscal-Year Comparison", "Comparison Period", "Stores Included in Comparison",
    "Minimum Data Coverage Required", "Previous Year Final Traffic", "Current Year Final Traffic",
    "Final Traffic Change (%)", "Previous Year Observed Traffic", "Current Year Observed Traffic",
    "Observed Traffic Change (%)", "Traffic Trends Consistent?",
    "Difference Within Allowed Range?", "Lowest Data Coverage (%)",
    "Brands Requiring Attention", "Downstream Usage", "Report Generation Date"
  ),
  Result = c(
    overall_status,
    business_conclusion,
    required_action,
    paste0("FY", prior_year, " versus FY", current_year),
    paste0(length(comparable_fiscal_weeks), " complete fiscal weeks / ", expected_comparison_days, " fiscal days"),
    paste0(format_integer(same_store_count), " stores"),
    paste0("At least ", minimum_coverage_percent, "% of expected store-days"),
    format_integer(all_brands$`Prior Final Traffic`),
    format_integer(all_brands$`Current Final Traffic`),
    format_percent(overall_final_yoy),
    format_integer(all_brands$`Prior Actual Traffic`),
    format_integer(all_brands$`Current Actual Traffic`),
    format_percent(overall_actual_yoy),
    overall_direction,
    overall_magnitude,
    format_unsigned_percent(overall_coverage),
    exception_text,
    scope_note,
    format(report_date, "%B %d, %Y")
  )
)

brand_comparison <- brand_summary[, .(
  Brand = `Business Brand`,
  `Previous Year Total Traffic` = `Prior Final Traffic`,
  `Current Year Total Traffic` = `Current Final Traffic`,
  `Total Traffic Change` = `Total Traffic Change`,
  `Previous Year Actual Traffic` = `Prior Actual Traffic`,
  `Current Year Actual Traffic` = `Current Actual Traffic`,
  `Actual Traffic Change` = `Actual Traffic Change`,
  `Previous Year Predicted Traffic` = `Prior Predicted Traffic`,
  `Current Year Predicted Traffic` = `Current Predicted Traffic`,
  `Predicted Traffic Difference` = `Predicted Traffic Change`,
  `Number of Stores Participated` = `Number of Stores Participated`
)]

executive_definitions <- data.table(
  `Business Metric` = c(
    "Previous Year Final Traffic", "Current Year Final Traffic", "Final Traffic Change (%)",
    "Previous Year Observed Traffic", "Current Year Observed Traffic", "Observed Traffic Change (%)",
    "Traffic Trends Consistent?", "Difference Within Allowed Range?",
    "Stores Included in Comparison", "Comparison Period", "Lowest Data Coverage (%)"
  ),
  `Business Meaning` = c(
    paste0("Published Stage 3 traffic for FY", prior_year, " from stores included in the same-store comparison."),
    paste0("Published Stage 3 traffic for FY", current_year, " from stores included in the same-store comparison."),
    "Percentage change in published final traffic from the previous fiscal year to the current fiscal year.",
    paste0("Observed physical-counter traffic for FY", prior_year, "."),
    paste0("Observed physical-counter traffic for FY", current_year, "."),
    "Percentage change in observed physical-counter traffic from the previous fiscal year to the current fiscal year.",
    "Yes means final traffic and observed counter traffic increased or decreased in the same direction.",
    paste0("Yes means the difference between the two year-over-year changes is no more than ", maximum_pass_gap_points, " percentage points."),
    "Stores present in both years and meeting the required daily coverage threshold.",
    "The identical complete fiscal weeks included in both years.",
    "The lowest comparable store-day coverage across the years and traffic measures."
  )
)

brand_definitions <- data.table(
  `Report Column` = c(
    "Brand", "Previous Year Total Traffic", "Current Year Total Traffic",
    "Total Traffic Change", "Previous Year Actual Traffic",
    "Current Year Actual Traffic", "Actual Traffic Change",
    "Previous Year Predicted Traffic", "Current Year Predicted Traffic",
    "Predicted Traffic Difference", "Number of Stores Participated"
  ),
  `Business Meaning` = c(
    "Business brand being compared.",
    paste0("Final published Stage 3 traffic for FY", prior_year, " across the eligible same-store cohort."),
    paste0("Final published Stage 3 traffic for FY", current_year, " across the same eligible stores."),
    "Absolute change in final published traffic: current year total minus previous year total. Positive means an increase; negative means a decrease.",
    paste0("Observed actual counter traffic for FY", prior_year, " on matched store-days with actual observations in both years."),
    paste0("Observed actual counter traffic for FY", current_year, " on those same matched store-days."),
    "Absolute change in observed actual traffic: current year actual minus previous year actual. Positive means an increase; negative means a decrease.",
    paste0("Model-filled Stage 3 traffic for FY", prior_year, " across the eligible same-store cohort and comparable fiscal weeks."),
    paste0("Model-filled Stage 3 traffic for FY", current_year, " across the same eligible stores and comparable fiscal weeks."),
    "Absolute difference in predicted-only traffic: current year predicted traffic minus previous year predicted traffic. Positive means an increase; negative means a decrease.",
    "Number of distinct stores in the same-store cohort that met the existing eligibility threshold in both fiscal years."
  )
)

# =============================================================================
# CREATE WORKBOOK AND STYLES
# =============================================================================

workbook <- createWorkbook(creator = "Stage 3 YoY Validation")
addWorksheet(workbook, "Executive Summary", gridLines = FALSE)
addWorksheet(workbook, "Brand Comparison", gridLines = FALSE)

title_style <- createStyle(
  fontSize = 16, fontColour = "#FFFFFF", fgFill = "#1F4E78",
  textDecoration = "bold", halign = "left", valign = "center"
)
section_style <- createStyle(
  fontSize = 12, fontColour = "#FFFFFF", fgFill = "#5B9BD5",
  textDecoration = "bold", halign = "left", valign = "center"
)
subtitle_style <- createStyle(
  fontSize = 11, fontColour = "#404040", textDecoration = "italic",
  wrapText = TRUE, valign = "center"
)
header_style <- createStyle(
  fontColour = "#FFFFFF", fgFill = "#4472C4", textDecoration = "bold",
  halign = "center", valign = "center", wrapText = TRUE,
  border = "TopBottomLeftRight", borderColour = "#D9E2F3"
)
metric_style <- createStyle(
  textDecoration = "bold", fgFill = "#D9EAF7", valign = "center",
  wrapText = TRUE, border = "TopBottomLeftRight", borderColour = "#D9E2F3"
)
value_style <- createStyle(
  valign = "center", wrapText = TRUE, border = "TopBottomLeftRight",
  borderColour = "#D9E2F3"
)
definition_style <- createStyle(
  fontSize = 10, fontColour = "#404040", fgFill = "#F2F2F2",
  wrapText = TRUE, valign = "top", border = "TopBottomLeftRight",
  borderColour = "#D9D9D9"
)
pass_style <- createStyle(
  fgFill = "#C6EFCE", fontColour = "#006100", textDecoration = "bold",
  halign = "center", valign = "center"
)
review_style <- createStyle(
  fgFill = "#FFEB9C", fontColour = "#9C6500", textDecoration = "bold",
  halign = "center", valign = "center"
)
fail_style <- createStyle(
  fgFill = "#FFC7CE", fontColour = "#9C0006", textDecoration = "bold",
  halign = "center", valign = "center"
)
insufficient_style <- createStyle(
  fgFill = "#D9E1F2", fontColour = "#1F1F1F", textDecoration = "bold",
  halign = "center", valign = "center"
)
aligned_style <- createStyle(
  fgFill = "#E2F0D9", fontColour = "#375623", textDecoration = "bold",
  halign = "center", valign = "center"
)
not_aligned_style <- createStyle(
  fgFill = "#F4CCCC", fontColour = "#9C0006", textDecoration = "bold",
  halign = "center", valign = "center"
)
integer_style <- createStyle(numFmt = "#,##0", halign = "right")
decimal_style <- createStyle(numFmt = "0.00;[Red]-0.00", halign = "right")

select_status_style <- function(status) {
  status <- clean_status(status)
  if (status == "PASS") return(pass_style)
  if (status == "REVIEW") return(review_style)
  if (status == "FAIL") return(fail_style)
  insufficient_style
}

write_section <- function(sheet, title, row, last_column) {
  writeData(workbook, sheet, title, startRow = row, startCol = 1L)
  mergeCells(workbook, sheet, cols = seq_len(last_column), rows = row)
  addStyle(workbook, sheet, section_style, rows = row, cols = seq_len(last_column), gridExpand = TRUE)
}

# =============================================================================
# WRITE EXECUTIVE SUMMARY
# =============================================================================

writeData(workbook, "Executive Summary", "Stage 3 Year-over-Year Traffic Validation", startRow = 1L, startCol = 1L)
mergeCells(workbook, "Executive Summary", cols = 1:2, rows = 1L)
addStyle(workbook, "Executive Summary", title_style, rows = 1L, cols = 1:2, gridExpand = TRUE)

writeData(
  workbook,
  "Executive Summary",
  "Same-store comparison using identical complete fiscal weeks. Final published traffic is compared with observed actual traffic for direction, magnitude, and coverage.",
  startRow = 3L,
  startCol = 1L
)
mergeCells(workbook, "Executive Summary", cols = 1:2, rows = 3L)
addStyle(workbook, "Executive Summary", subtitle_style, rows = 3L, cols = 1:2, gridExpand = TRUE)
setRowHeights(workbook, "Executive Summary", rows = 3L, heights = 42)

writeData(
  workbook,
  "Executive Summary",
  executive_summary,
  startRow = 5L,
  startCol = 1L,
  headerStyle = header_style,
  borders = "all"
)
summary_first_row <- 6L
summary_last_row <- 5L + nrow(executive_summary)
addStyle(workbook, "Executive Summary", metric_style, rows = summary_first_row:summary_last_row, cols = 1L, gridExpand = TRUE)
addStyle(workbook, "Executive Summary", value_style, rows = summary_first_row:summary_last_row, cols = 2L, gridExpand = TRUE)

result_row <- which(executive_summary$`Business Metric` == "Overall Validation Status") + 5L
addStyle(workbook, "Executive Summary", select_status_style(overall_status), rows = result_row, cols = 2L)

for (metric_name in c("Traffic Trends Consistent?", "Difference Within Allowed Range?")) {
  excel_row <- which(executive_summary$`Business Metric` == metric_name) + 5L
  cell_value <- executive_summary[`Business Metric` == metric_name, Result]
  addStyle(
    workbook,
    "Executive Summary",
    if (identical(cell_value, "Yes")) {
      aligned_style
    } else if (identical(cell_value, "No")) {
      not_aligned_style
    } else {
      insufficient_style
    },
    rows = excel_row,
    cols = 2L
  )
}

for (metric_name in c("Key Business Finding", "Recommended Action", "Downstream Usage", "Brands Requiring Attention")) {
  excel_row <- which(executive_summary$`Business Metric` == metric_name) + 5L
  setRowHeights(workbook, "Executive Summary", rows = excel_row, heights = 72)
}

definitions_start_row <- summary_last_row + 3L
write_section("Executive Summary", "How to Read This Sheet", definitions_start_row, 2L)
writeData(
  workbook,
  "Executive Summary",
  executive_definitions,
  startRow = definitions_start_row + 1L,
  startCol = 1L,
  headerStyle = header_style,
  borders = "all"
)
addStyle(
  workbook,
  "Executive Summary",
  definition_style,
  rows = (definitions_start_row + 2L):(definitions_start_row + 1L + nrow(executive_definitions)),
  cols = 1:2,
  gridExpand = TRUE
)
setColWidths(workbook, "Executive Summary", cols = 1L, widths = 42)
setColWidths(workbook, "Executive Summary", cols = 2L, widths = 100)
freezePane(workbook, "Executive Summary", firstActiveRow = 6L)

# =============================================================================
# WRITE BRAND COMPARISON
# =============================================================================

brand_columns <- ncol(brand_comparison)
writeData(workbook, "Brand Comparison", "Year-over-Year Brand Comparison", startRow = 1L, startCol = 1L)
mergeCells(workbook, "Brand Comparison", cols = seq_len(brand_columns), rows = 1L)
addStyle(workbook, "Brand Comparison", title_style, rows = 1L, cols = seq_len(brand_columns), gridExpand = TRUE)

writeData(
  workbook,
  "Brand Comparison",
  paste0(
    "One row per business brand. Traffic changes are absolute differences, not percentages. Store participation counts stores meeting the same-store eligibility criteria in both fiscal years."
  ),
  startRow = 3L,
  startCol = 1L
)
mergeCells(workbook, "Brand Comparison", cols = seq_len(brand_columns), rows = 3L)
addStyle(workbook, "Brand Comparison", subtitle_style, rows = 3L, cols = seq_len(brand_columns), gridExpand = TRUE)
setRowHeights(workbook, "Brand Comparison", rows = 3L, heights = 42)

writeData(
  workbook,
  "Brand Comparison",
  brand_comparison,
  startRow = 5L,
  startCol = 1L,
  headerStyle = header_style,
  borders = "all"
)
brand_first_row <- 6L
brand_last_row <- 5L + nrow(brand_comparison)
addStyle(workbook, "Brand Comparison", value_style, rows = brand_first_row:brand_last_row, cols = seq_len(brand_columns), gridExpand = TRUE)
addStyle(
  workbook,
  "Brand Comparison",
  integer_style,
  rows = brand_first_row:brand_last_row,
  cols = 2:10,
  gridExpand = TRUE,
  stack = TRUE
)

definitions_start_row <- brand_last_row + 3L
write_section("Brand Comparison", "How to Read This Sheet", definitions_start_row, brand_columns)
writeData(
  workbook,
  "Brand Comparison",
  brand_definitions,
  startRow = definitions_start_row + 1L,
  startCol = 1L,
  headerStyle = header_style,
  borders = "all"
)
addStyle(
  workbook,
  "Brand Comparison",
  definition_style,
  rows = (definitions_start_row + 2L):(definitions_start_row + 1L + nrow(brand_definitions)),
  cols = 1:2,
  gridExpand = TRUE
)

setColWidths(workbook, "Brand Comparison", cols = 1L, widths = 30)
setColWidths(workbook, "Brand Comparison", cols = 2:9, widths = 24)
setColWidths(workbook, "Brand Comparison", cols = 10L, widths = 22)
setRowHeights(workbook, "Brand Comparison", rows = brand_first_row:brand_last_row, heights = 48)
freezePane(workbook, "Brand Comparison", firstActiveRow = 6L, firstActiveCol = 2L)

pageSetup(workbook, "Executive Summary", orientation = "portrait", fitToWidth = 1L, fitToHeight = 0L)
pageSetup(workbook, "Brand Comparison", orientation = "landscape", fitToWidth = 1L, fitToHeight = 0L)

# =============================================================================
# SAVE WORKBOOK
# =============================================================================

if (file.exists(report_file) && overwrite_reports) unlink(report_file, force = TRUE)
saveWorkbook(workbook, report_file, overwrite = overwrite_reports)
if (!file.exists(report_file) || is.na(file.info(report_file)$size) || file.info(report_file)$size <= 0) {
  stop(paste0("YoY Excel report was not created correctly:\n", report_file), call. = FALSE)
}

# =============================================================================
# LOG SUMMARY
# =============================================================================

message("")
message("========================================")
message("YEAR-OVER-YEAR REPORT COMPLETE")
message("========================================")
message("Version: ", YOY_REPORT_VERSION)
message("Overall status: ", overall_status)
message("Comparison: FY", prior_year, " versus FY", current_year)
message("Comparable fiscal weeks: ", length(comparable_fiscal_weeks))
message("Same-store cohort: ", format(same_store_count, big.mark = ","))
message("Prior final traffic: ", format_integer(all_brands$`Prior Final Traffic`))
message("Current final traffic: ", format_integer(all_brands$`Current Final Traffic`))
message("Final traffic YoY: ", format_percent(overall_final_yoy))
message("Actual traffic YoY: ", format_percent(overall_actual_yoy))
message("Traffic trends consistent: ", overall_direction)
message("Difference within allowed range: ", overall_magnitude)
message("Primary exceptions: ", exception_text)
message("Report sheets: 2")
message("Report: ", report_file)
message("Report bytes: ", format(file.info(report_file)$size, big.mark = ","))
message("MODULE 12 YEAR-OVER-YEAR REPORT COMPLETE")
