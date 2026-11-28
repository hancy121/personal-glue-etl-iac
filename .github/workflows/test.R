# =============================================================================
# MONTHLY VALIDATION REPORT
# STAGE 3 VALIDATION PIPELINE
# AWS SAGEMAKER
# =============================================================================

options(warn = 1, stringsAsFactors = FALSE)

MONTHLY_REPORT_VERSION <- "MONTHLY_VALIDATION_REPORT_V8"

required_packages <- c("data.table", "openxlsx", "jsonlite")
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
  library(jsonlite)
})

# =============================================================================
# CONFIGURATION
# =============================================================================

configuration_file <- Sys.getenv(
  "STAGE3_CONFIGURATION_FILE",
  unset = "00_packages_and_configuration_for_validations.R"
)
if (!file.exists(configuration_file)) {
  stop(paste0("Configuration file was not found:\n", configuration_file), call. = FALSE)
}
source(configuration_file, local = TRUE)

message("")
message("========================================")
message("MONTHLY VALIDATION REPORT STARTED")
message("REPORT VERSION: ", MONTHLY_REPORT_VERSION)
message("========================================")

required_configuration_variables <- c(
  "validation_dir", "combined_reports_dir", "stage3_output_file",
  "monthly_report_file", "report_execution_date", "report_execution_date_suffix",
  "overwrite_same_day_reports"
)
missing_configuration_variables <- required_configuration_variables[
  !vapply(required_configuration_variables, exists, logical(1), inherits = TRUE)
]
if (length(missing_configuration_variables) > 0L) {
  stop(
    paste0("Missing configuration variable(s): ", paste(missing_configuration_variables, collapse = ", ")),
    call. = FALSE
  )
}

dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(combined_reports_dir, recursive = TRUE, showWarnings = FALSE)

FEATURE_DRIFT_RESULT_FILE <- file.path(validation_dir, "monthly_feature_drift_result.rds")
MODEL_ACCURACY_RESULT_FILE <- file.path(validation_dir, "monthly_model_accuracy_result.rds")
MONTHLY_REPORT_METADATA_FILE <- file.path(validation_dir, "monthly_report_metadata.rds")
MONTHLY_REPORT_STATUS_FILE <- file.path(validation_dir, "monthly_report_status.json")
TEMPORARY_MONTHLY_REPORT_FILE <- file.path(
  validation_dir,
  paste0("monthly_", report_execution_date_suffix, "_temporary.xlsx")
)

required_input_files <- c(
  stage3_output_file,
  FEATURE_DRIFT_RESULT_FILE,
  MODEL_ACCURACY_RESULT_FILE
)
if (any(!file.exists(required_input_files))) {
  stop(
    paste0("Required input file(s) are missing:\n", paste(required_input_files[!file.exists(required_input_files)], collapse = "\n")),
    call. = FALSE
  )
}

# =============================================================================
# HELPERS
# =============================================================================

safe_numeric <- function(x) {
  if (length(x) == 0L || is.na(x[[1L]])) return(NA_real_)
  suppressWarnings(as.numeric(x[[1L]]))
}

safe_character <- function(x, default = "Unavailable") {
  if (length(x) == 0L || is.na(x[[1L]]) || !nzchar(trimws(as.character(x[[1L]])))) return(default)
  as.character(x[[1L]])
}

format_number_text <- function(x) {
  x <- safe_numeric(x)
  if (is.na(x) || !is.finite(x)) return("Unavailable")
  format(round(x, 0), big.mark = ",", scientific = FALSE, trim = TRUE)
}

format_decimal_text <- function(x, digits = 2L) {
  x <- safe_numeric(x)
  if (is.na(x) || !is.finite(x)) return("Unavailable")
  format(round(x, digits), nsmall = digits, scientific = FALSE, trim = TRUE)
}

format_percent_text <- function(x) {
  x <- safe_numeric(x)
  if (is.na(x) || !is.finite(x)) return("Unavailable")
  paste0(format_decimal_text(x, 2L), "%")
}

format_date_text <- function(x) {
  x <- suppressWarnings(as.Date(as.character(x)))
  if (length(x) != 1L || is.na(x)) return("Unavailable")
  format(x, "%B %d, %Y")
}

standardize_date <- function(x, name = "date") {
  if (inherits(x, "IDate")) return(x)
  if (inherits(x, "Date")) return(as.IDate(x))
  raw <- trimws(as.character(x))
  raw[raw %in% c("", "NA", "N/A", "NULL", "null", "None", "NONE")] <- NA_character_
  parsed <- suppressWarnings(as.IDate(substr(raw, 1L, 10L), format = "%Y-%m-%d"))
  invalid <- unique(raw[!is.na(raw) & is.na(parsed)])
  if (length(invalid) > 0L) {
    stop(paste0("Invalid date value(s) in ", name, ": ", paste(head(invalid, 20L), collapse = ", ")), call. = FALSE)
  }
  parsed
}

normalize_status <- function(x) {
  x <- toupper(trimws(as.character(x)))
  if (length(x) == 0L || is.na(x[[1L]]) || !nzchar(x[[1L]])) return("REVIEW")
  x <- x[[1L]]
  if (x == "INSUFFICIENT DATA") return("REVIEW")
  if (!x %in% c("PASS", "REVIEW", "FAIL")) return("REVIEW")
  x
}

status_from_vector <- function(x) {
  x <- vapply(x, normalize_status, character(1))
  if (any(x == "FAIL")) return("FAIL")
  if (any(x == "REVIEW")) return("REVIEW")
  "PASS"
}

validate_columns <- function(data, columns, name) {
  missing <- setdiff(columns, names(data))
  if (length(missing) > 0L) {
    stop(paste0(name, " is missing column(s): ", paste(missing, collapse = ", ")), call. = FALSE)
  }
}

validate_result_fields <- function(result, fields, name) {
  if (!is.list(result)) stop(paste0(name, " is not a list."), call. = FALSE)
  missing <- setdiff(fields, names(result))
  if (length(missing) > 0L) {
    stop(paste0(name, " is missing field(s): ", paste(missing, collapse = ", ")), call. = FALSE)
  }
}

prepare_report_data <- function(data, empty_message = "No records were found.") {
  data <- copy(as.data.table(data))
  if (ncol(data) == 0L || nrow(data) == 0L) return(data.table(Message = empty_message))
  data
}

write_rds_safely <- function(object, path) {
  tmp <- paste0(path, ".tmp")
  if (file.exists(tmp)) unlink(tmp, force = TRUE)
  saveRDS(object, tmp, compress = TRUE)
  if (!file.exists(tmp) || is.na(file.info(tmp)$size) || file.info(tmp)$size <= 0) {
    stop(paste0("Failed to create temporary RDS:\n", tmp), call. = FALSE)
  }
  if (file.exists(path)) unlink(path, force = TRUE)
  if (!file.rename(tmp, path)) stop(paste0("Failed to publish RDS:\n", path), call. = FALSE)
}

write_json_safely <- function(object, path) {
  tmp <- paste0(path, ".tmp")
  if (file.exists(tmp)) unlink(tmp, force = TRUE)
  jsonlite::write_json(object, tmp, pretty = TRUE, auto_unbox = TRUE, na = "null")
  if (!file.exists(tmp) || is.na(file.info(tmp)$size) || file.info(tmp)$size <= 0) {
    stop(paste0("Failed to create temporary JSON:\n", tmp), call. = FALSE)
  }
  if (file.exists(path)) unlink(path, force = TRUE)
  if (!file.rename(tmp, path)) stop(paste0("Failed to publish JSON:\n", path), call. = FALSE)
}

# =============================================================================
# LOAD RESULTS
# =============================================================================

feature_result <- readRDS(FEATURE_DRIFT_RESULT_FILE)
accuracy_result <- readRDS(MODEL_ACCURACY_RESULT_FILE)
stage3 <- fread(stage3_output_file, showProgress = FALSE)

if (nrow(stage3) == 0L) stop("Stage 3 output contains no rows.", call. = FALSE)

validate_result_fields(
  feature_result,
  c("report_date", "report_date_source", "fiscal_year", "fiscal_month", "month_start", "month_through", "month_end", "feature_drift", "overall_status"),
  "Feature-drift result"
)
validate_result_fields(
  accuracy_result,
  c("report_date", "fiscal_year", "fiscal_month", "month_start", "month_through", "model_accuracy", "overall_status"),
  "Model-accuracy result"
)

REPORT_DATE <- as.IDate(as.character(feature_result$report_date))
REPORT_DATE_SOURCE <- safe_character(feature_result$report_date_source)
REPORT_FY <- as.integer(feature_result$fiscal_year)
REPORT_MONTH <- as.character(feature_result$fiscal_month)
MONTH_START <- as.IDate(as.character(feature_result$month_start))
MONTH_THROUGH <- as.IDate(as.character(feature_result$month_through))
MONTH_END <- as.IDate(as.character(feature_result$month_end))

# =============================================================================
# STANDARDIZE STAGE 3
# =============================================================================

validate_columns(
  stage3,
  c("ssc_store_number", "trans_date", "fiscal_year", "fiscal_month", "banner", "traffic_out", "complete_day_status"),
  "Stage 3 output"
)

stage3[, `:=`(
  ssc_store_number = trimws(as.character(ssc_store_number)),
  trans_date = standardize_date(trans_date, "stage3$trans_date"),
  fiscal_year = suppressWarnings(as.integer(fiscal_year)),
  fiscal_month = trimws(as.character(fiscal_month)),
  banner = toupper(trimws(as.character(banner))),
  traffic_out = suppressWarnings(as.numeric(traffic_out)),
  complete_day_status = tolower(trimws(as.character(complete_day_status)))
)]

brand_map <- c(
  "K" = "KAY", "KAY" = "KAY",
  "Z" = "ZALES", "ZALES" = "ZALES",
  "J" = "JARED", "JARED" = "JARED",
  "P" = "PAGODA", "PAGODA" = "PAGODA",
  "B" = "BANTER", "BANTER" = "BANTER"
)

stage3[, Brand := unname(brand_map[banner])]
stage3[is.na(Brand) & !is.na(banner) & banner != "", Brand := banner]
stage3[is.na(Brand) | Brand == "", Brand := paste0("UNMAPPED - ", ssc_store_number)]

stage3 <- stage3[
  !is.na(trans_date) & !is.na(fiscal_year) & !is.na(fiscal_month) & fiscal_month != "" &
    !is.na(ssc_store_number) & ssc_store_number != ""
]

month_data <- stage3[
  fiscal_year == REPORT_FY & fiscal_month == REPORT_MONTH &
    trans_date >= MONTH_START & trans_date <= MONTH_THROUGH
]
if (nrow(month_data) == 0L) stop("No Stage 3 rows were found for the reporting month.", call. = FALSE)

# =============================================================================
# MONTHLY TRAFFIC SUMMARY
# =============================================================================

summarize_traffic <- function(data) {
  predicted_flags <- data$complete_day_status %in% c("missing", "imputed", "predicted")
  actual_flags <- data$complete_day_status == "complete"
  zero_flags <- data$complete_day_status == "complete_zero"
  actual_traffic <- sum(data$traffic_out[actual_flags], na.rm = TRUE)
  predicted_traffic <- sum(data$traffic_out[predicted_flags], na.rm = TRUE)
  final_traffic <- sum(data$traffic_out, na.rm = TRUE)

  data.table(
    Stores = uniqueN(data$ssc_store_number),
    Store_Days = nrow(data),
    Actual_Rows = sum(actual_flags, na.rm = TRUE),
    Predicted_Rows = sum(predicted_flags, na.rm = TRUE),
    Complete_Zero_Rows = sum(zero_flags, na.rm = TRUE),
    Predicted_Share_Percent = round(100 * sum(predicted_flags, na.rm = TRUE) / nrow(data), 2),
    Actual_Traffic = round(actual_traffic, 0),
    Predicted_Traffic = round(predicted_traffic, 0),
    Total_Traffic = round(final_traffic, 0),
    Average_Traffic = round(mean(data$traffic_out[is.finite(data$traffic_out)], na.rm = TRUE), 1),
    Reconciliation_Gap = round(final_traffic - actual_traffic - predicted_traffic, 0)
  )
}

monthly_by_brand <- month_data[, summarize_traffic(.SD), by = Brand]
monthly_all <- summarize_traffic(month_data)
monthly_all[, Brand := "ALL BRANDS"]
setcolorder(monthly_all, c("Brand", setdiff(names(monthly_all), "Brand")))
monthly_summary <- rbindlist(list(monthly_all, monthly_by_brand), use.names = TRUE, fill = TRUE)

# Corporate-facing name. Source-system banner remains PAGODA.
monthly_summary[Brand == "PAGODA", Brand := "BANTER BY PIERCING PAGODA"]

# Keep expected BANTER visible even though no separately labeled population exists.
if (!"BANTER - NOT EVALUATED" %in% monthly_summary$Brand) {
  monthly_summary <- rbindlist(
    list(
      monthly_summary,
      data.table(
        Brand = "BANTER - NOT EVALUATED",
        Stores = NA_integer_,
        Store_Days = NA_integer_,
        Actual_Rows = NA_integer_,
        Predicted_Rows = 0L,
        Complete_Zero_Rows = NA_integer_,
        Predicted_Share_Percent = NA_real_,
        Actual_Traffic = NA_real_,
        Predicted_Traffic = 0,
        Total_Traffic = NA_real_,
        Average_Traffic = NA_real_,
        Reconciliation_Gap = NA_real_
      )
    ),
    use.names = TRUE,
    fill = TRUE
  )
}

monthly_summary[, Evaluation_Status := fifelse(
  Brand == "BANTER - NOT EVALUATED",
  "NOT EVALUATED",
  fifelse(grepl("^UNMAPPED - ", Brand), "REVIEW", "EVALUATED")
)]

monthly_summary[, Business_Note := fifelse(
  Brand == "BANTER - NOT EVALUATED",
  "No separately labeled BANTER stores were found in the Stage 3 source population.",
  fifelse(
    Brand == "BANTER BY PIERCING PAGODA",
    "The Stage 3 source identifies this population with the legacy PAGODA banner value.",
    fifelse(
      grepl("^UNMAPPED - ", Brand),
      "Store exists in Stage 3 but has no banner, channel, sub-channel, or layout mapping.",
      "Monthly traffic population was evaluated."
    )
  )
)]

brand_order <- c(
  "ALL BRANDS", "KAY", "ZALES", "JARED",
  "BANTER BY PIERCING PAGODA", "BANTER - NOT EVALUATED"
)
monthly_summary[, Brand_Order := match(Brand, brand_order)]
monthly_summary[is.na(Brand_Order), Brand_Order := length(brand_order) + 1L]
setorder(monthly_summary, Brand_Order, Brand)
monthly_summary[, Brand_Order := NULL]

# =============================================================================
# OTHER REPORT TABLES
# =============================================================================

feature_drift_report <- as.data.table(feature_result$feature_drift)
model_accuracy_report <- as.data.table(accuracy_result$model_accuracy)

# Keep business-facing feature-drift columns in a stable order.
feature_drift_columns <- c(
  "Brand",
  "Feature_Name",
  "Feature_Type",
  "Current_Month_Median",
  "Previous_Month_Median",
  "MoM_Change_Percent",
  "Last_Year_Current_Month_Median",
  "Last_Year_Previous_Month_Median",
  "Last_Year_Change_Percent",
  "Drift_Difference_Points",
  "Current_Finite_Rows",
  "Previous_Finite_Rows",
  "Last_Year_Current_Finite_Rows",
  "Last_Year_Previous_Finite_Rows",
  "Current_Missing_Percent",
  "Previous_Missing_Percent",
  "Last_Year_Current_Missing_Percent",
  "Last_Year_Previous_Missing_Percent"
)

missing_feature_columns <- setdiff(feature_drift_columns, names(feature_drift_report))
if (length(missing_feature_columns) > 0L) {
  stop(
    paste0(
      "Monthly feature-drift result is missing expected column(s): ",
      paste(missing_feature_columns, collapse = ", ")
    ),
    call. = FALSE
  )
}

feature_drift_report <- feature_drift_report[, ..feature_drift_columns]

# Business-facing label for the legacy PAGODA source population.
if ("Brand" %in% names(model_accuracy_report)) {
  model_accuracy_report[Brand == "PAGODA", Brand := "BANTER BY PIERCING PAGODA"]
}

missing_traffic_rows <- month_data[is.na(traffic_out) | !is.finite(traffic_out), .N]
negative_traffic_rows <- month_data[is.finite(traffic_out) & traffic_out < 0, .N]
duplicate_store_dates <- month_data[, .N, by = .(ssc_store_number, trans_date)][N > 1L, .N]
unknown_status_rows <- month_data[
  !complete_day_status %in% c("complete", "complete_zero", "missing", "imputed", "predicted"), .N
]
monthly_output_status <- if (
  any(c(missing_traffic_rows, negative_traffic_rows, duplicate_store_dates, unknown_status_rows) > 0L)
) "FAIL" else "PASS"

monthly_output_quality <- data.table(
  Fiscal_Year = REPORT_FY,
  Fiscal_Month = REPORT_MONTH,
  Month_Start = as.Date(MONTH_START),
  Month_Through = as.Date(MONTH_THROUGH),
  Official_Month_End = as.Date(MONTH_END),
  Final_Rows = nrow(month_data),
  Unique_Stores = uniqueN(month_data$ssc_store_number),
  Missing_Traffic_Rows = missing_traffic_rows,
  Negative_Traffic_Rows = negative_traffic_rows,
  Duplicate_Store_Dates = duplicate_store_dates,
  Unknown_Status_Rows = unknown_status_rows,
  Status = monthly_output_status
)

overall_model_accuracy_status <- normalize_status(accuracy_result$overall_status)
overall_monthly_status <- status_from_vector(c(
  monthly_output_status,
  overall_model_accuracy_status
))

all_model_accuracy <- model_accuracy_report[Brand == "ALL BRANDS"]

feature_summary_text <- paste0(
  nrow(feature_drift_report),
  " input features compared using median values; current month vs previous month and same comparison last year."
)

executive_summary <- data.table(
  Validation = c(
    "Overall Monthly Status", "Monthly Traffic Output", "Feature Drift",
    "Model Accuracy"
  ),
  Status = c(
    overall_monthly_status, monthly_output_status, "INFORMATIONAL",
    overall_model_accuracy_status
  ),
  Key_Result = c(
    paste0("Overall result across monthly output quality and model accuracy: ", overall_monthly_status),
    paste0(format_number_text(nrow(month_data)), " store-days; ", format_number_text(sum(month_data$traffic_out, na.rm = TRUE)), " total traffic"),
    feature_summary_text,
    if (nrow(all_model_accuracy) == 1L) paste0("WAPE ", format_percent_text(all_model_accuracy$WAPE_Percent[[1L]]), "; Bias ", format_percent_text(all_model_accuracy$Bias_Percent[[1L]])) else "Unavailable"
  ),
  Business_Meaning = c(
    paste0("Overall monthly monitoring result through ", format_date_text(MONTH_THROUGH), "."),
    "Checks published Stage 3 traffic values, classifications, and unique store-date rows.",
    "Compares median input-feature values month over month and against the equivalent monthly movement last year.",
    "Compares approved-model predictions with known observed traffic."
  ),
  Required_Action = c(
    if (overall_monthly_status == "PASS") "No action required." else "Review flagged output-quality or model-accuracy results.",
    if (monthly_output_status == "PASS") "No action required." else "Correct invalid, duplicate, or unknown-status rows.",
    "Use the feature-level changes to identify input variables with unusual movement.",
    if (overall_model_accuracy_status == "PASS") "No action required." else "Review brand-level WAPE, bias, and MAE."
  )
)

# =============================================================================
# DEFINITIONS
# =============================================================================

executive_definitions <- data.table(
  Field = c("Overall Monthly Status", "Monthly Traffic Output", "Feature Drift", "Model Accuracy", "PASS", "REVIEW", "FAIL"),
  Business_Definition = c(
    "Worst result across monthly output quality and model accuracy.",
    "Checks that published Stage 3 traffic is valid, classified, and unique by store-date.",
    "Compares median input-feature values month over month and against the equivalent monthly movement last year.",
    "Compares approved-model predictions with known observed traffic.",
    "Within approved validation thresholds.",
    "Requires business or model-owner review.",
    "Exceeded an approved failure threshold."
  )
)

traffic_definitions <- data.table(
  Field = c(
    "Brand", "Stores", "Store_Days", "Actual_Rows", "Predicted_Rows",
    "Complete_Zero_Rows", "Predicted_Share_Percent", "Actual_Traffic",
    "Predicted_Traffic", "Total_Traffic", "Average_Traffic",
    "Reconciliation_Gap", "Evaluation_Status", "BANTER BY PIERCING PAGODA",
    "BANTER - NOT EVALUATED", "UNMAPPED"
  ),
  Business_Definition = c(
    "Business banner or explicitly identified unmapped population.",
    "Unique stores represented in the reporting month.",
    "Store-date records evaluated.",
    "Store-days containing directly observed valid counter traffic.",
    "Store-days containing model-imputed traffic.",
    "Store-days confirmed as legitimate zero-traffic days.",
    "Predicted rows divided by all store-day rows.",
    "Traffic directly observed on valid completed counter days.",
    "Traffic estimated by the approved model for eligible missing days.",
    "Official Stage 3 traffic after retaining observed values and filling eligible missing values.",
    "Official final traffic divided by store-days.",
    "Final traffic minus observed traffic minus predicted traffic. Nonzero values require classification review.",
    "Evaluated, not evaluated, or review status for the population.",
    "Corporate-facing label for the source-system PAGODA population.",
    "No separately labeled BANTER source population was available. Population fields are unavailable; predicted rows and traffic are zero.",
    "Store exists in Stage 3 but lacks a banner or required business classification."
  )
)

feature_definitions <- data.table(
  Field = c(
    "Brand", "Feature_Name", "Feature_Type", "Current_Month_Median",
    "Previous_Month_Median", "MoM_Change_Percent",
    "Last_Year_Current_Month_Median", "Last_Year_Previous_Month_Median",
    "Last_Year_Change_Percent", "Drift_Difference_Points",
    "Current_Finite_Rows", "Previous_Finite_Rows",
    "Last_Year_Current_Finite_Rows", "Last_Year_Previous_Finite_Rows",
    "Current_Missing_Percent", "Previous_Missing_Percent",
    "Last_Year_Current_Missing_Percent", "Last_Year_Previous_Missing_Percent"
  ),
  Business_Definition = c(
    "Population included in the comparison; this implementation pools all brands.",
    "Input feature being monitored.",
    "Feature data type.",
    "Median feature value in the current reporting month.",
    "Median feature value in the previous fiscal month, using the same elapsed number of fiscal days.",
    "Percentage change in the median from the previous month to the current month.",
    "Median feature value in the equivalent current month last fiscal year.",
    "Median feature value in the equivalent previous month last fiscal year.",
    "Percentage change in the median across the same two fiscal months last year.",
    "Current month-over-month percentage change minus last year's month-over-month percentage change, in percentage points.",
    "Finite feature values used in the current month median.",
    "Finite feature values used in the previous month median.",
    "Finite feature values used in last year's current-month median.",
    "Finite feature values used in last year's previous-month median.",
    "Percentage of current-month feature values that are missing or non-finite.",
    "Percentage of previous-month feature values that are missing or non-finite.",
    "Percentage of last-year current-month feature values that are missing or non-finite.",
    "Percentage of last-year previous-month feature values that are missing or non-finite."
  )
)

accuracy_definitions <- data.table(
  Field = c("Stores_Tested", "Store_Days_Tested", "Actual_Traffic", "Predicted_Traffic", "MAE", "WAPE_Percent", "Bias_Percent", "Status"),
  Business_Definition = c(
    "Stores in matched actual-prediction pairs.", "Matched store-date pairs.",
    "Total observed traffic in test pairs.", "Total model prediction in test pairs.",
    "Average absolute prediction error in visits.", "Total absolute error as a percentage of actual traffic.",
    "Predicted minus actual traffic as a percentage of actual traffic; negative means underprediction.",
    "Accuracy result based on approved thresholds."
  )
)

quality_definitions <- data.table(
  Field = c("Final_Rows", "Unique_Stores", "Missing_Traffic_Rows", "Negative_Traffic_Rows", "Duplicate_Store_Dates", "Unknown_Status_Rows", "Status"),
  Business_Definition = c(
    "Stage 3 store-date rows in the reporting month.", "Unique stores represented.",
    "Rows with missing or non-finite final traffic.", "Rows with final traffic below zero.",
    "Repeated store-date combinations.", "Rows with unrecognized completion status.",
    "Output-quality result."
  )
)

# =============================================================================
# WORKBOOK
# =============================================================================

wb <- createWorkbook(creator = "Stage 3 Monthly Validation")

title_blue <- "#203864"
medium_blue <- "#D9E1F2"
light_blue <- "#D9EAF7"
dark_text <- "#333333"
white <- "#FFFFFF"
border_grey <- "#B7C9E2"

title_style <- createStyle(fontName = "Calibri", fontSize = 16, fontColour = white, fgFill = title_blue, textDecoration = "bold", halign = "left", valign = "center")
subtitle_style <- createStyle(fontName = "Calibri", fontSize = 11, fontColour = dark_text, fgFill = light_blue, halign = "left", valign = "center", wrapText = TRUE)
header_style <- createStyle(fontName = "Calibri", fontSize = 10, fontColour = dark_text, fgFill = medium_blue, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE, border = "Bottom", borderColour = border_grey)
body_style <- createStyle(fontName = "Calibri", fontSize = 10, fontColour = dark_text, valign = "top", wrapText = TRUE)
pass_style <- createStyle(fontColour = "#006100", fgFill = "#C6EFCE", textDecoration = "bold", halign = "center")
review_style <- createStyle(fontColour = "#9C6500", fgFill = "#FFEB9C", textDecoration = "bold", halign = "center")
fail_style <- createStyle(fontColour = "#9C0006", fgFill = "#FFC7CE", textDecoration = "bold", halign = "center")
insufficient_style <- createStyle(fontColour = "#595959", fgFill = "#D9E1F2", textDecoration = "bold", halign = "center")
integer_style <- createStyle(numFmt = "#,##0")
decimal_style <- createStyle(numFmt = "#,##0.00")
date_style <- createStyle(numFmt = "mmm d, yyyy")

add_report_sheet <- function(sheet_name, title, subtitle, data, definitions, widths = NULL) {
  data <- prepare_report_data(data)
  column_count <- max(1L, ncol(data))
  addWorksheet(wb, sheet_name, gridLines = FALSE)
  writeData(wb, sheet_name, title, startRow = 1L, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(column_count), rows = 1L)
  addStyle(wb, sheet_name, title_style, rows = 1L, cols = seq_len(column_count), gridExpand = TRUE)
  setRowHeights(wb, sheet_name, rows = 1L, heights = 28)
  writeData(wb, sheet_name, subtitle, startRow = 2L, startCol = 1L)
  mergeCells(wb, sheet_name, cols = seq_len(column_count), rows = 2L)
  addStyle(wb, sheet_name, subtitle_style, rows = 2L, cols = seq_len(column_count), gridExpand = TRUE)
  setRowHeights(wb, sheet_name, rows = 2L, heights = 38)
  writeDataTable(wb, sheet_name, data, startRow = 4L, startCol = 1L, tableStyle = "TableStyleLight9", withFilter = TRUE)
  addStyle(wb, sheet_name, header_style, rows = 4L, cols = seq_len(ncol(data)), gridExpand = TRUE)
  if (nrow(data) > 0L) addStyle(wb, sheet_name, body_style, rows = 5L:(4L + nrow(data)), cols = seq_len(ncol(data)), gridExpand = TRUE)
  if (!is.null(widths)) {
    setColWidths(wb, sheet_name, cols = seq_len(min(length(widths), ncol(data))), widths = widths[seq_len(min(length(widths), ncol(data)))])
  } else {
    setColWidths(wb, sheet_name, cols = seq_len(ncol(data)), widths = "auto")
  }
  definition_row <- 4L + nrow(data) + 3L
  writeData(wb, sheet_name, "How to Read This Sheet", startRow = definition_row, startCol = 1L)
  mergeCells(wb, sheet_name, cols = 1:2, rows = definition_row)
  addStyle(wb, sheet_name, title_style, rows = definition_row, cols = 1:2, gridExpand = TRUE)
  writeDataTable(wb, sheet_name, definitions, startRow = definition_row + 2L, startCol = 1L, tableStyle = "TableStyleLight9", withFilter = FALSE)
  addStyle(wb, sheet_name, body_style, rows = (definition_row + 3L):(definition_row + 2L + nrow(definitions)), cols = 1:2, gridExpand = TRUE)
  setColWidths(wb, sheet_name, cols = 1L, widths = max(34, ifelse(is.null(widths), 34, widths[[1L]])))
  setColWidths(wb, sheet_name, cols = 2L, widths = 88)
  freezePane(wb, sheet_name, firstActiveRow = 5L)
  invisible(data)
}

color_status <- function(sheet_name, data, status_columns = "Status") {
  styles <- list(PASS = pass_style, REVIEW = review_style, FAIL = fail_style, "INSUFFICIENT DATA" = insufficient_style, "LIMITED SAMPLE" = review_style, "NOT EVALUATED" = insufficient_style, EVALUATED = pass_style, SUFFICIENT = pass_style)
  for (column in intersect(status_columns, names(data))) {
    column_number <- match(column, names(data))
    values <- toupper(trimws(as.character(data[[column]])))
    for (name in names(styles)) {
      rows <- which(values == name)
      if (length(rows) > 0L) addStyle(wb, sheet_name, styles[[name]], rows = 4L + rows, cols = column_number, gridExpand = TRUE)
    }
  }
}

format_columns <- function(sheet_name, data, columns, style) {
  numbers <- match(columns, names(data))
  numbers <- numbers[!is.na(numbers)]
  if (length(numbers) > 0L && nrow(data) > 0L) addStyle(wb, sheet_name, style, rows = 5L:(4L + nrow(data)), cols = numbers, gridExpand = TRUE, stack = TRUE)
}

report_subtitle <- paste0(
  "Fiscal Year ", REPORT_FY, " | Fiscal Month ", REPORT_MONTH, " | ",
  format_date_text(MONTH_START), " through ", format_date_text(MONTH_THROUGH)
)

add_report_sheet("1 Executive Summary", "Stage 3 Monthly Validation Report", report_subtitle, executive_summary, executive_definitions, c(28, 15, 50, 66, 66))
color_status("1 Executive Summary", executive_summary, "Status")

add_report_sheet(
  "2 Monthly Traffic", "Monthly Traffic Summary",
  paste0(report_subtitle, " | Observed, imputed, and official final traffic by business population."),
  monthly_summary, traffic_definitions,
  c(30, 12, 14, 14, 16, 18, 20, 18, 20, 18, 18, 20, 20, 70)
)
color_status("2 Monthly Traffic", monthly_summary, "Evaluation_Status")
format_columns("2 Monthly Traffic", monthly_summary, c("Stores", "Store_Days", "Actual_Rows", "Predicted_Rows", "Complete_Zero_Rows", "Actual_Traffic", "Predicted_Traffic", "Total_Traffic", "Reconciliation_Gap"), integer_style)
format_columns("2 Monthly Traffic", monthly_summary, c("Predicted_Share_Percent", "Average_Traffic"), decimal_style)

feature_comparison_subtitle <- paste0(
  report_subtitle,
  " | Current: FY", REPORT_FY, " ", REPORT_MONTH,
  " vs FY", feature_result$previous_fiscal_year, " ", feature_result$previous_fiscal_month,
  " | Last year: FY", feature_result$last_year_current_fiscal_year, " ",
  feature_result$last_year_current_fiscal_month, " vs FY",
  feature_result$last_year_previous_fiscal_year, " ",
  feature_result$last_year_previous_fiscal_month,
  " | Median-based comparison using ", feature_result$elapsed_days_compared,
  " elapsed fiscal days per period. All brands pooled."
)
add_report_sheet(
  "3 Feature Drift",
  "Monthly Feature Drift",
  feature_comparison_subtitle,
  feature_drift_report,
  feature_definitions,
  c(28, 24, 16, 20, 20, 18, 24, 24, 18, 20, 16, 16, 22, 22, 18, 18, 24, 24)
)
format_columns(
  "3 Feature Drift",
  feature_drift_report,
  c(
    "Current_Month_Median", "Previous_Month_Median", "MoM_Change_Percent",
    "Last_Year_Current_Month_Median", "Last_Year_Previous_Month_Median",
    "Last_Year_Change_Percent", "Drift_Difference_Points",
    "Current_Missing_Percent", "Previous_Missing_Percent",
    "Last_Year_Current_Missing_Percent", "Last_Year_Previous_Missing_Percent"
  ),
  decimal_style
)
format_columns(
  "3 Feature Drift",
  feature_drift_report,
  c(
    "Current_Finite_Rows", "Previous_Finite_Rows",
    "Last_Year_Current_Finite_Rows", "Last_Year_Previous_Finite_Rows"
  ),
  integer_style
)

add_report_sheet("4 Model Accuracy", "Monthly Model Accuracy", report_subtitle, model_accuracy_report, accuracy_definitions)
color_status("4 Model Accuracy", model_accuracy_report, "Status")
format_columns("4 Model Accuracy", model_accuracy_report, c("Stores_Tested", "Store_Days_Tested", "Actual_Traffic", "Predicted_Traffic"), integer_style)
format_columns("4 Model Accuracy", model_accuracy_report, c("MAE", "WAPE_Percent", "Bias_Percent"), decimal_style)

add_report_sheet("5 Output Quality", "Monthly Output Quality", report_subtitle, monthly_output_quality, quality_definitions)
color_status("5 Output Quality", monthly_output_quality, "Status")
format_columns("5 Output Quality", monthly_output_quality, c("Month_Start", "Month_Through", "Official_Month_End"), date_style)
format_columns("5 Output Quality", monthly_output_quality, c("Final_Rows", "Unique_Stores", "Missing_Traffic_Rows", "Negative_Traffic_Rows", "Duplicate_Store_Dates", "Unknown_Status_Rows"), integer_style)

for (sheet_name in names(wb)) {
  pageSetup(wb, sheet = sheet_name, orientation = if (sheet_name == "1 Executive Summary") "portrait" else "landscape", fitToWidth = 1L, fitToHeight = 0L)
}

# =============================================================================
# SAVE OUTPUTS
# =============================================================================

if (file.exists(TEMPORARY_MONTHLY_REPORT_FILE)) unlink(TEMPORARY_MONTHLY_REPORT_FILE, force = TRUE)
saveWorkbook(wb, TEMPORARY_MONTHLY_REPORT_FILE, overwrite = TRUE)
if (!file.exists(TEMPORARY_MONTHLY_REPORT_FILE) || file.info(TEMPORARY_MONTHLY_REPORT_FILE)$size <= 0) {
  stop("Temporary monthly report was not created correctly.", call. = FALSE)
}
if (file.exists(monthly_report_file) && !isTRUE(overwrite_same_day_reports)) {
  stop(paste0("Same-day monthly report exists and overwrite is disabled:\n", monthly_report_file), call. = FALSE)
}
if (file.exists(monthly_report_file)) unlink(monthly_report_file, force = TRUE)
if (!file.copy(TEMPORARY_MONTHLY_REPORT_FILE, monthly_report_file, overwrite = TRUE)) {
  stop(paste0("Monthly report could not be published:\n", monthly_report_file), call. = FALSE)
}
unlink(TEMPORARY_MONTHLY_REPORT_FILE, force = TRUE)

report_info <- file.info(monthly_report_file)
report_md5 <- unname(tools::md5sum(monthly_report_file))

failed_validations <- executive_summary[Status == "FAIL" & Validation != "Overall Monthly Status", Validation]
review_validations <- executive_summary[Status == "REVIEW" & Validation != "Overall Monthly Status", Validation]

metadata <- list(
  stage = "STAGE3",
  report_type = "MONTHLY",
  report_version = MONTHLY_REPORT_VERSION,
  report_execution_date = report_execution_date,
  report_through_date = REPORT_DATE,
  report_date_source = REPORT_DATE_SOURCE,
  fiscal_year = REPORT_FY,
  fiscal_month = REPORT_MONTH,
  month_start = MONTH_START,
  month_through = MONTH_THROUGH,
  official_month_end = MONTH_END,
  overall_status = overall_monthly_status,
  validation_statuses = list(
    monthly_traffic_output = monthly_output_status,
    model_accuracy = overall_model_accuracy_status
  ),
  final_rows = nrow(month_data),
  unique_stores = uniqueN(month_data$ssc_store_number),
  total_final_traffic = sum(month_data$traffic_out, na.rm = TRUE),
  failed_validations = failed_validations,
  review_validations = review_validations,
  report_file = monthly_report_file,
  report_size_bytes = report_info$size,
  report_md5 = report_md5,
  sheet_names = names(wb),
  created_at = Sys.time()
)
write_rds_safely(metadata, MONTHLY_REPORT_METADATA_FILE)

payload <- list(
  stage = "STAGE3",
  report_type = "MONTHLY",
  report_version = MONTHLY_REPORT_VERSION,
  report_execution_date = as.character(report_execution_date),
  report_through_date = as.character(REPORT_DATE),
  report_date_source = REPORT_DATE_SOURCE,
  fiscal_year = REPORT_FY,
  fiscal_month = REPORT_MONTH,
  overall_status = overall_monthly_status,
  final_rows = nrow(month_data),
  unique_stores = uniqueN(month_data$ssc_store_number),
  total_final_traffic = round(sum(month_data$traffic_out, na.rm = TRUE), 0),
  failed_validations = failed_validations,
  review_validations = review_validations,
  report_filename = basename(monthly_report_file),
  report_size_bytes = report_info$size,
  report_md5 = report_md5,
  workbook_sheet_count = length(names(wb)),
  workbook_sheets = names(wb)
)
write_json_safely(payload, MONTHLY_REPORT_STATUS_FILE)

message("")
message("========================================")
message("MONTHLY VALIDATION REPORT CREATED")
message("========================================")
message("Report version: ", MONTHLY_REPORT_VERSION)
message("Fiscal period: FY", REPORT_FY, " ", REPORT_MONTH)
message("Report period: ", MONTH_START, " through ", MONTH_THROUGH)
message("Overall monthly status: ", overall_monthly_status)
message("Final Stage 3 rows: ", format_number_text(nrow(month_data)))
message("Unique stores: ", format_number_text(uniqueN(month_data$ssc_store_number)))
message("Monthly report: ", monthly_report_file)
message("Report metadata: ", MONTHLY_REPORT_METADATA_FILE)
message("Status JSON: ", MONTHLY_REPORT_STATUS_FILE)
message("Report MD5: ", report_md5)
message("MONTHLY REPORT MODULE COMPLETE")
