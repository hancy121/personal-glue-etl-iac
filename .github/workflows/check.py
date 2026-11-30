# =============================================================================
# MODULE 12
# YEAR-OVER-YEAR TRAFFIC VALIDATION
# STAGE 3 BUSINESS-READY VALIDATION FRAMEWORK
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
})

YOY_VALIDATION_VERSION <- "YEAR_OVER_YEAR_VALIDATION_V10"
message("MODULE 12 YEAR-OVER-YEAR VALIDATION STARTED")
message("VERSION: ", YOY_VALIDATION_VERSION)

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

input_dir <- Sys.getenv(
  "STAGE3_VALIDATION_INPUT_DIR",
  unset = file.path(dirname(validation_code_dir), "input")
)
validation_dir <- Sys.getenv(
  "STAGE3_VALIDATION_WORK_DIR",
  unset = file.path(dirname(validation_code_dir), "work", "validation")
)
dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)

stage3_file <- Sys.getenv(
  "YOY_STAGE3_FILE",
  unset = file.path(input_dir, "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv")
)
counter_locations_file <- Sys.getenv(
  "YOY_COUNTER_LOCATIONS_FILE",
  unset = file.path(input_dir, "traff_locs_tbl.rds")
)
prior_year <- as.integer(Sys.getenv("YOY_PRIOR_YEAR", unset = "2025"))
current_year <- as.integer(Sys.getenv("YOY_CURRENT_YEAR", unset = "2026"))
minimum_coverage_percent <- as.numeric(
  Sys.getenv("YOY_MINIMUM_COVERAGE_PERCENT", unset = "80")
)
pass_coverage_percent <- as.numeric(
  Sys.getenv("YOY_PASS_COVERAGE_PERCENT", unset = "90")
)
maximum_pass_gap_points <- as.numeric(
  Sys.getenv("YOY_MAXIMUM_PASS_GAP_POINTS", unset = "5")
)
flat_tolerance_percent <- as.numeric(
  Sys.getenv("YOY_FLAT_TOLERANCE_PERCENT", unset = "1")
)

if (!is.finite(minimum_coverage_percent) || minimum_coverage_percent <= 0 || minimum_coverage_percent > 100) {
  stop("YOY_MINIMUM_COVERAGE_PERCENT must be between 0 and 100.", call. = FALSE)
}
if (!is.finite(pass_coverage_percent) || pass_coverage_percent < minimum_coverage_percent || pass_coverage_percent > 100) {
  stop("YOY_PASS_COVERAGE_PERCENT must be between minimum coverage and 100.", call. = FALSE)
}
if (!is.finite(maximum_pass_gap_points) || maximum_pass_gap_points < 0) {
  stop("YOY_MAXIMUM_PASS_GAP_POINTS must be nonnegative.", call. = FALSE)
}

# =============================================================================
# HELPERS
# =============================================================================

standardize_brand <- function(values) {
  values <- toupper(trimws(as.character(values)))
  brand_map <- c(
    "K" = "KAY", "KAY" = "KAY",
    "Z" = "ZALES", "ZALES" = "ZALES",
    "J" = "JARED", "JARED" = "JARED",
    "P" = "PAGODA", "PAGODA" = "PAGODA",
    "B" = "BANTER", "BANTER" = "BANTER"
  )
  mapped <- unname(brand_map[values])
  fifelse(!is.na(mapped), mapped, values)
}

business_brand <- function(source_brand, store_number = NA_character_) {
  source_brand <- toupper(trimws(as.character(source_brand)))
  store_number <- trimws(as.character(store_number))
  fcase(
    source_brand %in% c("PAGODA", "BANTER"), "BANTER BY PIERCING PAGODA",
    is.na(source_brand) | source_brand == "", paste0("UNMAPPED - ", store_number),
    default = source_brand
  )
}

parse_fiscal_year <- function(values) {
  suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(values))))
}

safe_yoy <- function(prior_value, current_value) {
  if (
    is.na(prior_value) || is.na(current_value) ||
      !is.finite(prior_value) || !is.finite(current_value) || prior_value == 0
  ) return(NA_real_)
  100 * (current_value - prior_value) / abs(prior_value)
}

trend_direction <- function(value) {
  if (is.na(value) || !is.finite(value)) return(NA_character_)
  if (abs(value) <= flat_tolerance_percent) return("FLAT")
  if (value > 0) "UP" else "DOWN"
}

directions_align <- function(first_value, second_value) {
  first_direction <- trend_direction(first_value)
  second_direction <- trend_direction(second_value)
  if (is.na(first_direction) || is.na(second_direction)) return(NA)
  first_direction == second_direction || first_direction == "FLAT" || second_direction == "FLAT"
}

minimum_available <- function(values) {
  valid_values <- values[is.finite(values)]
  if (length(valid_values) == 0L) return(NA_real_)
  min(valid_values)
}

coverage_status <- function(value) {
  if (is.na(value) || !is.finite(value) || value < minimum_coverage_percent) {
    return("INSUFFICIENT DATA")
  }
  if (value < pass_coverage_percent) return("REVIEW")
  "PASS"
}

calculate_status <- function(final_yoy, actual_yoy, minimum_coverage) {
  coverage_result <- coverage_status(minimum_coverage)
  if (coverage_result == "INSUFFICIENT DATA") return("INSUFFICIENT DATA")
  if (!is.finite(final_yoy) || !is.finite(actual_yoy)) return("REVIEW")

  direction_aligned <- directions_align(final_yoy, actual_yoy)
  magnitude_gap <- abs(final_yoy - actual_yoy)

  if (!isTRUE(direction_aligned) && magnitude_gap > maximum_pass_gap_points) return("FAIL")
  if (coverage_result == "REVIEW") return("REVIEW")
  if (!isTRUE(direction_aligned)) return("REVIEW")
  if (magnitude_gap > maximum_pass_gap_points) return("REVIEW")
  "PASS"
}

create_interpretation <- function(
  business_brand, final_yoy, actual_yoy, gap_points,
  direction_aligned, magnitude_within_threshold,
  minimum_coverage, status
) {
  if (status == "INSUFFICIENT DATA") {
    return(paste0(
      business_brand,
      " did not meet the ", minimum_coverage_percent,
      "% minimum same-store coverage requirement."
    ))
  }
  if (!is.finite(final_yoy) || !is.finite(actual_yoy)) {
    return(paste0(business_brand, " does not have enough comparable traffic to calculate both YoY measures."))
  }

  direction_text <- if (isTRUE(direction_aligned)) {
    "Final and actual traffic moved in the same direction"
  } else {
    "Final and actual traffic moved in different directions"
  }
  magnitude_text <- if (isTRUE(magnitude_within_threshold)) {
    paste0("the ", round(gap_points, 1), "-point gap is within the approved threshold")
  } else {
    paste0("the ", round(gap_points, 1), "-point gap exceeds the ", maximum_pass_gap_points, "-point threshold")
  }
  coverage_text <- if (is.finite(minimum_coverage)) {
    paste0("Minimum coverage was ", round(minimum_coverage, 1), "%")
  } else {
    "Coverage was unavailable"
  }

  paste0(direction_text, "; ", magnitude_text, ". ", coverage_text, ".")
}

# =============================================================================
# LOAD AND STANDARDIZE STAGE 3
# =============================================================================

if (!file.exists(stage3_file)) {
  stop(paste0("Stage 3 final output was not found:\n", stage3_file), call. = FALSE)
}
message("Reading Stage 3 final output: ", stage3_file)
stage3 <- fread(stage3_file, showProgress = FALSE)

required_columns <- c(
  "ssc_store_number", "trans_date", "fiscal_year", "fiscal_week",
  "fiscal_day", "banner", "traffic_out", "complete_day_status"
)
missing_columns <- setdiff(required_columns, names(stage3))
if (length(missing_columns) > 0L) {
  stop(
    paste0("Stage 3 output is missing required column(s): ", paste(missing_columns, collapse = ", ")),
    call. = FALSE
  )
}

stage3[, `:=`(
  ssc_store_number = trimws(as.character(ssc_store_number)),
  trans_date = as.IDate(substr(as.character(trans_date), 1L, 10L)),
  Comparison_Year = parse_fiscal_year(fiscal_year),
  fiscal_week = suppressWarnings(as.integer(fiscal_week)),
  fiscal_day = suppressWarnings(as.integer(fiscal_day)),
  Source_Brand = standardize_brand(banner),
  traffic_out = suppressWarnings(as.numeric(traffic_out)),
  complete_day_status = tolower(trimws(as.character(complete_day_status)))
)]
stage3[, Business_Brand := business_brand(Source_Brand, ssc_store_number)]
stage3[, Mapping_Status := fifelse(grepl("^UNMAPPED - ", Business_Brand), "UNMAPPED", "MAPPED")]

available_fiscal_years <- sort(unique(stage3$Comparison_Year[!is.na(stage3$Comparison_Year)]))
message("Available fiscal years: ", paste(available_fiscal_years, collapse = ", "))
if (!prior_year %in% available_fiscal_years || !current_year %in% available_fiscal_years) {
  stop(
    paste0(
      "Requested fiscal years were not both found. Requested: ", prior_year,
      " and ", current_year, ". Available: ", paste(available_fiscal_years, collapse = ", ")
    ),
    call. = FALSE
  )
}

stage3 <- stage3[
  Comparison_Year %in% c(prior_year, current_year) &
    !is.na(ssc_store_number) & ssc_store_number != "" &
    !is.na(trans_date) & !is.na(fiscal_week) & !is.na(fiscal_day) &
    !is.na(Business_Brand) & Business_Brand != "" &
    is.finite(traffic_out) & traffic_out >= 0
]
if (nrow(stage3) == 0L) stop("No usable rows remain for the requested fiscal years.", call. = FALSE)

# Location master supplies the source population and mapping when Stage 3 banner is blank.
counter_store_numbers <- character()
if (file.exists(counter_locations_file)) {
  counter_locations <- as.data.table(readRDS(counter_locations_file))
  if ("ssc_store_number" %in% names(counter_locations)) {
    counter_locations[, ssc_store_number := trimws(as.character(ssc_store_number))]
    if ("banner" %in% names(counter_locations)) {
      counter_locations[, Location_Source_Brand := standardize_brand(banner)]
      counter_locations[, Location_Business_Brand := business_brand(Location_Source_Brand, ssc_store_number)]
      stage3[
        counter_locations[, .(ssc_store_number, Location_Source_Brand, Location_Business_Brand)],
        on = "ssc_store_number",
        `:=`(
          Source_Brand = fifelse(
            !is.na(i.Location_Source_Brand) & i.Location_Source_Brand != "",
            i.Location_Source_Brand,
            Source_Brand
          ),
          Business_Brand = fifelse(
            !is.na(i.Location_Business_Brand) & i.Location_Business_Brand != "",
            i.Location_Business_Brand,
            Business_Brand
          )
        )
      ]
      stage3[, Mapping_Status := fifelse(grepl("^UNMAPPED - ", Business_Brand), "UNMAPPED", "MAPPED")]
    }
    counter_store_numbers <- unique(counter_locations$ssc_store_number)
    counter_store_numbers <- counter_store_numbers[!is.na(counter_store_numbers) & counter_store_numbers != ""]
  }
}

stage3[, Population_Type := fifelse(
  ssc_store_number %in% counter_store_numbers,
  "COUNTER",
  "NON_COUNTER"
)]
stage3[, Is_Actual := complete_day_status %in% c("complete", "complete_zero")]
# In the filtered Stage 3 final output, non-actual rows represent model-filled traffic.
stage3[, Is_Predicted := !Is_Actual]

# Stage 3 currently represents the counter-store scope. The report records this once
# rather than producing repeated Not Available columns by brand.
stage4_scope_note <- paste0(
  "This validation covers the Stage 3 counter-store population. ",
  "Non-counter traffic will be included when Stage 4 is available."
)

# =============================================================================
# COMPLETE IDENTICAL FISCAL WEEKS
# =============================================================================

week_completeness <- stage3[, .(
  Fiscal_Days = uniqueN(fiscal_day),
  Start_Date = min(trans_date),
  End_Date = max(trans_date),
  Stores = uniqueN(ssc_store_number),
  Rows = .N
), by = .(Comparison_Year, fiscal_week)]

complete_weeks <- week_completeness[Fiscal_Days == 7L]
prior_complete_weeks <- unique(complete_weeks[Comparison_Year == prior_year, fiscal_week])
current_complete_weeks <- unique(complete_weeks[Comparison_Year == current_year, fiscal_week])
comparable_weeks <- sort(intersect(prior_complete_weeks, current_complete_weeks))
if (length(comparable_weeks) == 0L) {
  stop(
    paste0("No identical complete fiscal weeks were found for FY", prior_year, " and FY", current_year, "."),
    call. = FALSE
  )
}

comparison_data <- stage3[fiscal_week %in% comparable_weeks]
comparison_data[, Comparison_Day := paste(fiscal_week, fiscal_day, sep = "-")]
prior_comparison_days <- uniqueN(comparison_data[Comparison_Year == prior_year, Comparison_Day])
current_comparison_days <- uniqueN(comparison_data[Comparison_Year == current_year, Comparison_Day])
expected_comparison_days <- min(prior_comparison_days, current_comparison_days)
if (expected_comparison_days != length(comparable_weeks) * 7L) {
  stop("Comparable fiscal days do not equal seven days per comparable week.", call. = FALSE)
}

# =============================================================================
# SAME-STORE COHORT
# =============================================================================

store_year_coverage <- comparison_data[, .(
  Available_Days = uniqueN(Comparison_Day),
  Final_Traffic = sum(traffic_out, na.rm = TRUE)
), by = .(
  ssc_store_number,
  Source_Brand,
  Business_Brand,
  Mapping_Status,
  Population_Type,
  Comparison_Year
)]
store_year_coverage[, Coverage_Percent := 100 * Available_Days / expected_comparison_days]

prior_eligible <- store_year_coverage[
  Comparison_Year == prior_year & Coverage_Percent >= minimum_coverage_percent,
  .(
    ssc_store_number,
    Business_Brand,
    Prior_Source_Brand = Source_Brand,
    Prior_Population_Type = Population_Type,
    Prior_Coverage = Coverage_Percent
  )
]
current_eligible <- store_year_coverage[
  Comparison_Year == current_year & Coverage_Percent >= minimum_coverage_percent,
  .(
    ssc_store_number,
    Business_Brand,
    Current_Source_Brand = Source_Brand,
    Current_Population_Type = Population_Type,
    Current_Coverage = Coverage_Percent
  )
]

same_store_cohort <- merge(
  prior_eligible,
  current_eligible,
  by = c("ssc_store_number", "Business_Brand")
)
same_store_cohort[, Stable_Population := Prior_Population_Type == Current_Population_Type]
same_store_cohort <- same_store_cohort[Stable_Population == TRUE]
if (nrow(same_store_cohort) == 0L) {
  stop(
    paste0("No same-store cohort passed the ", minimum_coverage_percent, "% coverage requirement."),
    call. = FALSE
  )
}

comparison_data <- merge(
  comparison_data,
  same_store_cohort[, .(
    ssc_store_number,
    Business_Brand,
    Stable_Population_Type = Prior_Population_Type,
    Prior_Coverage,
    Current_Coverage
  )],
  by = c("ssc_store_number", "Business_Brand")
)

# Stage 3 should contain one row per store per fiscal day. Duplicates would
# inflate both final traffic and matched actual traffic, so fail explicitly.
duplicate_comparison_days <- comparison_data[
  ,
  .N,
  by = .(ssc_store_number, Comparison_Year, Comparison_Day)
][N > 1L]

if (nrow(duplicate_comparison_days) > 0L) {
  stop(
    paste0(
      "Duplicate store/fiscal-day rows were found in the YoY comparison data. ",
      "Resolve these duplicates before calculating traffic totals. Duplicate keys: ",
      nrow(duplicate_comparison_days),
      "."
    ),
    call. = FALSE
  )
}

# =============================================================================
# BUSINESS POPULATION SUMMARIES
# =============================================================================

summarize_population <- function(data, actual_only = FALSE) {
  selected_data <- copy(data)
  if (actual_only) selected_data <- selected_data[Is_Actual == TRUE]

  if (nrow(selected_data) == 0L) {
    return(data.table(
      Business_Brand = character(),
      Comparison_Year = integer(),
      Traffic = numeric(),
      Stores = integer(),
      Store_Days = integer(),
      Coverage_Percent = numeric()
    ))
  }

  brand_summary <- selected_data[, .(
    Traffic = sum(traffic_out, na.rm = TRUE),
    Stores = uniqueN(ssc_store_number),
    Store_Days = uniqueN(paste(ssc_store_number, Comparison_Day, sep = "|"))
  ), by = .(Business_Brand, Comparison_Year)]

  overall_summary <- selected_data[, .(
    Traffic = sum(traffic_out, na.rm = TRUE),
    Stores = uniqueN(ssc_store_number),
    Store_Days = uniqueN(paste(ssc_store_number, Comparison_Day, sep = "|"))
  ), by = Comparison_Year]
  overall_summary[, Business_Brand := "ALL BRANDS"]

  result <- rbindlist(list(overall_summary, brand_summary), use.names = TRUE, fill = TRUE)
  result[, Coverage_Percent := fifelse(
    Stores > 0L,
    100 * Store_Days / (Stores * expected_comparison_days),
    NA_real_
  )]
  result
}

final_summary <- summarize_population(comparison_data, actual_only = FALSE)

# Actual traffic must be compared on identical store-days in both years.
# Otherwise, a change in the number of observed (non-imputed) days can be
# mistaken for a change in actual traffic.
actual_day_pairs <- comparison_data[
  Is_Actual == TRUE,
  .(
    Prior_Actual_Rows = sum(Comparison_Year == prior_year),
    Current_Actual_Rows = sum(Comparison_Year == current_year),
    Prior_Actual_Traffic = sum(traffic_out[Comparison_Year == prior_year], na.rm = TRUE),
    Current_Actual_Traffic = sum(traffic_out[Comparison_Year == current_year], na.rm = TRUE)
  ),
  by = .(ssc_store_number, Business_Brand, Comparison_Day)
][Prior_Actual_Rows > 0L & Current_Actual_Rows > 0L]

actual_brand_summary <- actual_day_pairs[, .(
  Actual_Prior_Traffic = sum(Prior_Actual_Traffic, na.rm = TRUE),
  Actual_Current_Traffic = sum(Current_Actual_Traffic, na.rm = TRUE),
  Actual_Comparable_Stores = uniqueN(ssc_store_number),
  Actual_Comparable_Store_Days = .N
), by = Business_Brand]

actual_expected_stores <- same_store_cohort[, .(
  Actual_Expected_Stores = .N
), by = Business_Brand]

actual_summary <- merge(
  actual_expected_stores,
  actual_brand_summary,
  by = "Business_Brand",
  all.x = TRUE
)

actual_summary[is.na(Actual_Prior_Traffic), `:=`(
  Actual_Prior_Traffic = 0,
  Actual_Current_Traffic = 0,
  Actual_Comparable_Stores = 0L,
  Actual_Comparable_Store_Days = 0L
)]

actual_summary[, Actual_Minimum_Coverage := fifelse(
  Actual_Expected_Stores > 0L,
  100 * Actual_Comparable_Store_Days /
    (Actual_Expected_Stores * expected_comparison_days),
  NA_real_
)]

actual_all_brands <- data.table(
  Business_Brand = "ALL BRANDS",
  Actual_Expected_Stores = nrow(same_store_cohort),
  Actual_Prior_Traffic = sum(actual_summary$Actual_Prior_Traffic, na.rm = TRUE),
  Actual_Current_Traffic = sum(actual_summary$Actual_Current_Traffic, na.rm = TRUE),
  Actual_Comparable_Stores = uniqueN(actual_day_pairs$ssc_store_number),
  Actual_Comparable_Store_Days = nrow(actual_day_pairs)
)
actual_all_brands[, Actual_Minimum_Coverage := fifelse(
  Actual_Expected_Stores > 0L,
  100 * Actual_Comparable_Store_Days /
    (Actual_Expected_Stores * expected_comparison_days),
  NA_real_
)]

actual_summary <- rbindlist(
  list(actual_all_brands, actual_summary),
  use.names = TRUE,
  fill = TRUE
)
actual_summary[, Actual_YoY_Percent := mapply(
  safe_yoy,
  Actual_Prior_Traffic,
  Actual_Current_Traffic
)]

# Predicted traffic is summarized by fiscal year across the same eligible
# same-store cohort and identical comparable fiscal weeks.
predicted_summary <- comparison_data[Is_Predicted == TRUE, .(
  Predicted_Traffic = sum(traffic_out, na.rm = TRUE)
), by = .(Business_Brand, Comparison_Year)]

predicted_all_brands <- comparison_data[Is_Predicted == TRUE, .(
  Predicted_Traffic = sum(traffic_out, na.rm = TRUE)
), by = Comparison_Year]
predicted_all_brands[, Business_Brand := "ALL BRANDS"]
predicted_summary <- rbindlist(
  list(predicted_all_brands, predicted_summary),
  use.names = TRUE,
  fill = TRUE
)

predicted_prior <- predicted_summary[Comparison_Year == prior_year, .(
  Business_Brand,
  Predicted_Prior_Traffic = Predicted_Traffic
)]
predicted_current <- predicted_summary[Comparison_Year == current_year, .(
  Business_Brand,
  Predicted_Current_Traffic = Predicted_Traffic
)]
predicted_metric <- merge(
  predicted_prior,
  predicted_current,
  by = "Business_Brand",
  all = TRUE
)
predicted_metric[is.na(Predicted_Prior_Traffic), Predicted_Prior_Traffic := 0]
predicted_metric[is.na(Predicted_Current_Traffic), Predicted_Current_Traffic := 0]

create_yoy_metric <- function(summary_data, prefix) {
  prior_data <- summary_data[
    Comparison_Year == prior_year,
    .(
      Business_Brand,
      Prior_Traffic = Traffic,
      Prior_Stores = Stores,
      Prior_Store_Days = Store_Days,
      Prior_Coverage = Coverage_Percent
    )
  ]
  current_data <- summary_data[
    Comparison_Year == current_year,
    .(
      Business_Brand,
      Current_Traffic = Traffic,
      Current_Stores = Stores,
      Current_Store_Days = Store_Days,
      Current_Coverage = Coverage_Percent
    )
  ]
  result <- merge(prior_data, current_data, by = "Business_Brand", all = TRUE)
  result[, YoY_Percent := mapply(safe_yoy, Prior_Traffic, Current_Traffic)]
  result[, Minimum_Coverage := mapply(
    function(x, y) minimum_available(c(x, y)),
    Prior_Coverage,
    Current_Coverage
  )]
  setnames(
    result,
    setdiff(names(result), "Business_Brand"),
    paste0(prefix, "_", setdiff(names(result), "Business_Brand"))
  )
  result
}

final_metric <- create_yoy_metric(final_summary, "Final")
actual_metric <- actual_summary[, .(
  Business_Brand,
  Actual_Prior_Traffic,
  Actual_Current_Traffic,
  Actual_YoY_Percent,
  Actual_Minimum_Coverage,
  Actual_Comparable_Stores,
  Actual_Comparable_Store_Days
)]
yoy_summary <- merge(final_metric, actual_metric, by = "Business_Brand", all = TRUE)
yoy_summary <- merge(yoy_summary, predicted_metric, by = "Business_Brand", all = TRUE)

required_metric_columns <- c(
  "Final_Prior_Traffic", "Final_Current_Traffic", "Final_YoY_Percent",
  "Final_Prior_Stores", "Final_Current_Stores", "Final_Prior_Store_Days",
  "Final_Current_Store_Days", "Final_Prior_Coverage", "Final_Current_Coverage",
  "Final_Minimum_Coverage", "Actual_Prior_Traffic", "Actual_Current_Traffic",
  "Actual_YoY_Percent", "Actual_Minimum_Coverage",
  "Actual_Comparable_Stores", "Actual_Comparable_Store_Days",
  "Predicted_Prior_Traffic", "Predicted_Current_Traffic"
)
for (column_name in required_metric_columns) {
  if (!column_name %in% names(yoy_summary)) yoy_summary[, (column_name) := NA_real_]
}

yoy_summary[, Final_Actual_Gap_Points := abs(Final_YoY_Percent - Actual_YoY_Percent)]
yoy_summary[, Direction_Aligned := mapply(
  directions_align,
  Final_YoY_Percent,
  Actual_YoY_Percent
)]
yoy_summary[, Magnitude_Within_Threshold := is.finite(Final_Actual_Gap_Points) &
  Final_Actual_Gap_Points <= maximum_pass_gap_points]
yoy_summary[, Minimum_Coverage_Percent := apply(
  .SD,
  1L,
  minimum_available
), .SDcols = c("Final_Minimum_Coverage", "Actual_Minimum_Coverage")]
yoy_summary[, Coverage_Status := vapply(
  Minimum_Coverage_Percent,
  coverage_status,
  character(1)
)]
yoy_summary[, Result := mapply(
  calculate_status,
  Final_YoY_Percent,
  Actual_YoY_Percent,
  Minimum_Coverage_Percent
)]
yoy_summary[, Business_Interpretation := mapply(
  create_interpretation,
  Business_Brand,
  Final_YoY_Percent,
  Actual_YoY_Percent,
  Final_Actual_Gap_Points,
  Direction_Aligned,
  Magnitude_Within_Threshold,
  Minimum_Coverage_Percent,
  Result
)]

brand_order <- c(
  "ALL BRANDS", "KAY", "ZALES", "JARED", "BANTER BY PIERCING PAGODA"
)
yoy_summary[, Brand_Order := match(Business_Brand, brand_order)]
yoy_summary[is.na(Brand_Order), Brand_Order := length(brand_order) + 1L]
setorder(yoy_summary, Brand_Order, Business_Brand)
yoy_summary[, Brand_Order := NULL]

# =============================================================================
# BUSINESS SUMMARY WITH UNDERSTANDABLE COLUMN NAMES
# =============================================================================

business_summary <- yoy_summary[, .(
  `Business Brand` = Business_Brand,
  `Prior Final Traffic` = round(Final_Prior_Traffic, 0),
  `Current Final Traffic` = round(Final_Current_Traffic, 0),
  `Total Traffic Change` = round(Final_Current_Traffic - Final_Prior_Traffic, 0),
  `Final Traffic YoY Percent` = round(Final_YoY_Percent, 2),
  `Prior Actual Traffic` = round(Actual_Prior_Traffic, 0),
  `Current Actual Traffic` = round(Actual_Current_Traffic, 0),
  `Actual Traffic Change` = round(Actual_Current_Traffic - Actual_Prior_Traffic, 0),
  `Prior Predicted Traffic` = round(Predicted_Prior_Traffic, 0),
  `Current Predicted Traffic` = round(Predicted_Current_Traffic, 0),
  `Predicted Traffic Change` = round(Predicted_Current_Traffic - Predicted_Prior_Traffic, 0),
  `Actual Traffic YoY Percent` = round(Actual_YoY_Percent, 2),
  `Final vs Actual Gap Points` = round(Final_Actual_Gap_Points, 2),
  `Direction Aligned` = fifelse(
    is.na(Direction_Aligned),
    "Unavailable",
    fifelse(Direction_Aligned, "Yes", "No")
  ),
  `Magnitude Within Threshold` = fifelse(
    is.na(Magnitude_Within_Threshold),
    "Unavailable",
    fifelse(Magnitude_Within_Threshold, "Yes", "No")
  ),
  `Comparable Stores` = as.integer(Final_Current_Stores),
  `Number of Stores Participated` = as.integer(Final_Current_Stores),
  `Expected Store-Days` = as.integer(Final_Current_Stores * expected_comparison_days),
  `Comparable Store-Days` = as.integer(Final_Current_Store_Days),
  `Coverage Percent` = round(Minimum_Coverage_Percent, 2),
  `Coverage Status` = Coverage_Status,
  Result,
  `Business Interpretation` = Business_Interpretation
)]

# =============================================================================
# COVERAGE AUDIT AND EXCEPTIONS
# =============================================================================

coverage_audit <- merge(
  store_year_coverage,
  same_store_cohort,
  by = c("ssc_store_number", "Business_Brand"),
  all.x = TRUE
)

store_exceptions <- coverage_audit[
  is.na(Prior_Coverage) | is.na(Current_Coverage) |
    Prior_Coverage < minimum_coverage_percent |
    Current_Coverage < minimum_coverage_percent |
    is.na(Stable_Population) | Stable_Population == FALSE
]

overall_status <- if (any(business_summary$Result == "FAIL")) {
  "FAIL"
} else if (any(business_summary$Result %in% c("REVIEW", "INSUFFICIENT DATA"))) {
  "REVIEW"
} else {
  "PASS"
}

all_brands_result <- business_summary[`Business Brand` == "ALL BRANDS"]
if (nrow(all_brands_result) != 1L) {
  stop("Exactly one ALL BRANDS YoY result was expected.", call. = FALSE)
}

# =============================================================================
# SAVE OUTPUTS
# =============================================================================

summary_file <- file.path(validation_dir, "year_over_year_summary.csv")
coverage_file <- file.path(validation_dir, "year_over_year_coverage_audit.csv")
exception_file <- file.path(validation_dir, "year_over_year_store_exceptions.csv")
result_file <- file.path(validation_dir, "year_over_year_validation_result.rds")

fwrite(business_summary, summary_file)
fwrite(coverage_audit, coverage_file)
fwrite(store_exceptions, exception_file)

year_over_year_result <- list(
  module = "MODULE_12",
  validation_version = YOY_VALIDATION_VERSION,
  validation_type = "YEAR_OVER_YEAR_VALIDATION",
  year_type = "FISCAL_YEAR",
  prior_year = prior_year,
  current_year = current_year,
  comparable_fiscal_weeks = comparable_weeks,
  comparable_week_count = length(comparable_weeks),
  expected_comparison_days = expected_comparison_days,
  same_store_count = uniqueN(same_store_cohort$ssc_store_number),
  minimum_coverage_percent = minimum_coverage_percent,
  pass_coverage_percent = pass_coverage_percent,
  maximum_pass_gap_points = maximum_pass_gap_points,
  flat_tolerance_percent = flat_tolerance_percent,
  actual_traffic_comparison_method = "Matched store-days with actual observations in both fiscal years",
  scope_note = stage4_scope_note,
  business_summary = business_summary,
  detailed_summary = yoy_summary,
  all_brands_summary = all_brands_result,
  coverage_audit = coverage_audit,
  store_exceptions = store_exceptions,
  unmapped_stores = sort(unique(
    business_summary[grepl("^UNMAPPED - ", `Business Brand`), `Business Brand`]
  )),
  overall_status = overall_status,
  created_at = Sys.time()
)
saveRDS(year_over_year_result, result_file, compress = TRUE)

required_outputs <- c(summary_file, coverage_file, exception_file, result_file)
missing_outputs <- required_outputs[!file.exists(required_outputs)]
if (length(missing_outputs) > 0L) {
  stop(paste0("YoY output file(s) were not created:\n", paste(missing_outputs, collapse = "\n")), call. = FALSE)
}

# =============================================================================
# LOG SUMMARY
# =============================================================================

message("")
message("========================================")
message("YEAR-OVER-YEAR VALIDATION COMPLETE")
message("========================================")
message("Version: ", YOY_VALIDATION_VERSION)
message("Comparison: FY", prior_year, " versus FY", current_year)
message("Comparable fiscal weeks: ", length(comparable_weeks))
message("Comparable fiscal days: ", expected_comparison_days)
message("Same-store cohort: ", format(uniqueN(same_store_cohort$ssc_store_number), big.mark = ","))
message("Minimum coverage requirement: ", minimum_coverage_percent, "%")
message("Maximum PASS gap: ", maximum_pass_gap_points, " points")
message("Actual traffic comparison: matched actual store-days across both years")
message("Business label for source PAGODA: BANTER BY PIERCING PAGODA")
message("Scope: Stage 3 counter-store population; non-counter traffic remains Stage 4 scope")
message("Overall status: ", overall_status)
print(business_summary)
message("Summary: ", summary_file)
message("Coverage audit: ", coverage_file)
message("Exceptions: ", exception_file)
message("Result RDS: ", result_file)
message("MODULE 12 YEAR-OVER-YEAR VALIDATION COMPLETE")
