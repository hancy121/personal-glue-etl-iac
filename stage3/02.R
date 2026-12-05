# =============================================================================
# MODULE 02
# AVAILABLE TRAFFIC LOCATIONS PREPROCESSING
# PRODUCTION-LOGIC PARITY
# =============================================================================

source(
  "00_packages_and_configuration.R",
  local = TRUE
)

message("MODULE 02 STARTED")
message("RDS directory: ", rds_dir)


# =============================================================================
# INPUT FILES
# =============================================================================

full_traffic_history_file <- file.path(
  rds_dir,
  "full_traffic_history.rds"
)

location_tbl_file <- file.path(
  rds_dir,
  "location_tbl.rds"
)

required_input_files <- c(
  full_traffic_history_file,
  location_tbl_file
)


# =============================================================================
# VALIDATE INPUT FILES
# =============================================================================

missing_input_files <- required_input_files[
  !file.exists(required_input_files)
]

if (length(missing_input_files) > 0) {
  stop(
    paste0(
      "Missing required Module 02 input file(s):\n",
      paste(
        missing_input_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}

input_file_information <- file.info(
  required_input_files
)

empty_input_files <- required_input_files[
  is.na(input_file_information$size) |
    input_file_information$size <= 0
]

if (length(empty_input_files) > 0) {
  stop(
    paste0(
      "Empty or unreadable Module 02 input file(s):\n",
      paste(
        empty_input_files,
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# LOAD INPUT OBJECTS
# =============================================================================

full_traffic_history <- tryCatch(
  readRDS(
    full_traffic_history_file
  ),
  error = function(error_condition) {
    stop(
      paste0(
        "Unable to read full_traffic_history:\n",
        full_traffic_history_file,
        "\nReason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)

location_tbl <- tryCatch(
  readRDS(
    location_tbl_file
  ),
  error = function(error_condition) {
    stop(
      paste0(
        "Unable to read location_tbl:\n",
        location_tbl_file,
        "\nReason: ",
        conditionMessage(error_condition)
      ),
      call. = FALSE
    )
  }
)


# =============================================================================
# VALIDATE INPUT OBJECTS
# =============================================================================

module_02_inputs <- list(
  full_traffic_history =
    full_traffic_history,

  location_tbl =
    location_tbl
)

invalid_input_objects <- names(
  module_02_inputs
)[
  !vapply(
    module_02_inputs,
    is.data.frame,
    logical(1)
  )
]

if (length(invalid_input_objects) > 0) {
  stop(
    paste0(
      "The following Module 02 inputs are not data frames: ",
      paste(
        invalid_input_objects,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

empty_input_objects <- names(
  module_02_inputs
)[
  vapply(
    module_02_inputs,
    nrow,
    integer(1)
  ) <= 0
]

if (length(empty_input_objects) > 0) {
  stop(
    paste0(
      "The following Module 02 inputs contain no rows: ",
      paste(
        empty_input_objects,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message(
  "Traffic history rows loaded: ",
  format(
    nrow(full_traffic_history),
    big.mark = ","
  )
)

message(
  "Location rows loaded: ",
  format(
    nrow(location_tbl),
    big.mark = ","
  )
)


# =============================================================================
# VALIDATE REQUIRED COLUMNS
# =============================================================================

required_traffic_columns <- c(
  "ssc_store_number",
  "date",
  "traffic_out"
)

missing_traffic_columns <- setdiff(
  required_traffic_columns,
  names(full_traffic_history)
)

if (length(missing_traffic_columns) > 0) {
  stop(
    paste0(
      "full_traffic_history is missing required column(s): ",
      paste(
        missing_traffic_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

required_location_columns <- c(
  "ssc_store_number",
  "channel",
  "sub_channel",
  "banner",
  "layout",
  "store_open_date",
  "store_close_date"
)

missing_location_columns <- setdiff(
  required_location_columns,
  names(location_tbl)
)

if (length(missing_location_columns) > 0) {
  stop(
    paste0(
      "location_tbl is missing required column(s): ",
      paste(
        missing_location_columns,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# STANDARDIZE REQUIRED FIELDS
# =============================================================================

full_traffic_history <- full_traffic_history %>%
  dplyr::mutate(
    ssc_store_number =
      trimws(
        as.character(
          ssc_store_number
        )
      ),

    date =
      as.Date(
        date
      ),

    traffic_out =
      suppressWarnings(
        as.numeric(
          traffic_out
        )
      )
  )

location_tbl <- location_tbl %>%
  dplyr::mutate(
    ssc_store_number =
      trimws(
        as.character(
          ssc_store_number
        )
      )
  )


# =============================================================================
# OLD TRAFFIC TABLEAU DATA
# =============================================================================

# Production previously read:
#
# //nas01/Marketing02/programs/Traffic/TRAFFIC DASHBOARDS/
# traffic_sales_tableau.csv
#
# The dataset was not used in the Module 02 transformation.
#
# It is intentionally not loaded in SageMaker because:
#
# 1. The NAS path is unavailable in the SageMaker container.
# 2. The file did not contribute to traff_locs_tbl.
# 3. Reading an unused file adds an unnecessary external dependency.
#
# Excluding the unused read does not alter the production transformation.


# =============================================================================
# STORES THAT LOST TRAFFIC COUNTERS
# CHANGE 2.5.25
# =============================================================================

stores_lost_counters <- c(
  "D.3701",
  "A.246",
  "D.1047",
  "D.3720",
  "D.40",
  "A.2860",
  "A.1194",
  "D.2794",
  "D.1512",
  "D.454",
  "D.1684",
  "A.670",
  "A.1077",
  "D.1668",
  "D.2810",
  "D.1014",
  "D.1896",
  "A.1059",
  "D.928",
  "A.1237"
)

`%!in%` <- function(
  x,
  table
) {
  !(x %in% table)
}


# =============================================================================
# PREPARE LOCATION ATTRIBUTES
# =============================================================================

# Production logic selects the required location fields and performs a left
# join without forcing one row per store.
#
# Multiple location_tbl records for the same store are retained. Therefore,
# the production left join can create more than one output row for a store.

location_attributes <- location_tbl %>%
  dplyr::select(
    ssc_store_number,
    channel,
    sub_channel,
    banner,
    layout,
    store_open_date,
    store_close_date
  ) %>%
  dplyr::filter(
    !is.na(ssc_store_number),
    ssc_store_number != ""
  )

message(
  "Usable location attribute rows: ",
  format(
    nrow(location_attributes),
    big.mark = ","
  )
)

duplicate_location_keys <- location_attributes %>%
  dplyr::count(
    ssc_store_number,
    name = "location_row_count"
  ) %>%
  dplyr::filter(
    location_row_count > 1
  )

message(
  "Location store numbers with multiple matching rows: ",
  format(
    nrow(duplicate_location_keys),
    big.mark = ","
  )
)

if (nrow(duplicate_location_keys) > 0) {
  warning(
    paste0(
      "location_tbl contains multiple rows for ",
      nrow(duplicate_location_keys),
      " store number(s). ",
      "The original production left join is being preserved, ",
      "so these stores may produce multiple traffic-location rows. ",
      "Example store(s): ",
      paste(
        utils::head(
          duplicate_location_keys$ssc_store_number,
          10
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# LOCATIONS WITH POSITIVE TRAFFIC
# =============================================================================

# Original production business logic:
#
# 1. Keep traffic records where traffic_out > 0.
# 2. Group by ssc_store_number.
# 3. Calculate the first and last positive-traffic dates.
# 4. Add location attributes using a left join.
# 5. Remove stores identified as having lost counters.

traffic_location_dates <- full_traffic_history %>%
  dplyr::filter(
    !is.na(ssc_store_number),
    ssc_store_number != "",
    !is.na(date),
    !is.na(traffic_out),
    is.finite(traffic_out),
    traffic_out > 0
  ) %>%
  dplyr::group_by(
    ssc_store_number
  ) %>%
  dplyr::summarize(
    min_date =
      min(
        date,
        na.rm = TRUE
      ),

    max_date =
      max(
        date,
        na.rm = TRUE
      ),

    .groups = "drop"
  )

if (nrow(traffic_location_dates) == 0) {
  stop(
    paste0(
      "No traffic locations were found with traffic_out > 0. ",
      "Check the full_traffic_history input."
    ),
    call. = FALSE
  )
}

if (
  anyDuplicated(
    traffic_location_dates$ssc_store_number
  ) > 0
) {
  stop(
    paste0(
      "traffic_location_dates contains duplicate stores after ",
      "grouping. Expected one aggregated row per store."
    ),
    call. = FALSE
  )
}

message(
  "Stores with positive traffic before counter exclusions: ",
  format(
    nrow(traffic_location_dates),
    big.mark = ","
  )
)


# =============================================================================
# PRODUCTION LEFT JOIN
# =============================================================================

traffic_location_rows_before_join <- nrow(
  traffic_location_dates
)

traff_locs_tbl <- traffic_location_dates %>%
  dplyr::left_join(
    location_attributes,
    by = "ssc_store_number",
    relationship = "many-to-many"
  )

traffic_location_rows_after_join <- nrow(
  traff_locs_tbl
)

traffic_location_rows_added_by_join <- (
  traffic_location_rows_after_join -
    traffic_location_rows_before_join
)

message(
  "Traffic-location rows before location join: ",
  format(
    traffic_location_rows_before_join,
    big.mark = ","
  )
)

message(
  "Traffic-location rows after production left join: ",
  format(
    traffic_location_rows_after_join,
    big.mark = ","
  )
)

message(
  "Additional rows created by multiple location matches: ",
  format(
    traffic_location_rows_added_by_join,
    big.mark = ","
  )
)

if (traffic_location_rows_added_by_join > 0) {
  warning(
    paste0(
      "The production left join created ",
      traffic_location_rows_added_by_join,
      " additional row(s) because some stores matched multiple ",
      "location_tbl records. The rows were retained to preserve ",
      "the original production join behavior."
    ),
    call. = FALSE
  )
}


# =============================================================================
# REMOVE STORES THAT LOST COUNTERS
# CHANGE 2.5.25
# =============================================================================

excluded_counter_stores_present <- intersect(
  unique(
    traff_locs_tbl$ssc_store_number
  ),
  stores_lost_counters
)

traff_locs_tbl <- traff_locs_tbl %>%
  dplyr::filter(
    ssc_store_number %!in%
      stores_lost_counters
  )

message(
  "Stores removed because counters were lost: ",
  format(
    length(
      excluded_counter_stores_present
    ),
    big.mark = ","
  )
)

if (
  length(
    excluded_counter_stores_present
  ) > 0
) {
  message(
    "Excluded stores found in traffic history: ",
    paste(
      excluded_counter_stores_present,
      collapse = ", "
    )
  )
}


# =============================================================================
# VALIDATE OUTPUT
# =============================================================================

if (!is.data.frame(traff_locs_tbl)) {
  stop(
    "traff_locs_tbl is not a data frame.",
    call. = FALSE
  )
}

if (nrow(traff_locs_tbl) <= 0) {
  stop(
    "traff_locs_tbl contains no rows.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_locs_tbl$ssc_store_number
  )
) {
  stop(
    "traff_locs_tbl contains missing ssc_store_number values.",
    call. = FALSE
  )
}

if (
  any(
    trimws(
      as.character(
        traff_locs_tbl$ssc_store_number
      )
    ) == ""
  )
) {
  stop(
    "traff_locs_tbl contains blank ssc_store_number values.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_locs_tbl$min_date
  )
) {
  stop(
    "traff_locs_tbl contains missing min_date values.",
    call. = FALSE
  )
}

if (
  anyNA(
    traff_locs_tbl$max_date
  )
) {
  stop(
    "traff_locs_tbl contains missing max_date values.",
    call. = FALSE
  )
}

if (
  any(
    traff_locs_tbl$min_date >
      traff_locs_tbl$max_date
  )
) {
  stop(
    paste0(
      "traff_locs_tbl contains stores where min_date ",
      "is later than max_date."
    ),
    call. = FALSE
  )
}

remaining_excluded_stores <- intersect(
  unique(
    traff_locs_tbl$ssc_store_number
  ),
  stores_lost_counters
)

if (
  length(
    remaining_excluded_stores
  ) > 0
) {
  stop(
    paste0(
      "traff_locs_tbl still contains stores that lost counters: ",
      paste(
        remaining_excluded_stores,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}


# =============================================================================
# REPORT REPEATED STORE NUMBERS
# =============================================================================

# Repeated stores can be produced by the original production left join when
# location_tbl contains more than one matching record. The condition is
# reported but does not stop execution.

repeated_output_stores <- traff_locs_tbl %>%
  dplyr::count(
    ssc_store_number,
    name = "output_row_count"
  ) %>%
  dplyr::filter(
    output_row_count > 1
  )

if (nrow(repeated_output_stores) > 0) {
  warning(
    paste0(
      "traff_locs_tbl contains repeated rows for ",
      nrow(repeated_output_stores),
      " store number(s) after the production left join. ",
      "The rows are retained for production parity. ",
      "Example store(s): ",
      paste(
        utils::head(
          repeated_output_stores$ssc_store_number,
          10
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message(
  "Store numbers with repeated output rows: ",
  format(
    nrow(repeated_output_stores),
    big.mark = ","
  )
)


# =============================================================================
# LOCATION MATCH REPORTING
# =============================================================================

# Production uses a left join. Positive-traffic stores remain in the result
# even when location attributes are unavailable.

unmatched_location_stores <- traff_locs_tbl %>%
  dplyr::filter(
    is.na(channel) &
      is.na(sub_channel) &
      is.na(banner) &
      is.na(layout) &
      is.na(store_open_date) &
      is.na(store_close_date)
  ) %>%
  dplyr::distinct(
    ssc_store_number
  ) %>%
  dplyr::pull(
    ssc_store_number
  )

if (
  length(
    unmatched_location_stores
  ) > 0
) {
  warning(
    paste0(
      length(
        unmatched_location_stores
      ),
      " traffic location(s) did not match location_tbl. ",
      "The stores were retained because production uses a left join. ",
      "Example store(s): ",
      paste(
        utils::head(
          unmatched_location_stores,
          10
        ),
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

message(
  "Unmatched traffic locations retained: ",
  format(
    length(
      unmatched_location_stores
    ),
    big.mark = ","
  )
)


# =============================================================================
# SAVE REQUIRED OUTPUT
# =============================================================================

dir.create(
  rds_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!dir.exists(rds_dir)) {
  stop(
    paste0(
      "Unable to create or access RDS directory: ",
      rds_dir
    ),
    call. = FALSE
  )
}

traff_locs_file <- file.path(
  rds_dir,
  "traff_locs_tbl.rds"
)

temporary_traff_locs_file <- paste0(
  traff_locs_file,
  ".tmp"
)

if (
  file.exists(
    temporary_traff_locs_file
  )
) {
  unlink(
    temporary_traff_locs_file,
    force = TRUE
  )
}

saveRDS(
  traff_locs_tbl,
  temporary_traff_locs_file,
  compress = TRUE
)

if (
  !file.exists(
    temporary_traff_locs_file
  ) ||
    is.na(
      file.info(
        temporary_traff_locs_file
      )$size
    ) ||
    file.info(
      temporary_traff_locs_file
    )$size <= 0
) {
  stop(
    paste0(
      "Failed to create temporary Module 02 output: ",
      temporary_traff_locs_file
    ),
    call. = FALSE
  )
}

if (file.exists(traff_locs_file)) {
  unlink(
    traff_locs_file,
    force = TRUE
  )
}

rename_successful <- file.rename(
  temporary_traff_locs_file,
  traff_locs_file
)

if (!rename_successful) {
  unlink(
    temporary_traff_locs_file,
    force = TRUE
  )

  stop(
    paste0(
      "Failed to create final Module 02 output: ",
      traff_locs_file
    ),
    call. = FALSE
  )
}


# =============================================================================
# CONFIRM REQUIRED OUTPUT
# =============================================================================

if (!file.exists(traff_locs_file)) {
  stop(
    paste0(
      "Module 02 output file was not created: ",
      traff_locs_file
    ),
    call. = FALSE
  )
}

traff_locs_file_information <- file.info(
  traff_locs_file
)

if (
  is.na(
    traff_locs_file_information$size
  ) ||
    traff_locs_file_information$size <= 0
) {
  stop(
    paste0(
      "Module 02 output file is empty: ",
      traff_locs_file
    ),
    call. = FALSE
  )
}


# =============================================================================
# FINAL SUMMARY
# =============================================================================

message("")
message("========================================")
message("MODULE 02 COMPLETE")
message("========================================")

message(
  "Stores with positive traffic: ",
  format(
    nrow(
      traffic_location_dates
    ),
    big.mark = ","
  )
)

message(
  "Usable location attribute rows: ",
  format(
    nrow(
      location_attributes
    ),
    big.mark = ","
  )
)

message(
  "Location keys with multiple rows: ",
  format(
    nrow(
      duplicate_location_keys
    ),
    big.mark = ","
  )
)

message(
  "Rows added by production left join: ",
  format(
    traffic_location_rows_added_by_join,
    big.mark = ","
  )
)

message(
  "Stores removed because counters were lost: ",
  format(
    length(
      excluded_counter_stores_present
    ),
    big.mark = ","
  )
)

message(
  "Repeated output store numbers retained: ",
  format(
    nrow(
      repeated_output_stores
    ),
    big.mark = ","
  )
)

message(
  "Unmatched traffic locations retained: ",
  format(
    length(
      unmatched_location_stores
    ),
    big.mark = ","
  )
)

message(
  "Final traffic-location rows: ",
  format(
    nrow(
      traff_locs_tbl
    ),
    big.mark = ","
  )
)

message(
  "Saved: ",
  traff_locs_file
)

message(
  "Bytes: ",
  traff_locs_file_information$size
)
