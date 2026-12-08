# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 02: AVAILABLE TRAFFIC LOCATIONS
#
# Production logic is preserved.
# Only SageMaker paths, validation, and intermediate persistence are added.
# =============================================================================

# -----------------------------------------------------------------------------
# LOAD MODULE 00
# -----------------------------------------------------------------------------

module_00_candidates <- c(
  file.path(
    Sys.getenv("CODE_DIR", unset = ""),
    "00_packages_and_configuration.R"
  ),
  file.path(
    getwd(),
    "00_packages_and_configuration.R"
  ),
  file.path(
    getwd(),
    "Traffic_Model_Backfill",
    "Code",
    "00_packages_and_configuration.R"
  )
)

module_00_candidates <- unique(
  module_00_candidates[nzchar(module_00_candidates)]
)

module_00_matches <- module_00_candidates[
  file.exists(module_00_candidates)
]

if (length(module_00_matches) == 0L) {
  stop(
    paste0(
      "Could not locate 00_packages_and_configuration.R.\n",
      "Checked:\n",
      paste(module_00_candidates, collapse = "\n")
    ),
    call. = FALSE
  )
}

source(
  module_00_matches[[1L]],
  local = FALSE
)

message("")
message("============================================================")
message("MODULE 02 STARTED")
message("============================================================")

# -----------------------------------------------------------------------------
# LOAD MODULE 01 OUTPUTS
# -----------------------------------------------------------------------------

# The current deployed pipeline mounts Module 01 artifacts at
# /opt/ml/processing/output. Keep this path aligned with the
# existing upstream_artifacts_input() destination in the pipeline.
UPSTREAM_ARTIFACTS_DIR <- "/opt/ml/processing/output"

module_01_output_dir <- file.path(
  UPSTREAM_ARTIFACTS_DIR,
  "model",
  "rds",
  "module01"
)

full_traffic_history_rds <- file.path(
  module_01_output_dir,
  "full_traffic_history.rds"
)

location_tbl_rds <- file.path(
  module_01_output_dir,
  "location_tbl.rds"
)

validate_file(
  full_traffic_history_rds,
  "Module 01 full_traffic_history output"
)

validate_file(
  location_tbl_rds,
  "Module 01 location_tbl output"
)

full_traffic_history <- readRDS(
  full_traffic_history_rds
)

location_tbl <- readRDS(
  location_tbl_rds
)

# -----------------------------------------------------------------------------
# VALIDATE REQUIRED COLUMNS
# -----------------------------------------------------------------------------

validate_required_columns(
  full_traffic_history,
  c(
    "ssc_store_number",
    "traffic_out",
    "date"
  ),
  "full_traffic_history"
)

validate_required_columns(
  location_tbl,
  c(
    "ssc_store_number",
    "channel",
    "sub_channel",
    "banner",
    "layout",
    "store_open_date",
    "store_close_date"
  ),
  "location_tbl"
)

# -----------------------------------------------------------------------------
# LOCATIONS THAT LOST COUNTERS
#
# This list is copied directly from the supplied production script.
# -----------------------------------------------------------------------------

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

# -----------------------------------------------------------------------------
# LOCATIONS WITH TRAFFIC
#
# Preserve production calculations exactly, including min() and max()
# without na.rm = TRUE.
# -----------------------------------------------------------------------------

traff_locs_tbl <- full_traffic_history %>%
  dplyr::filter(
    traffic_out > 0
  ) %>%
  dplyr::group_by(
    ssc_store_number
  ) %>%
  dplyr::summarize(
    min_date = min(date),
    max_date = max(date),
    .groups = "drop"
  ) %>%
  dplyr::left_join(
    location_tbl %>%
      dplyr::select(
        ssc_store_number,
        channel,
        sub_channel,
        banner,
        layout,
        store_open_date,
        store_close_date
      ),
    by = "ssc_store_number"
  ) %>%
  dplyr::filter(
    !is.na(ssc_store_number)
  )

traff_locs_tbl <- traff_locs_tbl %>%
  dplyr::filter(
    ssc_store_number %!in% stores_lost_counters
  )

# -----------------------------------------------------------------------------
# SAVE MODULE 02 OUTPUT
# -----------------------------------------------------------------------------

module_02_output_dir <- file.path(
  rds_output_dir,
  "module02"
)

dir.create(
  module_02_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

traff_locs_tbl_file <- file.path(
  module_02_output_dir,
  "traff_locs_tbl.rds"
)

temporary_output_file <- paste0(
  traff_locs_tbl_file,
  ".tmp"
)

if (file.exists(temporary_output_file)) {
  unlink(temporary_output_file)
}

saveRDS(
  traff_locs_tbl,
  temporary_output_file,
  compress = TRUE
)

validate_file(
  temporary_output_file,
  "Module 02 temporary output"
)

if (file.exists(traff_locs_tbl_file)) {
  unlink(traff_locs_tbl_file)
}

if (!file.rename(
  temporary_output_file,
  traff_locs_tbl_file
)) {
  stop(
    paste0(
      "Could not finalize Module 02 output:\n",
      traff_locs_tbl_file
    ),
    call. = FALSE
  )
}

validate_file(
  traff_locs_tbl_file,
  "Module 02 traff_locs_tbl output"
)

# -----------------------------------------------------------------------------
# MODULE SUMMARY
# -----------------------------------------------------------------------------

message("")
message("============================================================")
message("MODULE 02 COMPLETE")
message("============================================================")
message(
  "Available traffic locations: ",
  format(
    nrow(traff_locs_tbl),
    big.mark = ","
  )
)
message(
  "Stores excluded for lost counters: ",
  length(stores_lost_counters)
)
message(
  "Output: ",
  traff_locs_tbl_file
)
message("MODULE 02 FINISHED")
