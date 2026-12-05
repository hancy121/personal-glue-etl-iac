
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 02: AVAILABLE TRAFFIC LOCATIONS
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 02 STARTED")


# LOAD MODULE 01 OUTPUTS ----

full_traffic_history_file <- file.path(
  rds_dir,
  "full_traffic_history.rds"
)

location_tbl_file <- file.path(
  rds_dir,
  "location_tbl.rds"
)

if (!file.exists(full_traffic_history_file)) {
  stop("Missing Module 01 output: ", full_traffic_history_file)
}

if (!file.exists(location_tbl_file)) {
  stop("Missing Module 01 output: ", location_tbl_file)
}

full_traffic_history <- readRDS(full_traffic_history_file)

location_tbl <- readRDS(location_tbl_file)


# VALIDATE REQUIRED COLUMNS ----

required_traffic_columns <- c(
  "ssc_store_number",
  "traffic_out",
  "date"
)

required_location_columns <- c(
  "ssc_store_number",
  "channel",
  "sub_channel",
  "banner",
  "layout",
  "store_open_date",
  "store_close_date"
)

missing_traffic_columns <- setdiff(
  required_traffic_columns,
  names(full_traffic_history)
)

missing_location_columns <- setdiff(
  required_location_columns,
  names(location_tbl)
)

if (length(missing_traffic_columns) > 0) {
  stop(
    "Missing columns in full_traffic_history: ",
    paste(missing_traffic_columns, collapse = ", ")
  )
}

if (length(missing_location_columns) > 0) {
  stop(
    "Missing columns in location_tbl: ",
    paste(missing_location_columns, collapse = ", ")
  )
}


# LOCATIONS WITH TRAFFIC ----

stores_lost_counters <- c(
  "D.3701", "A.246", "D.1047", "D.3720", "D.40",
  "A.2860", "A.1194", "D.2794", "D.1512", "D.454",
  "D.1684", "A.670", "A.1077", "D.1668", "D.2810",
  "D.1014", "D.1896", "A.1059", "D.928", "A.1237"
)

`%!in%` <- function(x, table) {
  !(x %in% table)
}

traff_locs_tbl <- full_traffic_history %>%
  filter(traffic_out > 0) %>%
  group_by(ssc_store_number) %>%
  summarize(
    min_date = min(date, na.rm = TRUE),
    max_date = max(date, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    location_tbl %>%
      select(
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
  filter(!is.na(ssc_store_number)) %>%
  filter(ssc_store_number %!in% stores_lost_counters)


# SAVE MODULE 02 OUTPUT ----

traff_locs_tbl_file <- file.path(
  rds_dir,
  "traff_locs_tbl.rds"
)

saveRDS(
  traff_locs_tbl,
  traff_locs_tbl_file
)

message(
  "MODULE 02 COMPLETE: rows=",
  format(nrow(traff_locs_tbl), big.mark = ","),
  ", output=",
  traff_locs_tbl_file
)
