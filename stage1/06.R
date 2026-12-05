
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 06: PREP TRAINING AND VALIDATION DATASETS
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 06 STARTED")


# ==================================================
# LOAD MODULE 05 OUTPUT
# ==================================================

input_file <- file.path(
  rds_dir,
  "traff_tbl_featured.rds"
)

if (!file.exists(input_file)) {
  stop(
    "Module 05 output not found: ",
    input_file,
    call. = FALSE
  )
}

traff_tbl_all <- readRDS(input_file)

if (nrow(traff_tbl_all) == 0L) {
  stop("Module 05 output is empty.", call. = FALSE)
}


# ==================================================
# VALIDATE REQUIRED COLUMNS
# ==================================================

required_columns <- c(
  "record",
  "traffic_out",
  "transactions_cnt",
  "banner",
  "channel",
  "sub_channel",
  "fiscal_season",
  "fiscal_month",
  "fiscal_week",
  "day_of_week",
  "lag7_zero_ind",
  "avg_traffic_dow",
  "avg_traffic_date",
  "holiday"
)

missing_columns <- setdiff(
  required_columns,
  names(traff_tbl_all)
)

if (length(missing_columns) > 0L) {
  stop(
    "Missing required columns in traff_tbl_featured: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

if (anyNA(traff_tbl_all$record)) {
  stop("The record column contains missing values.", call. = FALSE)
}

if (anyDuplicated(traff_tbl_all$record) > 0L) {
  stop("The record column contains duplicate values.", call. = FALSE)
}


# ==================================================
# MISSING DAYS
# ==================================================

traff_tbl_missing <- traff_tbl_all %>%
  filter(transactions_cnt > traffic_out)

message(
  "Missing-day records: ",
  format(nrow(traff_tbl_missing), big.mark = ",")
)


# ==================================================
# COMPLETE DAYS
# ==================================================

traff_tbl_complete <- traff_tbl_all %>%
  anti_join(
    traff_tbl_missing %>%
      select(record) %>%
      distinct(),
    by = "record"
  )

message(
  "Complete-day records: ",
  format(nrow(traff_tbl_complete), big.mark = ",")
)


# ==================================================
# ZERO-TRANSACTION DAYS
# ==================================================

traff_tbl_zero_trans <- traff_tbl_complete %>%
  filter(transactions_cnt == 0)

traff_tbl_complete <- traff_tbl_complete %>%
  anti_join(
    traff_tbl_zero_trans %>%
      select(record) %>%
      distinct(),
    by = "record"
  )

message(
  "Zero-transaction records: ",
  format(nrow(traff_tbl_zero_trans), big.mark = ",")
)


# ==================================================
# VALIDATE TRAINING DATA
# ==================================================

if (nrow(traff_tbl_complete) == 0L) {
  stop(
    "No complete-day records available for training.",
    call. = FALSE
  )
}

if (dplyr::n_distinct(traff_tbl_complete$banner) < 2L) {
  stop(
    "At least two banner groups are required for the stratified split.",
    call. = FALSE
  )
}


# ==================================================
# TRAINING AND VALIDATION
# ==================================================

set.seed(123)

traffic_split <- initial_split(
  traff_tbl_complete,
  prop = 0.7,
  strata = banner
)

traffic_training <- training(traffic_split)

traffic_valid <- testing(traffic_split)

if (nrow(traffic_training) == 0L ||
    nrow(traffic_valid) == 0L) {
  stop(
    "Training or validation dataset is empty.",
    call. = FALSE
  )
}

message(
  "Training rows: ",
  format(nrow(traffic_training), big.mark = ",")
)

message(
  "Validation rows: ",
  format(nrow(traffic_valid), big.mark = ",")
)


# ==================================================
# MISSING-DAYS RECIPE
# ==================================================

missing_day_recipe <- recipe(
  traffic_out ~ .,
  data = traffic_training
) %>%
  step_select(
    traffic_out,
    channel,
    sub_channel,
    banner,
    fiscal_season,
    fiscal_month,
    fiscal_week,
    transactions_cnt,
    day_of_week,
    lag7_zero_ind,
    avg_traffic_dow,
    avg_traffic_date,
    holiday
  ) %>%
  step_mutate(
    traffic_out = traffic_out + 1,
    day_of_week = as.factor(day_of_week),
    transactions_cnt = transactions_cnt + 1,
    avg_traffic_dow = avg_traffic_dow + 1,
    avg_traffic_date = avg_traffic_date + 1,
    fiscal_season = as.factor(fiscal_season),
    fiscal_week = as.factor(fiscal_week),
    fiscal_month = as.factor(fiscal_month)
  ) %>%
  step_log(all_numeric()) %>%
  step_dummy(all_nominal())


# ==================================================
# PREP RECIPE
# ==================================================

traffic_recipe_prep <- missing_day_recipe %>%
  prep(training = traffic_training)


# ==================================================
# BAKE TRAINING DATA
# ==================================================

traffic_recipe_train <- traffic_recipe_prep %>%
  bake(new_data = NULL)

# Preserve production sample size when enough rows exist.
# If fewer than 50,000 rows exist, use all available rows.

training_sample_size <- min(
  50000L,
  nrow(traffic_recipe_train)
)

if (training_sample_size == 0L) {
  stop("Prepared training dataset is empty.", call. = FALSE)
}

traffic_recipe_train <- traffic_recipe_train %>%
  sample_n(
    training_sample_size,
    replace = FALSE
  )


# ==================================================
# BAKE VALIDATION DATA
# ==================================================

traffic_recipe_valid <- traffic_recipe_prep %>%
  bake(new_data = traffic_valid)

# Preserve production sample size when enough rows exist.
# If fewer than 10,000 rows exist, use all available rows.

validation_sample_size <- min(
  10000L,
  nrow(traffic_recipe_valid)
)

if (validation_sample_size == 0L) {
  stop("Prepared validation dataset is empty.", call. = FALSE)
}

traffic_recipe_valid <- traffic_recipe_valid %>%
  sample_n(
    validation_sample_size,
    replace = FALSE
  )


# ==================================================
# SAVE MODULE 06 OBJECTS
# ==================================================

module_06_outputs <- list(
  traffic_split = traffic_split,
  traffic_training = traffic_training,
  traffic_valid = traffic_valid,
  traffic_recipe_prep = traffic_recipe_prep,
  traffic_recipe_train = traffic_recipe_train,
  traffic_recipe_valid = traffic_recipe_valid,
  traff_tbl_missing = traff_tbl_missing,
  traff_tbl_complete = traff_tbl_complete,
  traff_tbl_zero_trans = traff_tbl_zero_trans,
  missing_day_recipe = missing_day_recipe
)

dir.create(
  rds_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

purrr::iwalk(
  module_06_outputs,
  function(object, object_name) {

    output_file <- file.path(
      rds_dir,
      paste0(object_name, ".rds")
    )

    saveRDS(
      object,
      output_file
    )

    if (
      !file.exists(output_file) ||
        file.info(output_file)$size <= 0
    ) {
      stop(
        "Failed to save Module 06 object: ",
        object_name,
        call. = FALSE
      )
    }
  }
)


# ==================================================
# SAVE RNG STATE FOR MODULE 07
# ==================================================

saveRDS(
  .Random.seed,
  file.path(
    rds_dir,
    "module_06_random_seed.rds"
  )
)


# ==================================================
# MODULE COMPLETION
# ==================================================

message("")
message("========================================")
message("MODULE 06 COMPLETE")
message("========================================")

message(
  "Missing days: ",
  format(nrow(traff_tbl_missing), big.mark = ",")
)

message(
  "Complete days: ",
  format(nrow(traff_tbl_complete), big.mark = ",")
)

message(
  "Zero-transaction days: ",
  format(nrow(traff_tbl_zero_trans), big.mark = ",")
)

message(
  "Training sample: ",
  format(nrow(traffic_recipe_train), big.mark = ",")
)

message(
  "Validation sample: ",
  format(nrow(traffic_recipe_valid), big.mark = ",")
)

message(
  "Prepared recipe: ",
  file.path(rds_dir, "traffic_recipe_prep.rds")
)

message("All Module 06 outputs saved successfully.")
