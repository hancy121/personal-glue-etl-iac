# =============================================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 06: PREP TRAINING AND VALIDATION DATASETS
# AWS SAGEMAKER PRODUCTION
# =============================================================================

message("")
message("============================================================")
message("STAGE 1 MODULE 06 STARTED")
message("============================================================")

module_00_file <- file.path(Sys.getenv("CODE_DIR", unset = "/opt/ml/processing/code"), "00_packages_and_configuration.R")
if (!file.exists(module_00_file)) stop(paste0("Module 00 was not found:\n", module_00_file), call. = FALSE)
source(module_00_file, local = FALSE)


# =============================================================================
# LOCAL SAFE RDS WRITER
#
# Module 00 does not define write_rds_safely().
# Define it in this module before the first call.
# =============================================================================

write_rds_safely <- function(
  object,
  output_file
) {
  if (
    !is.character(output_file) ||
    length(output_file) != 1L ||
    is.na(output_file) ||
    !nzchar(trimws(output_file))
  ) {
    stop(
      "write_rds_safely received an invalid output path.",
      call. = FALSE
    )
  }

  output_directory <- dirname(output_file)

  dir.create(
    output_directory,
    recursive = TRUE,
    showWarnings = FALSE
  )

  if (!dir.exists(output_directory)) {
    stop(
      paste0(
        "Could not create the RDS output directory:\n",
        output_directory
      ),
      call. = FALSE
    )
  }

  temporary_file <- paste0(output_file, ".tmp")

  if (file.exists(temporary_file)) {
    unlink(temporary_file, force = TRUE)
  }

  saveRDS(
    object,
    temporary_file,
    compress = TRUE
  )

  if (
    !file.exists(temporary_file) ||
    is.na(file.info(temporary_file)$size) ||
    file.info(temporary_file)$size <= 0
  ) {
    stop(
      paste0(
        "Temporary RDS was not created correctly:\n",
        temporary_file
      ),
      call. = FALSE
    )
  }

  tryCatch(
    readRDS(temporary_file),
    error = function(error_condition) {
      stop(
        paste0(
          "Temporary RDS could not be read:\n",
          temporary_file,
          "\nReason: ",
          conditionMessage(error_condition)
        ),
        call. = FALSE
      )
    }
  )

  if (file.exists(output_file)) {
    unlink(output_file, force = TRUE)
  }

  rename_successful <- file.rename(
    temporary_file,
    output_file
  )

  if (!isTRUE(rename_successful)) {
    copy_successful <- file.copy(
      temporary_file,
      output_file,
      overwrite = TRUE,
      copy.mode = TRUE,
      copy.date = TRUE
    )

    if (!isTRUE(copy_successful)) {
      stop(
        paste0(
          "Could not finalize the RDS output:\n",
          output_file
        ),
        call. = FALSE
      )
    }

    unlink(temporary_file, force = TRUE)
  }

  if (
    !file.exists(output_file) ||
    is.na(file.info(output_file)$size) ||
    file.info(output_file)$size <= 0
  ) {
    stop(
      paste0(
        "Final RDS is missing or empty:\n",
        output_file
      ),
      call. = FALSE
    )
  }

  invisible(output_file)
}


module_05_dir <- file.path(rds_output_dir, "module05")
module_06_dir <- file.path(rds_output_dir, "module06")
validate_directory(module_05_dir, "Module 05 input directory")
dir.create(module_06_dir, recursive = TRUE, showWarnings = FALSE)
validate_directory(module_06_dir, "Module 06 output directory")

input_file <- file.path(module_05_dir, "traff_tbl_featured.rds")
validate_file(input_file, "Module 05 traff_tbl_featured")
traff_tbl_all <- readRDS(input_file)
if (!is.data.frame(traff_tbl_all) || nrow(traff_tbl_all) == 0L) stop("Module 05 output is invalid or empty.", call. = FALSE)

required_columns <- c(
  "record", "traffic_out", "transactions_cnt", "channel", "sub_channel", "banner",
  "fiscal_season", "fiscal_month", "fiscal_week", "day_of_week",
  "lag7_zero_ind", "avg_traffic_dow", "avg_traffic_date", "holiday"
)
validate_required_columns(traff_tbl_all, required_columns, "Module 05 featured traffic")

message("Fiscal months: ", paste(sort(unique(traff_tbl_all$fiscal_month)), collapse = ", "))
message("Fiscal week range: ", paste(range(traff_tbl_all$fiscal_week, na.rm = TRUE), collapse = " to "))

traff_tbl_missing <- traff_tbl_all %>% dplyr::filter(transactions_cnt > traffic_out)
traff_tbl_complete <- traff_tbl_all %>%
  dplyr::anti_join(traff_tbl_missing %>% dplyr::select(record) %>% dplyr::distinct(), by = "record")
traff_tbl_zero_trans <- traff_tbl_complete %>% dplyr::filter(transactions_cnt == 0)
traff_tbl_complete <- traff_tbl_complete %>%
  dplyr::anti_join(traff_tbl_zero_trans %>% dplyr::select(record) %>% dplyr::distinct(), by = "record")
if (nrow(traff_tbl_complete) == 0L) stop("No complete non-zero-transaction rows are available for model training.", call. = FALSE)

training_seed_local <- if (exists("training_seed")) as.integer(training_seed) else 123L
split_prop <- as.numeric(Sys.getenv("TRAINING_SPLIT_PROPORTION", unset = "0.70"))
set.seed(training_seed_local)
traffic_split <- rsample::initial_split(traff_tbl_complete, prop = split_prop, strata = banner)
traffic_training_full <- rsample::training(traffic_split)
traffic_valid_full <- rsample::testing(traffic_split)

training_sample_size <- as.integer(Sys.getenv("TRAINING_SAMPLE_SIZE", unset = "50000"))
validation_sample_size <- as.integer(Sys.getenv("VALIDATION_SAMPLE_SIZE", unset = "10000"))
if (nrow(traffic_training_full) < training_sample_size || nrow(traffic_valid_full) < validation_sample_size) {
  stop(paste0(
    "Insufficient rows for the production sample contract. Training available: ", nrow(traffic_training_full),
    "; required: ", training_sample_size, ". Validation available: ", nrow(traffic_valid_full),
    "; required: ", validation_sample_size, "."
  ), call. = FALSE)
}
set.seed(training_seed_local)
traffic_training <- dplyr::slice_sample(traffic_training_full, n = training_sample_size, replace = FALSE)
set.seed(training_seed_local + 1L)
traffic_valid <- dplyr::slice_sample(traffic_valid_full, n = validation_sample_size, replace = FALSE)

# Same production predictors and transformations. Fold-safe steps are added so
# each cross-validation analysis fold can process missing, novel, and zero-variance levels.
missing_day_recipe <- recipes::recipe(traffic_out ~ ., data = traffic_training) %>%
  recipes::step_select(
    traffic_out, channel, sub_channel, banner, fiscal_season, fiscal_month,
    fiscal_week, transactions_cnt, day_of_week, lag7_zero_ind,
    avg_traffic_dow, avg_traffic_date, holiday
  ) %>%
  recipes::step_mutate(
    traffic_out = pmax(traffic_out, 0) + 1,
    transactions_cnt = pmax(transactions_cnt, 0) + 1,
    avg_traffic_dow = pmax(avg_traffic_dow, 0) + 1,
    avg_traffic_date = pmax(avg_traffic_date, 0) + 1,
    day_of_week = as.factor(day_of_week),
    fiscal_season = as.factor(fiscal_season),
    fiscal_week = as.factor(fiscal_week),
    fiscal_month = as.factor(fiscal_month)
  ) %>%
  recipes::step_unknown(recipes::all_nominal_predictors(), new_level = "UNKNOWN") %>%
  recipes::step_novel(recipes::all_nominal_predictors(), new_level = "NEW") %>%
  recipes::step_log(recipes::all_numeric()) %>%
  recipes::step_zv(recipes::all_predictors()) %>%
  recipes::step_dummy(recipes::all_nominal_predictors())

# Prepared recipe is saved for Stage 3 scoring. Module 07 tuning uses the
# unprepped recipe so recipe preparation happens independently inside folds.
traffic_recipe_prep <- recipes::prep(missing_day_recipe, training = traffic_training, retain = TRUE)
traffic_recipe_train <- recipes::bake(traffic_recipe_prep, new_data = NULL)
traffic_recipe_valid <- recipes::bake(traffic_recipe_prep, new_data = traffic_valid)
if (!identical(names(traffic_recipe_train), names(traffic_recipe_valid))) stop("Prepared training and validation schemas differ.", call. = FALSE)
if (anyNA(traffic_recipe_train) || anyNA(traffic_recipe_valid)) stop("Prepared model data contains missing values.", call. = FALSE)

module_outputs <- list(
  traffic_split = traffic_split,
  traffic_training_full = traffic_training_full,
  traffic_valid_full = traffic_valid_full,
  traffic_training = traffic_training,
  traffic_valid = traffic_valid,
  missing_day_recipe = missing_day_recipe,
  traffic_recipe_prep = traffic_recipe_prep,
  traffic_recipe_train = traffic_recipe_train,
  traffic_recipe_valid = traffic_recipe_valid,
  traff_tbl_missing = traff_tbl_missing,
  traff_tbl_complete = traff_tbl_complete,
  traff_tbl_zero_trans = traff_tbl_zero_trans
)
for (name in names(module_outputs)) write_rds_safely(module_outputs[[name]], file.path(module_06_dir, paste0(name, ".rds")))
set.seed(training_seed_local)
write_rds_safely(.Random.seed, file.path(module_06_dir, "module_06_random_seed.rds"))

message("")
message("========================================")
message("STAGE 1 MODULE 06 COMPLETE")
message("========================================")
message("Missing days: ", format(nrow(traff_tbl_missing), big.mark = ","))
message("Complete days: ", format(nrow(traff_tbl_complete), big.mark = ","))
message("Zero-transaction days: ", format(nrow(traff_tbl_zero_trans), big.mark = ","))
message("Raw training population: ", format(nrow(traffic_training_full), big.mark = ","))
message("Raw validation population: ", format(nrow(traffic_valid_full), big.mark = ","))
message("Training sample: ", format(nrow(traffic_training), big.mark = ","))
message("Validation sample: ", format(nrow(traffic_valid), big.mark = ","))
message("Prepared columns: ", ncol(traffic_recipe_train))
message("Output directory: ", module_06_dir)
message("MODULE 06 FINISHED")
