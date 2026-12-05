
# ==================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 08: MODEL PREDICTION AND FINAL OUTPUT
# ==================================================

source("00_packages_and_configuration.R", local = TRUE)

message("MODULE 08 STARTED")


# ==================================================
# SAFE RDS READER
# ==================================================

read_required_rds <- function(file_path, object_name) {

  if (!file.exists(file_path)) {
    stop(
      object_name, " was not found: ", file_path,
      call. = FALSE
    )
  }

  if (is.na(file.info(file_path)$size) ||
      file.info(file_path)$size <= 0) {
    stop(
      object_name, " is empty: ", file_path,
      call. = FALSE
    )
  }

  tryCatch(
    readRDS(file_path),
    error = function(e) {
      stop(
        "Failed to read ", object_name,
        ": ", conditionMessage(e),
        call. = FALSE
      )
    }
  )
}


# ==================================================
# LOAD MODULE 06 OUTPUTS
# ==================================================

traff_tbl_missing <- read_required_rds(
  file.path(rds_dir, "traff_tbl_missing.rds"),
  "Missing traffic dataset"
)

traff_tbl_complete <- read_required_rds(
  file.path(rds_dir, "traff_tbl_complete.rds"),
  "Complete traffic dataset"
)

traff_tbl_zero_trans <- read_required_rds(
  file.path(rds_dir, "traff_tbl_zero_trans.rds"),
  "Zero-transaction dataset"
)


# ==================================================
# LOAD MODULE 07 MODEL AND PREPARED RECIPE
# ==================================================

missing_day_model_final <- read_required_rds(
  file.path(
    model_dir,
    "official_missing_days_model_merch_Q4_2026.rds"
  ),
  "Missing Days model"
)

missing_days_recipe_prep <- read_required_rds(
  file.path(
    model_dir,
    "missing_days_recipe_prep.rds"
  ),
  "Prepared Missing Days recipe"
)


# ==================================================
# VALIDATE INPUT OBJECTS
# ==================================================

if (!inherits(missing_day_model_final, "model_fit")) {
  stop("Loaded model is not a valid parsnip model.", call. = FALSE)
}

if (!inherits(missing_days_recipe_prep, "recipe")) {
  stop("Loaded prepared recipe is invalid.", call. = FALSE)
}

if (!inherits(missing_day_model_final$fit, "xgb.Booster")) {
  stop("Loaded model does not contain an XGBoost booster.", call. = FALSE)
}

if (nrow(traff_tbl_missing) == 0L) {
  message("No missing traffic records found.")
}

required_columns <- c(
  "record",
  "traffic_out",
  "transactions_cnt"
)

for (dataset_name in c(
  "traff_tbl_missing",
  "traff_tbl_complete",
  "traff_tbl_zero_trans"
)) {

  dataset <- get(dataset_name)

  missing_columns <- setdiff(
    required_columns,
    names(dataset)
  )

  if (length(missing_columns) > 0L) {
    stop(
      dataset_name,
      " is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (anyNA(dataset$record)) {
    stop(
      dataset_name,
      " contains missing record identifiers.",
      call. = FALSE
    )
  }

  if (anyDuplicated(dataset$record) > 0L) {
    stop(
      dataset_name,
      " contains duplicate record identifiers.",
      call. = FALSE
    )
  }
}


# ==================================================
# PREPARE MISSING DAYS USING TRAINING RECIPE
# ==================================================

if (nrow(traff_tbl_missing) > 0L) {

  traffic_recipe_train_missing <- tryCatch(
    recipes::bake(
      missing_days_recipe_prep,
      new_data = traff_tbl_missing
    ),
    error = function(e) {
      stop(
        "Failed to bake missing traffic records using the ",
        "Module 07 prepared recipe: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  if (nrow(traffic_recipe_train_missing) !=
      nrow(traff_tbl_missing)) {
    stop(
      "Recipe baking changed the missing traffic row count.",
      call. = FALSE
    )
  }

} else {

  traffic_recipe_train_missing <- NULL
}


# ==================================================
# PREDICT MISSING DAYS
# ==================================================

if (nrow(traff_tbl_missing) > 0L) {

  train_prediction_xg_missing <- tryCatch(
    {
      predict(
        missing_day_model_final,
        new_data = traffic_recipe_train_missing
      ) %>%
        dplyr::bind_cols(traff_tbl_missing) %>%
        mutate(
          traffic_out = exp(.pred) - 1
        ) %>%
        select(-.pred) %>%
        mutate(
          complete_day_status = "missing"
        )
    },
    error = function(e) {
      stop(
        "Missing-day prediction failed: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

} else {

  train_prediction_xg_missing <- traff_tbl_missing %>%
    mutate(
      complete_day_status = character()
    )
}


# ==================================================
# VALIDATE PREDICTIONS
# ==================================================

if (nrow(train_prediction_xg_missing) !=
    nrow(traff_tbl_missing)) {
  stop(
    "Predicted missing-day row count does not match input.",
    call. = FALSE
  )
}

if (nrow(train_prediction_xg_missing) > 0L) {

  if (any(!is.finite(train_prediction_xg_missing$traffic_out))) {
    stop(
      "Predicted traffic contains NA, NaN, or infinite values.",
      call. = FALSE
    )
  }

  if (any(train_prediction_xg_missing$traffic_out < 0)) {
    warning(
      "Some predicted traffic values are negative.",
      call. = FALSE
    )
  }

  if (!identical(
    train_prediction_xg_missing$record,
    traff_tbl_missing$record
  )) {
    stop(
      "Predicted records do not match the original missing-day records.",
      call. = FALSE
    )
  }
}


# ==================================================
# REJOIN COMPLETE, ZERO-TRANSACTION,
# AND MISSING DAYS
# ==================================================

traff_tbl_all_w_missing <- dplyr::bind_rows(

  traff_tbl_complete %>%
    mutate(
      complete_day_status = "complete"
    ),

  traff_tbl_zero_trans %>%
    mutate(
      complete_day_status = "complete_zero"
    ),

  train_prediction_xg_missing

)


# ==================================================
# VALIDATE FINAL DATASET
# ==================================================

expected_total_rows <-
  nrow(traff_tbl_complete) +
  nrow(traff_tbl_zero_trans) +
  nrow(traff_tbl_missing)

if (nrow(traff_tbl_all_w_missing) != expected_total_rows) {
  stop(
    "Final dataset row count does not match expected total.",
    call. = FALSE
  )
}

if (anyDuplicated(traff_tbl_all_w_missing$record) > 0L) {
  stop(
    "Duplicate record identifiers found in final dataset.",
    call. = FALSE
  )
}

if (anyNA(traff_tbl_all_w_missing$traffic_out)) {
  stop(
    "Final dataset contains missing traffic values.",
    call. = FALSE
  )
}


# ==================================================
# SAVE FINAL OUTPUT
# ==================================================

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  rds_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

traffic_output_file <- file.path(
  output_dir,
  "traff_tbl_all_w_missing_merch_2.1.26_w_FY26.csv"
)

traffic_output_rds <- file.path(
  rds_dir,
  "traff_tbl_all_w_missing.rds"
)

write.csv(
  traff_tbl_all_w_missing,
  traffic_output_file,
  row.names = FALSE
)

saveRDS(
  traff_tbl_all_w_missing,
  traffic_output_rds,
  compress = TRUE
)


# ==================================================
# VERIFY FINAL OUTPUT FILES
# ==================================================

final_output_files <- c(
  csv = traffic_output_file,
  rds = traffic_output_rds
)

if (any(!file.exists(final_output_files))) {
  stop(
    "One or more final output files were not created.",
    call. = FALSE
  )
}

if (any(is.na(file.info(final_output_files)$size)) ||
    any(file.info(final_output_files)$size <= 0)) {
  stop(
    "One or more final output files are empty.",
    call. = FALSE
  )
}


# ==================================================
# MODULE COMPLETION SUMMARY
# ==================================================

message("")
message("========================================")
message("MODULE 08 COMPLETE")
message("========================================")

message(
  "Complete days: ",
  format(nrow(traff_tbl_complete), big.mark = ",")
)

message(
  "Zero-transaction days: ",
  format(nrow(traff_tbl_zero_trans), big.mark = ",")
)

message(
  "Predicted missing days: ",
  format(nrow(train_prediction_xg_missing), big.mark = ",")
)

message(
  "Final total rows: ",
  format(nrow(traff_tbl_all_w_missing), big.mark = ",")
)

message("CSV output: ", traffic_output_file)
message("RDS output: ", traffic_output_rds)

message("Module 08 completed successfully.")

print("Finished")
