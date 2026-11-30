# ==================================================
# SCRIPT 2: IMPUTED TRAFFIC MODEL REFRESH
# MODULE 08: MODEL PREDICTION AND FINAL OUTPUT
# ==================================================

source("Code/00_packages_and_configuration.R")

message("MODULE 08 STARTED")


# MODEL ARTIFACTS -----------------------------------------------------------

model_rds_file <- file.path(
  model_dir,
  "official_imputed_model_Q4_2025_update_1.2.26.rds"
)

model_ubj_file <- file.path(
  model_dir,
  "official_imputed_model_Q4_2025_update_1.2.26.ubj"
)

recipe_rds_file <- file.path(
  model_dir,
  "imputed_traffic_recipe_prep.rds"
)

session_info_file <- file.path(
  model_dir,
  "imputed_model_session_info.txt"
)

package_versions_file <- file.path(
  model_dir,
  "imputed_model_package_versions.csv"
)

model_tar_file <- file.path(
  model_dir,
  "model.tar.gz"
)

model_package_files <- c(
  model_rds_file,
  model_ubj_file,
  recipe_rds_file,
  session_info_file,
  package_versions_file
)


# REFERENCE DATA ------------------------------------------------------------

merch_net_file <- file.path(
  reference_dir,
  "full_sales_and_transactions_merch_net.csv"
)


# LOAD MODULE INPUTS --------------------------------------------------------

input_files <- file.path(
  rds_dir,
  c(
    "traff_tbl_all_featured.rds",
    "traff_tbl_all_w_missing_trans.rds",
    "traff_tbl_all_w_missing_no_trans.rds",
    "avg_traffic_day.rds",
    "transactions_master.rds",
    "traffic_recipe_train.rds",
    "traffic_recipe_valid.rds",
    "traffic_training.rds",
    "traffic_valid.rds",
    "xgboost_tuned.rds",
    "xgboost_best_params.rds"
  )
)

required_files <- c(
  input_files,
  model_package_files,
  merch_net_file
)

missing_required_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_required_files) > 0) {
  stop(
    "Module 08 input files are missing:\n",
    paste(
      missing_required_files,
      collapse = "\n"
    ),
    call. = FALSE
  )
}


traff_tbl_all <- readRDS(
  input_files[1]
)

traff_tbl_all_w_missing_trans <- readRDS(
  input_files[2]
)

traff_tbl_all_w_missing_no_trans <- readRDS(
  input_files[3]
)

avg_traffic_day <- readRDS(
  input_files[4]
)

transactions_master <- readRDS(
  input_files[5]
)

traffic_recipe_train <- readRDS(
  input_files[6]
)

traffic_recipe_valid <- readRDS(
  input_files[7]
)

traffic_training <- readRDS(
  input_files[8]
)

traffic_valid <- readRDS(
  input_files[9]
)

xgboost_tuned <- readRDS(
  input_files[10]
)

xgboost_best_params <- readRDS(
  input_files[11]
)


# LOAD MERCHANDISE-NET SALES AND TRANSACTIONS -------------------------------
#
# Production logic:
#   full_sales_and_transactions_merch_net.csv
#       -> merch_sales
#       -> merch_transactions_cnt
#
# These values replace the merchandise-positive sales and transaction
# columns in the final combined output after model scoring is complete.

merch_net_sales <- readr::read_csv(
  merch_net_file,
  show_col_types = FALSE
) %>%
  janitor::clean_names()


required_merch_net_columns <- c(
  "source",
  "store_num",
  "trans_date",
  "line_item_total",
  "transactions_cnt"
)

missing_merch_net_columns <- setdiff(
  required_merch_net_columns,
  names(merch_net_sales)
)

if (length(missing_merch_net_columns) > 0) {
  stop(
    "Merchandise-net input is missing required columns: ",
    paste(
      missing_merch_net_columns,
      collapse = ", "
    ),
    call. = FALSE
  )
}


merch_net_sales <- merch_net_sales %>%
  dplyr::mutate(
    trans_date = as.Date(trans_date),
    ssc_store_number = stringr::str_c(
      source,
      store_num,
      sep = "."
    )
  ) %>%
  dplyr::rename(
    merch_sales = line_item_total,
    merch_transactions_cnt = transactions_cnt
  ) %>%
  dplyr::select(
    ssc_store_number,
    trans_date,
    merch_sales,
    merch_transactions_cnt
  )


if (nrow(merch_net_sales) == 0) {
  stop(
    "The merchandise-net input produced zero rows.",
    call. = FALSE
  )
}


# Prevent unexpected many-to-many multiplication in the final join.
# If the source contains multiple rows per store-date, aggregate them
# to the production store-date grain.

duplicate_merch_net_keys <- merch_net_sales %>%
  dplyr::count(
    ssc_store_number,
    trans_date,
    name = "row_count"
  ) %>%
  dplyr::filter(
    row_count > 1
  )

if (nrow(duplicate_merch_net_keys) > 0) {
  message(
    "Merchandise-net input contains ",
    format(
      nrow(duplicate_merch_net_keys),
      big.mark = ","
    ),
    " duplicate store-date keys. ",
    "Aggregating to one row per store-date."
  )

  merch_net_sales <- merch_net_sales %>%
    dplyr::group_by(
      ssc_store_number,
      trans_date
    ) %>%
    dplyr::summarize(
      merch_sales = sum(
        merch_sales,
        na.rm = TRUE
      ),
      merch_transactions_cnt = sum(
        merch_transactions_cnt,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
}


# PACKAGE MODEL FOR SAGEMAKER -----------------------------------------------

if (file.exists(model_tar_file)) {
  file.remove(model_tar_file)
}

old_working_directory <- getwd()

tar_status <- tryCatch(
  {
    setwd(model_dir)

    utils::tar(
      tarfile = basename(model_tar_file),
      files = basename(model_package_files),
      compression = "gzip",
      tar = "internal"
    )
  },
  finally = {
    setwd(old_working_directory)
  }
)

if (!identical(as.integer(tar_status), 0L)) {
  stop(
    "Failed to create SageMaker model package. tar() status: ",
    tar_status,
    call. = FALSE
  )
}


if (
  !file.exists(model_tar_file) ||
  file.info(model_tar_file)$size <= 0
) {
  stop(
    "Failed to create SageMaker model package.",
    call. = FALSE
  )
}


# LOAD STANDALONE RDS MODEL ------------------------------------------------

model_fit_xgboost <- readRDS(
  model_rds_file
)

traffic_recipe_prep <- readRDS(
  recipe_rds_file
)


if (!inherits(model_fit_xgboost, "model_fit")) {
  stop(
    "The model RDS is not a model_fit object.",
    call. = FALSE
  )
}

if (!inherits(traffic_recipe_prep, "recipe")) {
  stop(
    "The prepared recipe is invalid.",
    call. = FALSE
  )
}


# IMPORTANT:
# Use the fitted booster already stored inside the RDS model_fit object.
# Do not replace it with xgb.load(UBJ). Stage 4 will consume this RDS
# directly through readRDS() and predict().

if (
  !any(
    class(model_fit_xgboost$fit) %in%
      c("xgb.Booster", "_xgb.Booster")
  )
) {
  stop(
    "The RDS model does not contain a valid fitted XGBoost booster.",
    call. = FALSE
  )
}


# PORTABLE MODEL TEST -------------------------------------------------------

test_rows <- min(
  5L,
  nrow(traffic_recipe_valid)
)

test_predictions <- predict(
  model_fit_xgboost,
  new_data = traffic_recipe_valid[
    seq_len(test_rows),
    ,
    drop = FALSE
  ]
)


if (
  !".pred" %in% names(test_predictions) ||
  any(!is.finite(test_predictions$.pred))
) {
  stop(
    "Portable model prediction test failed.",
    call. = FALSE
  )
}


# PREPARE NON-COUNTER SCORING DATA ------------------------------------------

traff_tbl_all <- traff_tbl_all %>%
  dplyr::left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    )
  ) %>%
  dplyr::left_join(
    transactions_master %>%
      dplyr::rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )


# Resolve avg_traffic_day only if both the input and joined table
# contained that column.

if (
  "avg_traffic_day.x" %in% names(traff_tbl_all) &&
  "avg_traffic_day.y" %in% names(traff_tbl_all)
) {
  traff_tbl_all <- traff_tbl_all %>%
    dplyr::mutate(
      avg_traffic_day = dplyr::coalesce(
        avg_traffic_day.x,
        avg_traffic_day.y
      )
    ) %>%
    dplyr::select(
      -avg_traffic_day.x,
      -avg_traffic_day.y
    )
}


# Match production numeric missing-value handling.

numeric_columns <- vapply(
  traff_tbl_all,
  is.numeric,
  logical(1)
)

traff_tbl_all[numeric_columns][
  is.na(
    traff_tbl_all[numeric_columns]
  )
] <- 0


# Do not score non-counter rows with zero transactions.

traff_tbl_all_zeros <- traff_tbl_all %>%
  dplyr::filter(
    transactions_cnt == 0
  )

traff_tbl_all_to_score <- traff_tbl_all %>%
  dplyr::anti_join(
    traff_tbl_all_zeros,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )


if (nrow(traff_tbl_all_to_score) == 0) {
  stop(
    "No non-counter records are available for scoring.",
    call. = FALSE
  )
}


# BAKE AND SCORE ------------------------------------------------------------

traffic_recipe_impute <- traffic_recipe_prep %>%
  recipes::bake(
    new_data = traff_tbl_all_to_score
  )


imputed_predictions <- model_fit_xgboost %>%
  predict(
    new_data = traffic_recipe_impute
  )


if (
  nrow(imputed_predictions) !=
    nrow(traff_tbl_all_to_score) ||
  any(!is.finite(imputed_predictions$.pred))
) {
  stop(
    "The model returned invalid predictions.",
    call. = FALSE
  )
}


# Production model is trained on log(traffic_out + 1).
# Convert predictions back to the original traffic scale.

train_prediction_xg_missing <- imputed_predictions %>%
  dplyr::bind_cols(
    traff_tbl_all_to_score
  ) %>%
  dplyr::mutate(
    traffic_out = exp(.pred) - 1,
    complete_day_status = "imputed"
  ) %>%
  dplyr::select(
    -.pred
  )


# NORMALIZE DATE COLUMNS ----------------------------------------------------

date_columns <- c(
  "comp_date",
  "last_comp_date",
  "last_two_comp_date"
)

normalize_dates <- function(data) {
  columns <- intersect(
    date_columns,
    names(data)
  )

  data[columns] <- lapply(
    data[columns],
    as.Date
  )

  data
}


traff_tbl_all_w_missing_trans <-
  normalize_dates(
    traff_tbl_all_w_missing_trans
  )

traff_tbl_all_w_missing_no_trans <-
  normalize_dates(
    traff_tbl_all_w_missing_no_trans
  )

traff_tbl_all_zeros <-
  normalize_dates(
    traff_tbl_all_zeros
  )

train_prediction_xg_missing <-
  normalize_dates(
    train_prediction_xg_missing
  )


# BUILD COUNTER DATASETS ----------------------------------------------------

counter_scoreable <- traff_tbl_all_w_missing_trans %>%
  dplyr::left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    )
  ) %>%
  dplyr::left_join(
    transactions_master %>%
      dplyr::rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )


counter_zero <- traff_tbl_all_w_missing_no_trans %>%
  dplyr::left_join(
    avg_traffic_day,
    by = c(
      "banner",
      "channel",
      "trans_date"
    )
  ) %>%
  dplyr::left_join(
    transactions_master %>%
      dplyr::rename(
        total_sales = sales
      ),
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  )


# COMBINE COUNTER AND NON-COUNTER DATA --------------------------------------

traff_tbl_complete_missing_imputed <- dplyr::bind_rows(
  counter_scoreable,
  counter_zero,
  traff_tbl_all_zeros,
  train_prediction_xg_missing
)


if (nrow(traff_tbl_complete_missing_imputed) == 0) {
  stop(
    "The combined Imputed Traffic output is empty.",
    call. = FALSE
  )
}


rows_before_merch_net_join <- nrow(
  traff_tbl_complete_missing_imputed
)


# RESTORE PRODUCTION MERCHANDISE-NET LOGIC ---------------------------------
#
# Production performs this replacement only after predictions and all
# store populations have been combined.
#
# The model predictions remain unchanged.
# Final output sales and transactions are replaced by merchandise-net
# sales and merchandise-net transactions.

traff_tbl_complete_missing_imputed <-
  traff_tbl_complete_missing_imputed %>%
  dplyr::select(
    -dplyr::any_of(
      c(
        "merch_sales",
        "merch_transactions_cnt"
      )
    )
  ) %>%
  dplyr::left_join(
    merch_net_sales,
    by = c(
      "ssc_store_number",
      "trans_date"
    )
  ) %>%
  dplyr::mutate(
    transactions_cnt = merch_transactions_cnt,
    sales = merch_sales
  ) %>%
  dplyr::select(
    -merch_transactions_cnt,
    -merch_sales
  ) %>%
  dplyr::mutate(
    transactions_cnt = dplyr::if_else(
      is.na(transactions_cnt),
      0,
      transactions_cnt
    ),
    sales = dplyr::if_else(
      is.na(sales),
      0,
      sales
    )
  )


# FINAL OUTPUT VALIDATION ---------------------------------------------------

if (
  nrow(traff_tbl_complete_missing_imputed) !=
    rows_before_merch_net_join
) {
  stop(
    "The merchandise-net join changed the final row count. ",
    "Rows before join: ",
    rows_before_merch_net_join,
    "; rows after join: ",
    nrow(
      traff_tbl_complete_missing_imputed
    ),
    call. = FALSE
  )
}


if (
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$traffic_out
    )
  )
) {
  stop(
    "The final Imputed Traffic output contains ",
    "invalid traffic_out values.",
    call. = FALSE
  )
}


if (
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$transactions_cnt
    )
  ) ||
  any(
    !is.finite(
      traff_tbl_complete_missing_imputed$sales
    )
  )
) {
  stop(
    "The final Imputed Traffic output contains invalid ",
    "merchandise-net sales or transaction values.",
    call. = FALSE
  )
}


# SAVE FINAL OUTPUTS --------------------------------------------------------

final_output_rds <- file.path(
  rds_dir,
  "traff_tbl_complete_missing_imputed.rds"
)

final_output_csv <- file.path(
  output_dir,
  "traff_tbl_complete_missing_imputed_merch_pos_Q4_FY26.csv"
)


saveRDS(
  traff_tbl_complete_missing_imputed,
  final_output_rds
)

utils::write.csv(
  traff_tbl_complete_missing_imputed,
  final_output_csv,
  row.names = FALSE
)


# PREPARE VALIDATION NODE INPUTS --------------------------------------------

validation_input_dir <- file.path(
  output_dir,
  "validation_inputs"
)

dir.create(
  validation_input_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


train_prediction <- model_fit_xgboost %>%
  predict(
    new_data = traffic_recipe_train
  ) %>%
  dplyr::bind_cols(
    traffic_recipe_train
  )


train_prediction_valid <- model_fit_xgboost %>%
  predict(
    new_data = traffic_recipe_valid
  ) %>%
  dplyr::bind_cols(
    traffic_recipe_valid
  )


validation_outputs <- list(
  train_prediction = train_prediction,
  train_prediction_valid = train_prediction_valid,
  traffic_recipe_train = traffic_recipe_train,
  traffic_recipe_valid = traffic_recipe_valid,
  traffic_training = traffic_training,
  traffic_valid = traffic_valid,
  traff_tbl_complete_missing_imputed =
    traff_tbl_complete_missing_imputed,
  xgboost_best_params = xgboost_best_params,
  xgboost_tuned = xgboost_tuned
)


purrr::walk2(
  validation_outputs,
  file.path(
    validation_input_dir,
    paste0(
      names(validation_outputs),
      ".rds"
    )
  ),
  saveRDS
)


# COPY PIPELINE 1 VALIDATION INPUTS -----------------------------------------

pipeline1_population_files <- c(
  "traff_tbl_missing.rds",
  "traff_tbl_zero_trans.rds"
)

source_population_files <- file.path(
  pipeline1_dir,
  "rds",
  pipeline1_population_files
)


if (any(!file.exists(source_population_files))) {
  stop(
    "Pipeline 1 validation files are missing:\n",
    paste(
      source_population_files[
        !file.exists(source_population_files)
      ],
      collapse = "\n"
    ),
    call. = FALSE
  )
}


copy_results <- file.copy(
  from = source_population_files,
  to = file.path(
    validation_input_dir,
    pipeline1_population_files
  ),
  overwrite = TRUE
)


if (any(!copy_results)) {
  stop(
    "Failed to copy one or more Pipeline 1 validation files.",
    call. = FALSE
  )
}


# VALIDATE OUTPUT FILES -----------------------------------------------------

output_files <- c(
  model_tar_file,
  final_output_rds,
  final_output_csv,
  file.path(
    validation_input_dir,
    paste0(
      names(validation_outputs),
      ".rds"
    )
  ),
  file.path(
    validation_input_dir,
    pipeline1_population_files
  )
)


missing_output_files <- output_files[
  !file.exists(output_files)
]

if (length(missing_output_files) > 0) {
  stop(
    "Module 08 failed to create required outputs:\n",
    paste(
      missing_output_files,
      collapse = "\n"
    ),
    call. = FALSE
  )
}


empty_output_files <- output_files[
  file.info(output_files)$size <= 0
]

if (length(empty_output_files) > 0) {
  stop(
    "Module 08 created empty output files:\n",
    paste(
      empty_output_files,
      collapse = "\n"
    ),
    call. = FALSE
  )
}


# MODULE SUMMARY ------------------------------------------------------------

message(
  "MODULE 08 COMPLETE",
  "\nFinal rows: ",
  format(
    nrow(
      traff_tbl_complete_missing_imputed
    ),
    big.mark = ","
  ),
  "\nFinal columns: ",
  ncol(
    traff_tbl_complete_missing_imputed
  ),
  "\nCounter scoreable rows: ",
  format(
    nrow(counter_scoreable),
    big.mark = ","
  ),
  "\nCounter zero-transaction rows: ",
  format(
    nrow(counter_zero),
    big.mark = ","
  ),
  "\nNon-counter scored rows: ",
  format(
    nrow(train_prediction_xg_missing),
    big.mark = ","
  ),
  "\nNon-counter zero-transaction rows: ",
  format(
    nrow(traff_tbl_all_zeros),
    big.mark = ","
  ),
  "\nMerchandise-net rows: ",
  format(
    nrow(merch_net_sales),
    big.mark = ","
  ),
  "\nPortable model test rows: ",
  test_rows,
  "\nModel package: ",
  model_tar_file,
  "\nFinal CSV: ",
  final_output_csv,
  "\nFinal RDS: ",
  final_output_rds,
  "\nValidation inputs: ",
  validation_input_dir
)
