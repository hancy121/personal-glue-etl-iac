
# ============================================================
# CODE 1 VALIDATION AND MONITORING REPORT
# File: Code/09_model_validation.R
# ============================================================

source("00_packages_and_configuration.R", local = TRUE)

print("CODE_1_VALIDATION_STARTED")


# CONFIGURATION ------------------------------------------------------------

model_file <- file.path(
  model_dir,
  "official_missing_days_model_merch_Q4_2026.rds"
)

recipe_file <- file.path(
  model_dir,
  "missing_days_recipe_prep.rds"
)

tuning_file <- file.path(rds_dir, "xgboost_tuned.rds")

best_parameters_file <- file.path(
  rds_dir,
  "xgboost_best_params.rds"
)

prediction_file <- file.path(
  output_dir,
  "traff_tbl_all_w_missing_merch_2.1.26_w_FY26.csv"
)

validation_report_file <- file.path(
  validation_dir,
  "model1_performance_validation_report.xlsx"
)

validation_csv_file <- file.path(
  validation_dir,
  "model1_performance_validation_summary.csv"
)

dir.create(
  validation_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# HELPERS ------------------------------------------------------------------

safe_read_rds <- function(path) {
  tryCatch(
    readRDS(path),
    error = function(e) NULL
  )
}

safe_nrow <- function(x) {
  if (is.null(x)) {
    return(NA_real_)
  }

  tryCatch(nrow(x), error = function(e) NA_real_)
}

safe_count <- function(x) {
  tryCatch(
    sum(x, na.rm = TRUE),
    error = function(e) NA_real_
  )
}

safe_percentage <- function(numerator, denominator) {

  if (
    length(numerator) == 0 ||
    length(denominator) == 0
  ) {
    return(NA_real_)
  }

  result <- numerator / denominator * 100

  bad <- is.na(numerator) |
    is.na(denominator) |
    !is.finite(numerator) |
    !is.finite(denominator) |
    denominator <= 0

  result[bad] <- NA_real_

  result
}

format_value <- function(x, type = "decimal", digits = 6) {

  if (length(x) == 0) {
    return("Not Available")
  }

  vapply(
    x,
    function(value) {

      if (is.na(value) || !is.finite(value)) {
        return("Not Available")
      }

      if (type == "count") {
        return(
          format(
            value,
            big.mark = ",",
            scientific = FALSE,
            trim = TRUE
          )
        )
      }

      if (type == "percent") {
        return(paste0(round(value, 4), "%"))
      }

      format(
        round(value, digits),
        scientific = FALSE,
        trim = TRUE
      )
    },
    character(1)
  )
}

format_count <- function(x) {
  format_value(x, "count")
}

format_percentage <- function(x) {
  format_value(x, "percent")
}

format_decimal <- function(x, digits = 6) {
  format_value(x, "decimal", digits)
}

find_first_column <- function(data, candidates) {

  if (is.null(data)) {
    return(NA_character_)
  }

  found <- candidates[candidates %in% names(data)]

  if (length(found) == 0) {
    NA_character_
  } else {
    found[[1]]
  }
}

find_first_prefix_column <- function(data, prefix) {

  if (is.null(data)) {
    return(NA_character_)
  }

  found <- grep(
    paste0("^", prefix),
    names(data),
    value = TRUE
  )

  if (length(found) == 0) {
    NA_character_
  } else {
    found[[1]]
  }
}

artifact_status <- function(x) {
  if (isTRUE(x)) "GREEN" else "RED"
}

row_count_status <- function(x) {
  if (is.na(x)) {
    "NOT RUN"
  } else if (x > 0) {
    "GREEN"
  } else {
    "RED"
  }
}

zero_status <- function(x) {
  if (is.na(x)) {
    "NOT RUN"
  } else if (x == 0) {
    "GREEN"
  } else {
    "RED"
  }
}

zero_with_amber_status <- function(count_value, total_rows) {

  if (
    is.na(count_value) ||
    is.na(total_rows) ||
    total_rows <= 0
  ) {
    return("NOT RUN")
  }

  if (count_value == 0) {
    return("GREEN")
  }

  rate <- safe_percentage(count_value, total_rows)

  if (!is.na(rate) && rate <= 0.1) {
    "AMBER"
  } else {
    "RED"
  }
}

performance_status <- function(x) {

  if (is.na(x)) {
    return("NOT RUN")
  }

  if (x < 10) {
    "GREEN"
  } else if (x <= 20) {
    "AMBER"
  } else {
    "RED"
  }
}

psi_status <- function(x) {

  if (is.na(x)) {
    return("NOT RUN")
  }

  if (x < 0.10) {
    "GREEN"
  } else if (x <= 0.25) {
    "AMBER"
  } else {
    "RED"
  }
}

calculate_error_degradation <- function(train_value, valid_value) {

  result <- (valid_value - train_value) /
    train_value * 100

  bad <- is.na(train_value) |
    is.na(valid_value) |
    !is.finite(train_value) |
    !is.finite(valid_value) |
    train_value == 0

  result[bad] <- NA_real_

  result
}

calculate_rsq_reduction <- function(train_value, valid_value) {

  result <- (train_value - valid_value) /
    train_value * 100

  bad <- is.na(train_value) |
    is.na(valid_value) |
    !is.finite(train_value) |
    !is.finite(valid_value) |
    train_value == 0

  result[bad] <- NA_real_

  result
}

calculate_single_scale_metrics <- function(truth, estimate) {

  valid <- is.finite(truth) & is.finite(estimate)

  truth <- truth[valid]
  estimate <- estimate[valid]

  if (length(truth) == 0) {
    return(
      tibble(
        mse = NA_real_,
        rmse = NA_real_,
        mae = NA_real_,
        rsq = NA_real_
      )
    )
  }

  se <- (truth - estimate)^2

  tss <- sum((truth - mean(truth))^2)

  tibble(
    mse = mean(se),
    rmse = sqrt(mean(se)),
    mae = mean(abs(truth - estimate)),
    rsq = if (
      length(unique(truth)) > 1 && tss > 0
    ) {
      1 - sum(se) / tss
    } else {
      NA_real_
    }
  )
}

calculate_model_metrics <- function(model, data) {

  blank <- tibble(
    Scale = c("Log Scale", "Traffic Scale"),
    mse = NA_real_,
    rmse = NA_real_,
    mae = NA_real_,
    rsq = NA_real_
  )

  if (
    is.null(model) ||
    is.null(data) ||
    nrow(data) == 0 ||
    !"traffic_out" %in% names(data)
  ) {
    return(blank)
  }

  pred <- tryCatch(
    predict(model, new_data = data),
    error = function(e) NULL
  )

  if (
    is.null(pred) ||
    !".pred" %in% names(pred)
  ) {
    return(blank)
  }

  truth_log <- as.numeric(data$traffic_out)
  pred_log <- as.numeric(pred$.pred)

  bind_rows(
    calculate_single_scale_metrics(
      truth_log,
      pred_log
    ) %>%
      mutate(Scale = "Log Scale", .before = 1),

    calculate_single_scale_metrics(
      expm1(truth_log),
      expm1(pred_log)
    ) %>%
      mutate(Scale = "Traffic Scale", .before = 1)
  )
}

calculate_psi <- function(reference, current, bins = 10) {

  reference <- suppressWarnings(as.numeric(reference))
  current <- suppressWarnings(as.numeric(current))

  ref_missing <- mean(!is.finite(reference))
  cur_missing <- mean(!is.finite(current))

  ref <- reference[is.finite(reference)]
  cur <- current[is.finite(current)]

  if (length(ref) == 0 || length(cur) == 0) {
    return(NA_real_)
  }

  breaks <- unique(
    quantile(
      ref,
      probs = seq(0, 1, length.out = bins + 1),
      na.rm = TRUE,
      type = 7
    )
  )

  eps <- 1e-6

  if (length(breaks) < 3) {

    ref_p <- c(1 - ref_missing, ref_missing)
    cur_p <- c(1 - cur_missing, cur_missing)

  } else {

    breaks[1] <- -Inf
    breaks[length(breaks)] <- Inf

    ref_bin <- cut(
      ref,
      breaks,
      include.lowest = TRUE
    )

    cur_bin <- cut(
      cur,
      breaks,
      include.lowest = TRUE
    )

    lev <- levels(ref_bin)

    ref_p <- c(
      as.numeric(table(factor(ref_bin, levels = lev))) /
        length(reference),
      ref_missing
    )

    cur_p <- c(
      as.numeric(table(factor(cur_bin, levels = lev))) /
        length(current),
      cur_missing
    )
  }

  ref_p <- pmax(ref_p, eps)
  cur_p <- pmax(cur_p, eps)

  sum(
    (cur_p - ref_p) * log(cur_p / ref_p)
  )
}

calculate_feature_psi <- function(
  reference_data,
  current_data,
  column_name
) {

  if (
    is.null(reference_data) ||
    is.null(current_data) ||
    is.na(column_name) ||
    !column_name %in% names(reference_data) ||
    !column_name %in% names(current_data)
  ) {
    return(NA_real_)
  }

  calculate_psi(
    reference_data[[column_name]],
    current_data[[column_name]]
  )
}

add_validation <- function(
  report,
  validation_group,
  validation_check,
  feature_dataset,
  result,
  threshold,
  rag,
  business_meaning,
  action_required
) {

  bind_rows(
    report,
    tibble(
      `Validation Group` = validation_group,
      `Validation Check` = validation_check,
      `Feature / Dataset` = feature_dataset,
      Result = result,
      Threshold = threshold,
      RAG = rag,
      `Business Meaning` = business_meaning,
      `Action Required` = action_required
    )
  )
}


# LOAD DATA AND ARTIFACTS --------------------------------------------------

traffic_recipe_train <- safe_read_rds(
  file.path(rds_dir, "traffic_recipe_train.rds")
)

traffic_recipe_valid <- safe_read_rds(
  file.path(rds_dir, "traffic_recipe_valid.rds")
)

traffic_training <- safe_read_rds(
  file.path(rds_dir, "traffic_training.rds")
)

traffic_valid <- safe_read_rds(
  file.path(rds_dir, "traffic_valid.rds")
)

traff_tbl_missing <- safe_read_rds(
  file.path(rds_dir, "traff_tbl_missing.rds")
)

traff_tbl_complete <- safe_read_rds(
  file.path(rds_dir, "traff_tbl_complete.rds")
)

traff_tbl_zero_trans <- safe_read_rds(
  file.path(rds_dir, "traff_tbl_zero_trans.rds")
)


# LOAD RDS MODEL -----------------------------------------------------------

model_exists <- file.exists(model_file)
recipe_exists <- file.exists(recipe_file)
tuning_exists <- file.exists(tuning_file)
best_parameters_exist <- file.exists(best_parameters_file)

final_model <- if (model_exists) {
  safe_read_rds(model_file)
} else {
  NULL
}

saved_recipe <- if (recipe_exists) {
  safe_read_rds(recipe_file)
} else {
  NULL
}


# RDS MODEL VALIDATION -----------------------------------------------------

rds_model_prediction_passed <- FALSE
rds_prediction_difference <- NA_real_

if (
  model_exists &&
  !is.null(final_model) &&
  !is.null(traffic_recipe_valid) &&
  nrow(traffic_recipe_valid) > 0
) {

  tryCatch({

    # Reload the saved RDS model independently.
    reloaded_model <- readRDS(model_file)

    # Predictions from the model already loaded above.
    original_predictions <- predict(
      final_model,
      new_data = traffic_recipe_valid
    )$.pred

    # Predictions from the independently reloaded RDS model.
    reloaded_predictions <- predict(
      reloaded_model,
      new_data = traffic_recipe_valid
    )$.pred

    rds_prediction_difference <- max(
      abs(
        original_predictions - reloaded_predictions
      ),
      na.rm = TRUE
    )

    rds_model_prediction_passed <-
      inherits(reloaded_model, "model_fit") &&
      length(reloaded_predictions) ==
        nrow(traffic_recipe_valid) &&
      all(is.finite(reloaded_predictions)) &&
      is.finite(rds_prediction_difference) &&
      rds_prediction_difference < 1e-6

  }, error = function(e) {

    message(
      "RDS model validation failed: ",
      conditionMessage(e)
    )

  })
}


# FINAL OUTPUT -------------------------------------------------------------

prediction_file_exists <- file.exists(prediction_file)

scored_tbl <- if (prediction_file_exists) {
  tryCatch(
    read.csv(
      prediction_file,
      stringsAsFactors = FALSE
    ),
    error = function(e) NULL
  )
} else {
  NULL
}

output_readable <- !is.null(scored_tbl)

output_rows <- safe_nrow(scored_tbl)

training_rows <- safe_nrow(traffic_recipe_train)
validation_rows <- safe_nrow(traffic_recipe_valid)

original_training_rows <- safe_nrow(traffic_training)
original_validation_rows <- safe_nrow(traffic_valid)

store_column <- find_first_column(
  scored_tbl,
  c("ssc_store_number", "store_number")
)

date_column <- find_first_column(
  scored_tbl,
  c("trans_date", "date")
)

traffic_column <- find_first_column(
  scored_tbl,
  "traffic_out"
)

transaction_column <- find_first_column(
  scored_tbl,
  "transactions_cnt"
)

status_column <- find_first_column(
  scored_tbl,
  c("complete_day_status", "status")
)

missing_key_count <- NA_real_
duplicate_store_date_count <- NA_real_
missing_traffic_count <- NA_real_
infinite_traffic_count <- NA_real_
negative_traffic_count <- NA_real_
negative_transaction_count <- NA_real_

invalid_status_count <- NA_real_
complete_count <- NA_real_
complete_zero_count <- NA_real_
missing_status_count <- NA_real_

reconciliation_difference <- NA_real_


if (output_readable) {

  if (
    !is.na(store_column) &&
    !is.na(date_column)
  ) {

    store_values <- trimws(
      as.character(scored_tbl[[store_column]])
    )

    date_values <- trimws(
      as.character(scored_tbl[[date_column]])
    )

    missing_key_count <- safe_count(
      is.na(scored_tbl[[store_column]]) |
        store_values == "" |
        is.na(scored_tbl[[date_column]]) |
        date_values == ""
    )

    duplicate_store_date_count <- scored_tbl %>%
      filter(
        !is.na(.data[[store_column]]),
        !is.na(.data[[date_column]])
      ) %>%
      count(
        .data[[store_column]],
        .data[[date_column]],
        name = "row_count"
      ) %>%
      filter(row_count > 1) %>%
      summarise(
        value = sum(row_count - 1),
        .groups = "drop"
      ) %>%
      pull(value)

    if (
      length(duplicate_store_date_count) == 0 ||
      is.na(duplicate_store_date_count)
    ) {
      duplicate_store_date_count <- 0
    }
  }

  if (!is.na(traffic_column)) {

    x <- suppressWarnings(
      as.numeric(scored_tbl[[traffic_column]])
    )

    missing_traffic_count <- safe_count(is.na(x))
    infinite_traffic_count <- safe_count(is.infinite(x))
    negative_traffic_count <- safe_count(x < 0)
  }

  if (!is.na(transaction_column)) {

    x <- suppressWarnings(
      as.numeric(scored_tbl[[transaction_column]])
    )

    negative_transaction_count <- safe_count(x < 0)
  }

  if (!is.na(status_column)) {

    x <- trimws(
      as.character(scored_tbl[[status_column]])
    )

    allowed <- c(
      "complete",
      "complete_zero",
      "missing"
    )

    invalid_status_count <- safe_count(
      is.na(x) |
        x == "" |
        !x %in% allowed
    )

    complete_count <- safe_count(x == "complete")
    complete_zero_count <- safe_count(x == "complete_zero")
    missing_status_count <- safe_count(x == "missing")

    reconciliation_difference <- output_rows -
      sum(
        complete_count,
        complete_zero_count,
        missing_status_count,
        na.rm = TRUE
      )
  }
}


# POPULATIONS AND LEAKAGE --------------------------------------------------

missing_day_count <- safe_nrow(traff_tbl_missing)
complete_day_count <- safe_nrow(traff_tbl_complete)
zero_transaction_count <- safe_nrow(traff_tbl_zero_trans)

missing_day_rate <- safe_percentage(
  missing_day_count,
  output_rows
)

complete_day_rate <- safe_percentage(
  complete_day_count,
  output_rows
)

zero_transaction_rate <- safe_percentage(
  zero_transaction_count,
  output_rows
)

missing_population_difference <- if (
  !is.na(missing_day_count) &&
  !is.na(missing_status_count)
) {
  missing_status_count - missing_day_count
} else {
  NA_real_
}

zero_population_difference <- if (
  !is.na(zero_transaction_count) &&
  !is.na(complete_zero_count)
) {
  complete_zero_count - zero_transaction_count
} else {
  NA_real_
}

zero_rows_in_training <- if (
  !is.null(traffic_training) &&
  "transactions_cnt" %in% names(traffic_training)
) {
  safe_count(traffic_training$transactions_cnt == 0)
} else {
  NA_real_
}

invalid_complete_training_rows <- if (
  !is.null(traffic_training) &&
  all(
    c("transactions_cnt", "traffic_out") %in%
      names(traffic_training)
  )
) {
  safe_count(
    traffic_training$transactions_cnt >
      traffic_training$traffic_out
  )
} else {
  NA_real_
}

overlapping_record_count <- if (
  !is.null(traffic_training) &&
  !is.null(traffic_valid) &&
  "record" %in% names(traffic_training) &&
  "record" %in% names(traffic_valid)
) {
  length(
    intersect(
      traffic_training$record,
      traffic_valid$record
    )
  )
} else {
  NA_real_
}

overlapping_store_date_count <- if (
  !is.null(traffic_training) &&
  !is.null(traffic_valid) &&
  all(
    c("ssc_store_number", "trans_date") %in%
      names(traffic_training)
  ) &&
  all(
    c("ssc_store_number", "trans_date") %in%
      names(traffic_valid)
  )
) {

  a <- traffic_training %>%
    transmute(
      store = as.character(ssc_store_number),
      date = as.character(trans_date)
    ) %>%
    distinct()

  b <- traffic_valid %>%
    transmute(
      store = as.character(ssc_store_number),
      date = as.character(trans_date)
    ) %>%
    distinct()

  nrow(
    inner_join(
      a,
      b,
      by = c("store", "date")
    )
  )

} else {
  NA_real_
}


# MODEL ACCURACY ----------------------------------------------------------

training_metrics <- calculate_model_metrics(
  final_model,
  traffic_recipe_train
)

validation_metrics <- calculate_model_metrics(
  final_model,
  traffic_recipe_valid
)

model_accuracy_tbl <- training_metrics %>%
  rename(
    Training_MSE = mse,
    Training_RMSE = rmse,
    Training_MAE = mae,
    Training_R_Squared = rsq
  ) %>%
  left_join(
    validation_metrics %>%
      rename(
        Validation_MSE = mse,
        Validation_RMSE = rmse,
        Validation_MAE = mae,
        Validation_R_Squared = rsq
      ),
    by = "Scale"
  ) %>%
  mutate(
    MSE_Change_Percent = calculate_error_degradation(
      Training_MSE,
      Validation_MSE
    ),

    RMSE_Change_Percent = calculate_error_degradation(
      Training_RMSE,
      Validation_RMSE
    ),

    MAE_Change_Percent = calculate_error_degradation(
      Training_MAE,
      Validation_MAE
    ),

    R_Squared_Reduction_Percent = calculate_rsq_reduction(
      Training_R_Squared,
      Validation_R_Squared
    ),

    MSE_RAG = case_when(
      is.na(MSE_Change_Percent) ~ "NOT RUN",
      MSE_Change_Percent < 10 ~ "GREEN",
      MSE_Change_Percent <= 20 ~ "AMBER",
      TRUE ~ "RED"
    ),

    RMSE_RAG = case_when(
      is.na(RMSE_Change_Percent) ~ "NOT RUN",
      RMSE_Change_Percent < 10 ~ "GREEN",
      RMSE_Change_Percent <= 20 ~ "AMBER",
      TRUE ~ "RED"
    ),

    MAE_RAG = case_when(
      is.na(MAE_Change_Percent) ~ "NOT RUN",
      MAE_Change_Percent < 10 ~ "GREEN",
      MAE_Change_Percent <= 20 ~ "AMBER",
      TRUE ~ "RED"
    ),

    R_Squared_RAG = case_when(
      is.na(R_Squared_Reduction_Percent) ~ "NOT RUN",
      R_Squared_Reduction_Percent < 10 ~ "GREEN",
      R_Squared_Reduction_Percent <= 20 ~ "AMBER",
      TRUE ~ "RED"
    )
  )

log_metrics <- model_accuracy_tbl %>%
  filter(Scale == "Log Scale")

traffic_metrics <- model_accuracy_tbl %>%
  filter(Scale == "Traffic Scale")


# FEATURE PSI -------------------------------------------------------------

lag7_col <- find_first_prefix_column(
  traffic_recipe_train,
  "lag7_zero_ind_"
)

feature_psi_tbl <- tibble(
  Feature = c(
    "transactions_cnt",
    "avg_traffic_date",
    "avg_traffic_dow",
    ifelse(
      is.na(lag7_col),
      "lag7_zero_ind",
      lag7_col
    )
  ),

  Comparison = "Training Sample vs Validation Sample",

  PSI = c(
    calculate_feature_psi(
      traffic_recipe_train,
      traffic_recipe_valid,
      "transactions_cnt"
    ),

    calculate_feature_psi(
      traffic_recipe_train,
      traffic_recipe_valid,
      "avg_traffic_date"
    ),

    calculate_feature_psi(
      traffic_recipe_train,
      traffic_recipe_valid,
      "avg_traffic_dow"
    ),

    calculate_feature_psi(
      traffic_recipe_train,
      traffic_recipe_valid,
      lag7_col
    )
  )
) %>%
  mutate(
    `RAG Result` = vapply(
      PSI,
      psi_status,
      character(1)
    )
  )


# RAG VALUES --------------------------------------------------------------

model_artifact_rag <- artifact_status(model_exists)

recipe_artifact_rag <- artifact_status(recipe_exists)

rds_prediction_rag <- artifact_status(
  rds_model_prediction_passed
)

tuning_artifact_rag <- artifact_status(tuning_exists)

best_parameters_rag <- artifact_status(
  best_parameters_exist
)

output_file_rag <- artifact_status(
  prediction_file_exists && output_readable
)

duplicate_rag <- zero_with_amber_status(
  duplicate_store_date_count,
  output_rows
)

missing_key_rag <- zero_with_amber_status(
  missing_key_count,
  output_rows
)

negative_traffic_rag <- zero_with_amber_status(
  negative_traffic_count,
  output_rows
)

negative_transaction_rag <- zero_with_amber_status(
  negative_transaction_count,
  output_rows
)

missing_traffic_rag <- zero_with_amber_status(
  missing_traffic_count,
  output_rows
)

infinite_traffic_rag <- zero_with_amber_status(
  infinite_traffic_count,
  output_rows
)

invalid_status_rag <- zero_with_amber_status(
  invalid_status_count,
  output_rows
)


# VALIDATION MATRIX -------------------------------------------------------

report <- tibble()

add <- function(
  group,
  check,
  feature,
  result,
  threshold,
  rag,
  meaning,
  action
) {

  report <<- add_validation(
    report,
    group,
    check,
    feature,
    result,
    threshold,
    rag,
    meaning,
    action
  )
}


# MODEL ACCURACY

add(
  "Model Accuracy",
  "Training RMSE - Log Scale",
  "traffic_out",
  format_decimal(log_metrics$Training_RMSE),
  "Informational",
  ifelse(
    is.na(log_metrics$Training_RMSE),
    "NOT RUN",
    "GREEN"
  ),
  "Training error on the log target scale.",
  "Review material changes from prior runs."
)

add(
  "Model Accuracy",
  "Validation RMSE - Log Scale",
  "traffic_out",
  format_decimal(log_metrics$Validation_RMSE),
  "Informational",
  ifelse(
    is.na(log_metrics$Validation_RMSE),
    "NOT RUN",
    "GREEN"
  ),
  "Validation error on the log target scale.",
  "Review material changes from prior runs."
)

add(
  "Model Accuracy",
  "Training MAE - Traffic Scale",
  "traffic_out",
  format_decimal(traffic_metrics$Training_MAE),
  "Informational",
  ifelse(
    is.na(traffic_metrics$Training_MAE),
    "NOT RUN",
    "GREEN"
  ),
  "Average training error in traffic units.",
  "Review material changes."
)

add(
  "Model Accuracy",
  "Validation MAE - Traffic Scale",
  "traffic_out",
  format_decimal(traffic_metrics$Validation_MAE),
  "Informational",
  ifelse(
    is.na(traffic_metrics$Validation_MAE),
    "NOT RUN",
    "GREEN"
  ),
  "Average validation error in traffic units.",
  "Review material changes."
)

add(
  "Model Accuracy",
  "Training R-Squared - Traffic Scale",
  "traffic_out",
  format_decimal(traffic_metrics$Training_R_Squared),
  "Informational",
  ifelse(
    is.na(traffic_metrics$Training_R_Squared),
    "NOT RUN",
    "GREEN"
  ),
  "Training explained variance.",
  "Review material changes."
)

add(
  "Model Accuracy",
  "Validation R-Squared - Traffic Scale",
  "traffic_out",
  format_decimal(traffic_metrics$Validation_R_Squared),
  "Informational",
  ifelse(
    is.na(traffic_metrics$Validation_R_Squared),
    "NOT RUN",
    "GREEN"
  ),
  "Validation explained variance.",
  "Review material changes."
)

add(
  "Model Performance",
  "RMSE Degradation - Traffic Scale",
  "traffic_out",
  format_percentage(traffic_metrics$RMSE_Change_Percent),
  "<10 Green | 10-20 Amber | >20 Red",
  traffic_metrics$RMSE_RAG,
  "Validation versus training RMSE.",
  "Review overfitting when AMBER or RED."
)

add(
  "Model Performance",
  "MAE Degradation - Traffic Scale",
  "traffic_out",
  format_percentage(traffic_metrics$MAE_Change_Percent),
  "<10 Green | 10-20 Amber | >20 Red",
  traffic_metrics$MAE_RAG,
  "Validation versus training MAE.",
  "Review overfitting when AMBER or RED."
)

add(
  "Model Performance",
  "R-Squared Reduction - Traffic Scale",
  "traffic_out",
  format_percentage(traffic_metrics$R_Squared_Reduction_Percent),
  "<10 Green | 10-20 Amber | >20 Red",
  traffic_metrics$R_Squared_RAG,
  "Validation versus training R-squared.",
  "Review overfitting when AMBER or RED."
)

add(
  "Model Accuracy",
  "Classification Metrics Applicability",
  "F1 Score / Accuracy",
  "Not Applicable",
  "Regression Model",
  "GREEN",
  "Code 1 predicts numeric traffic.",
  "No action required."
)


# PIPELINE VALIDATION

add(
  "Pipeline Validation",
  "Final RDS Model Artifact",
  basename(model_file),
  ifelse(model_exists, "Exists", "Missing"),
  "Must Exist",
  model_artifact_rag,
  "Confirms the RDS model was created.",
  "Rerun Module 07 if missing."
)

add(
  "Pipeline Validation",
  "Prepared Recipe Artifact",
  basename(recipe_file),
  ifelse(recipe_exists, "Exists", "Missing"),
  "Must Exist",
  recipe_artifact_rag,
  "Confirms the prepared preprocessing recipe exists.",
  "Rerun Module 07 if missing."
)

add(
  "Pipeline Validation",
  "RDS Model Reload Prediction Test",
  basename(model_file),
  ifelse(
    rds_model_prediction_passed,
    paste0(
      "Passed; max difference=",
      format_decimal(rds_prediction_difference, 10)
    ),
    "Failed"
  ),
  "Must Pass; difference < 0.000001",
  rds_prediction_rag,
  "Checks that the saved RDS model can be reloaded and produces consistent predictions.",
  "Review RDS serialization, model dependencies or feature compatibility."
)

add(
  "Pipeline Validation",
  "Tuning Artifact",
  basename(tuning_file),
  ifelse(tuning_exists, "Exists", "Missing"),
  "Must Exist",
  tuning_artifact_rag,
  "Confirms tuning results exist.",
  "Rerun Module 07 if missing."
)

add(
  "Pipeline Validation",
  "Best Parameters Artifact",
  basename(best_parameters_file),
  ifelse(
    best_parameters_exist,
    "Exists",
    "Missing"
  ),
  "Must Exist",
  best_parameters_rag,
  "Confirms selected parameters exist.",
  "Rerun Module 07 if missing."
)


# DATA QUALITY

add(
  "Data Quality",
  "Training Dataset Row Count",
  "traffic_recipe_train",
  format_count(training_rows),
  "Expected 50,000",
  ifelse(
    !is.na(training_rows) && training_rows == 50000,
    "GREEN",
    row_count_status(training_rows)
  ),
  "Training sample size.",
  "Review Module 06 sampling."
)

add(
  "Data Quality",
  "Validation Dataset Row Count",
  "traffic_recipe_valid",
  format_count(validation_rows),
  "Expected 10,000",
  ifelse(
    !is.na(validation_rows) && validation_rows == 10000,
    "GREEN",
    row_count_status(validation_rows)
  ),
  "Validation sample size.",
  "Review Module 06 sampling."
)

add(
  "Data Quality",
  "Original Training Population",
  "traffic_training",
  format_count(original_training_rows),
  "Row Count > 0",
  row_count_status(original_training_rows),
  "Unbaked training population exists.",
  "Review Module 06."
)

add(
  "Data Quality",
  "Original Validation Population",
  "traffic_valid",
  format_count(original_validation_rows),
  "Row Count > 0",
  row_count_status(original_validation_rows),
  "Unbaked validation population exists.",
  "Review Module 06."
)

key_label <- paste(
  ifelse(is.na(store_column), "ssc_store_number", store_column),
  "+",
  ifelse(is.na(date_column), "trans_date", date_column)
)

add(
  "Data Quality",
  "Duplicate Store-Date Records",
  key_label,
  format_count(duplicate_store_date_count),
  "Must Be 0",
  duplicate_rag,
  "Final business key should be unique.",
  "Review source and location joins."
)

add(
  "Data Quality",
  "Missing Business Keys",
  key_label,
  format_count(missing_key_count),
  "Must Be 0",
  missing_key_rag,
  "Store and date should be populated.",
  "Correct missing keys."
)

add(
  "Data Quality",
  "Negative Traffic Values",
  "traffic_out",
  format_count(negative_traffic_count),
  "Must Be 0",
  negative_traffic_rag,
  "Inverse transformation can produce values between -1 and 0.",
  "Review controlled clipping change if needed."
)

add(
  "Data Quality",
  "Negative Transaction Values",
  "transactions_cnt",
  format_count(negative_transaction_count),
  "Must Be 0",
  negative_transaction_rag,
  "Transactions should not be negative.",
  "Review transaction correction."
)


# POPULATION VALIDATION

add(
  "Population Validation",
  "Missing Day Population",
  "traff_tbl_missing",
  paste0(
    format_count(missing_day_count),
    " rows (",
    format_percentage(missing_day_rate),
    ")"
  ),
  "Population Available",
  row_count_status(missing_day_count),
  "Rows requiring prediction.",
  "Review material changes."
)

add(
  "Population Validation",
  "Complete Day Population",
  "traff_tbl_complete",
  paste0(
    format_count(complete_day_count),
    " rows (",
    format_percentage(complete_day_rate),
    ")"
  ),
  "Population Available",
  row_count_status(complete_day_count),
  "Observed complete rows.",
  "Review material changes."
)

add(
  "Population Validation",
  "Zero Transaction Population",
  "traff_tbl_zero_trans",
  paste0(
    format_count(zero_transaction_count),
    " rows (",
    format_percentage(zero_transaction_rate),
    ")"
  ),
  "Population Available",
  row_count_status(zero_transaction_count),
  "Rows excluded from training.",
  "Review material changes."
)

add(
  "Population Validation",
  "Missing Population Reconciliation",
  "missing status",
  format_count(missing_population_difference),
  "Must Be 0",
  zero_status(missing_population_difference),
  "Missing input and output counts should agree.",
  "Review Module 08 binding."
)

add(
  "Population Validation",
  "Zero Population Reconciliation",
  "complete_zero status",
  format_count(zero_population_difference),
  "Must Be 0",
  zero_status(zero_population_difference),
  "Zero-transaction counts should agree.",
  "Review Module 08 binding."
)

add(
  "Population Validation",
  "Zero Transaction Rows In Training",
  "traffic_training",
  format_count(zero_rows_in_training),
  "Must Be 0",
  zero_status(zero_rows_in_training),
  "Zero rows must be excluded.",
  "Correct Module 06 classification."
)

add(
  "Population Validation",
  "Missing-Day Rows In Training",
  "traffic_training",
  format_count(invalid_complete_training_rows),
  "Must Be 0",
  zero_status(invalid_complete_training_rows),
  "Missing-day rows must be excluded.",
  "Correct Module 06 classification."
)


# DATA LEAKAGE

add(
  "Data Leakage",
  "Train Validation Record Overlap",
  "record",
  format_count(overlapping_record_count),
  "Must Be 0",
  zero_status(overlapping_record_count),
  "Same source record must not appear in both.",
  "Correct split if needed."
)

add(
  "Data Leakage",
  "Train Validation Store-Date Overlap",
  "store + date",
  format_count(overlapping_store_date_count),
  "Must Be 0",
  zero_status(overlapping_store_date_count),
  "Same business row should not appear in both.",
  "Correct duplicates or split."
)


# FEATURE STABILITY

for (i in seq_len(nrow(feature_psi_tbl))) {

  add(
    "Feature Stability",
    paste(
      "Training vs Validation PSI:",
      feature_psi_tbl$Feature[i]
    ),
    feature_psi_tbl$Feature[i],
    format_decimal(feature_psi_tbl$PSI[i]),
    "<0.10 Green | 0.10-0.25 Amber | >0.25 Red",
    feature_psi_tbl$`RAG Result`[i],
    "Training-to-validation distribution stability.",
    "Review AMBER or RED differences."
  )
}

add(
  "Feature Drift",
  "Previous Production Run Comparison",
  "All Model Features",
  "Previous production baseline not supplied",
  "Previous run required",
  "NOT RUN",
  "True drift requires a prior baseline.",
  "Provide a prior production baseline."
)


# OUTPUT VALIDATION

add(
  "Output Validation",
  "Prediction Output File",
  basename(prediction_file),
  ifelse(
    prediction_file_exists && output_readable,
    "Exists and Readable",
    "Missing or Unreadable"
  ),
  "Must Exist",
  output_file_rag,
  "Confirms final output exists.",
  "Rerun Module 08 if missing."
)

add(
  "Output Validation",
  "Final Output Row Count",
  basename(prediction_file),
  format_count(output_rows),
  "Row Count > 0",
  row_count_status(output_rows),
  "Final output contains records.",
  "Review Module 08."
)

add(
  "Output Validation",
  "Missing Traffic Values",
  "traffic_out",
  format_count(missing_traffic_count),
  "Must Be 0",
  missing_traffic_rag,
  "All rows need traffic.",
  "Investigate unscored rows."
)

add(
  "Output Validation",
  "Infinite Traffic Values",
  "traffic_out",
  format_count(infinite_traffic_count),
  "Must Be 0",
  infinite_traffic_rag,
  "Traffic must be finite.",
  "Review transformations."
)

add(
  "Output Validation",
  "Invalid Status Values",
  "complete_day_status",
  format_count(invalid_status_count),
  "Must Be 0",
  invalid_status_rag,
  "Statuses must be valid.",
  "Correct Module 08 status assignment."
)

add(
  "Output Validation",
  "Output Status Reconciliation",
  "complete + complete_zero + missing",
  format_count(reconciliation_difference),
  "Must Be 0",
  zero_status(reconciliation_difference),
  "Status counts must reconcile.",
  "Investigate status differences."
)


# OVERALL RAG -------------------------------------------------------------

completed_rag <- report$RAG[
  report$RAG %in% c("GREEN", "AMBER", "RED")
]

overall_rag <- if (
  any(completed_rag == "RED")
) {
  "RED"
} else if (
  any(completed_rag == "AMBER")
) {
  "AMBER"
} else {
  "GREEN"
}

red_count <- sum(report$RAG == "RED", na.rm = TRUE)
amber_count <- sum(report$RAG == "AMBER", na.rm = TRUE)
green_count <- sum(report$RAG == "GREEN", na.rm = TRUE)
not_run_count <- sum(report$RAG == "NOT RUN", na.rm = TRUE)

overall_interpretation <- if (
  overall_rag == "GREEN"
) {
  "All completed Code 1 validations passed."
} else if (
  overall_rag == "AMBER"
) {
  paste0(
    amber_count,
    " validation(s) require review."
  )
} else {
  paste0(
    red_count,
    " validation(s) failed and require remediation."
  )
}

overall_action <- if (
  overall_rag == "GREEN"
) {
  "Model output may proceed."
} else if (
  overall_rag == "AMBER"
) {
  "Review AMBER validations before approval."
} else {
  "Resolve RED validations before approval."
}

report <- bind_rows(
  report,
  tibble(
    `Validation Group` = "Overall Validation",
    `Validation Check` = "Model 1 Validation Status",
    `Feature / Dataset` = "All Completed Validations",
    Result = overall_rag,
    Threshold = "Highest Severity Rule",
    RAG = overall_rag,
    `Business Meaning` = overall_interpretation,
    `Action Required` = overall_action
  )
)

validation_matrix <- report


# REPORT TABLES -----------------------------------------------------------

metric_applicability_tbl <- tibble(
  Metric = c(
    "MSE",
    "RMSE",
    "MAE",
    "R-squared",
    "Classification Accuracy",
    "F1 Score"
  ),

  Applicable = c(
    "YES",
    "YES",
    "YES",
    "YES",
    "NO",
    "NO"
  ),

  Reason = c(
    "Valid regression error metric.",
    "Valid regression error metric.",
    "Valid regression error metric.",
    "Valid regression goodness-of-fit metric.",
    "Requires categorical classes.",
    "Requires categorical classes."
  )
)

rag_summary_tbl <- validation_matrix %>%
  count(RAG, name = "Validation Count") %>%
  mutate(
    order = case_when(
      RAG == "RED" ~ 1,
      RAG == "AMBER" ~ 2,
      RAG == "GREEN" ~ 3,
      RAG == "NOT RUN" ~ 4,
      TRUE ~ 5
    )
  ) %>%
  arrange(order) %>%
  select(-order)

population_summary_tbl <- tibble(
  Population = c(
    "Complete Days",
    "Zero Transaction Days",
    "Missing Days",
    "Final Output"
  ),

  Rows = c(
    complete_day_count,
    zero_transaction_count,
    missing_day_count,
    output_rows
  ),

  `Percent of Output` = c(
    complete_day_rate,
    zero_transaction_rate,
    missing_day_rate,
    100
  )
)

artifact_summary_tbl <- tibble(
  Artifact = c(
    "RDS Model",
    "Prepared Recipe",
    "Tuning Results",
    "Best Parameters",
    "Prediction Output"
  ),

  Path = c(
    model_file,
    recipe_file,
    tuning_file,
    best_parameters_file,
    prediction_file
  ),

  Exists = c(
    model_exists,
    recipe_exists,
    tuning_exists,
    best_parameters_exist,
    prediction_file_exists
  ),

  RAG = c(
    model_artifact_rag,
    recipe_artifact_rag,
    tuning_artifact_rag,
    best_parameters_rag,
    output_file_rag
  )
)

validation_metadata_tbl <- tibble(
  Item = c(
    "Report",
    "Pipeline",
    "Model Type",
    "Model Target",
    "Model Artifact",
    "Training Sample Rows",
    "Validation Sample Rows",
    "Applicable Accuracy Metrics",
    "Excluded Metrics",
    "Output File",
    "Date Column Used",
    "RDS Model Reload Test",
    "Maximum RDS Prediction Difference",
    "Overall RAG Result",
    "GREEN Count",
    "AMBER Count",
    "RED Count",
    "NOT RUN Count",
    "Generated At"
  ),

  Value = c(
    "Code 1 Validation Report",
    "Production Missing-Day Model",
    "XGBoost Regression",
    "traffic_out",
    model_file,
    format_count(training_rows),
    format_count(validation_rows),
    "MSE, RMSE, MAE, R-squared",
    "F1 score and classification accuracy",
    prediction_file,
    ifelse(
      is.na(date_column),
      "Not Available",
      date_column
    ),
    ifelse(
      rds_model_prediction_passed,
      "Passed",
      "Failed"
    ),
    format_decimal(rds_prediction_difference, 10),
    overall_rag,
    format_count(green_count),
    format_count(amber_count),
    format_count(red_count),
    format_count(not_run_count),
    format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S"
    )
  )
)


# EXPORT ------------------------------------------------------------------

validation_report <- list(
  Model_Accuracy = model_accuracy_tbl,
  Code1_Validation = validation_matrix,
  Feature_PSI = feature_psi_tbl,
  Population_Summary = population_summary_tbl,
  Artifact_Summary = artifact_summary_tbl,
  Metric_Applicability = metric_applicability_tbl,
  RAG_Summary = rag_summary_tbl,
  Report_Information = validation_metadata_tbl
)

writexl::write_xlsx(
  validation_report,
  path = validation_report_file
)

write.csv(
  validation_matrix,
  validation_csv_file,
  row.names = FALSE,
  na = ""
)


# COMPLETION --------------------------------------------------------------

print(
  paste(
    "CODE_1_OVERALL_RAG:",
    overall_rag
  )
)

print(
  paste(
    "GREEN_VALIDATIONS:",
    green_count
  )
)

print(
  paste(
    "AMBER_VALIDATIONS:",
    amber_count
  )
)

print(
  paste(
    "RED_VALIDATIONS:",
    red_count
  )
)

print(
  paste(
    "NOT_RUN_VALIDATIONS:",
    not_run_count
  )
)

print(
  paste(
    "VALIDATION_REPORT:",
    validation_report_file
  )
)

print(
  paste(
    "VALIDATION_CSV:",
    validation_csv_file
  )
)

print("CODE_1_VALIDATION_COMPLETE")
