
# ============================================================
# CODE 1: MISSING DAYS MODEL REFRESH
# MODULE 00: PACKAGES AND CONFIGURATION
# ============================================================


# ============================================================
# 1. PATH CONFIGURATION
# ============================================================

project_root <- getwd()

# SageMaker input directory
sagemaker_data_dir <- "/opt/ml/processing/input/data"

# Use SageMaker input when available.
# Otherwise, use the local datasets folder.
data_dir <- if (dir.exists(sagemaker_data_dir)) {
  sagemaker_data_dir
} else {
  file.path(project_root, "datasets")
}

# SageMaker output directory
output_dir <- Sys.getenv(
  "OUTPUT_DIR",
  unset = "/opt/ml/processing/output"
)

# Output subdirectories
model_dir <- file.path(
  output_dir,
  "model"
)

rds_dir <- file.path(
  output_dir,
  "rds"
)

validation_dir <- file.path(
  output_dir,
  "validation"
)

logs_dir <- file.path(
  output_dir,
  "logs"
)


# ============================================================
# 2. CREATE REQUIRED DIRECTORIES
# ============================================================

required_directories <- c(
  output_dir,
  model_dir,
  rds_dir,
  validation_dir,
  logs_dir
)

for (directory in required_directories) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# ============================================================
# 3. VALIDATE INPUT DIRECTORY
# ============================================================

if (!dir.exists(data_dir)) {
  stop(
    paste0(
      "Input data directory does not exist: ",
      data_dir
    ),
    call. = FALSE
  )
}

message("Project root: ", project_root)
message("Data directory: ", data_dir)
message("Output directory: ", output_dir)
message("Model directory: ", model_dir)
message("RDS directory: ", rds_dir)
message("Validation directory: ", validation_dir)


# ============================================================
# 4. REQUIRED PACKAGES
# ============================================================

required_packages <- c(

  # Data manipulation
  "dplyr",
  "tidyr",
  "tibble",
  "purrr",
  "stringr",
  "forcats",
  "readr",
  "lubridate",
  "janitor",

  # Excel and file handling
  "readxl",
  "writexl",
  "fs",

  # Modeling
  "tidymodels",
  "recipes",
  "broom",
  "xgboost",
  "randomForest",
  "earth",

  # Parallel processing
  "future",
  "doFuture",
  "doParallel",
  "parallelly",

  # Visualization
  "ggplot2",
  "plotly",
  "lattice",
  "cowplot",

  # Explainability
  "modelStudio",
  "DALEX",

  # Holidays
  "tis",

  # Utilities
  "glue"
)


# ============================================================
# 5. CHECK PACKAGE AVAILABILITY
# ============================================================

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    paste0(
      "The following required R packages are missing:\n",
      paste(
        missing_packages,
        collapse = "\n"
      ),
      "\nInstall these packages in the SageMaker environment."
    ),
    call. = FALSE
  )
}


# ============================================================
# 6. LOAD REQUIRED PACKAGES
# ============================================================

invisible(
  lapply(
    required_packages,
    function(package_name) {
      suppressPackageStartupMessages(
        library(
          package_name,
          character.only = TRUE
        )
      )
    }
  )
)


# ============================================================
# 7. COMMON FILE VALIDATION FUNCTION
# ============================================================

validate_file <- function(
  file_path,
  object_name = basename(file_path)
) {

  if (!file.exists(file_path)) {
    stop(
      paste0(
        object_name,
        " was not found:\n",
        file_path
      ),
      call. = FALSE
    )
  }

  file_size <- file.info(file_path)$size

  if (
    is.na(file_size) ||
    file_size <= 0
  ) {
    stop(
      paste0(
        object_name,
        " is empty or unreadable:\n",
        file_path
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


# ============================================================
# 8. MODEL EVALUATION FUNCTION
# ============================================================

rsquared <- function(x, y) {

  rss <- sum(
    (x - y)^2
  )

  tss <- sum(
    (y - mean(y))^2
  )

  if (tss == 0) {
    return(NA_real_)
  }

  1 - rss / tss
}


# ============================================================
# 9. RUN INFORMATION
# ============================================================

run_timestamp <- format(
  Sys.time(),
  "%Y%m%d_%H%M%S"
)

message("")
message("========================================")
message("MODULE 00 CONFIGURATION LOADED")
message("========================================")

message(
  "Packages loaded: ",
  length(required_packages)
)

message(
  "Input directory: ",
  data_dir
)

message(
  "Output directory: ",
  output_dir
)

message(
  "Run timestamp: ",
  run_timestamp
)

message("MODULE 00 COMPLETE")
