/usr/local/bin/model1-entrypoint

RUN chmod +x /usr/local/bin/model1-entrypoint

# =============================================================================
# FINAL RUNTIME PACKAGE AND SOURCE VALIDATION
#
# The image cannot finish building if any required package is missing or fails
# to load.
# =============================================================================

RUN Rscript --vanilla -e '\
required_packages <- c( \
  "dplyr", \
  "tidyr", \
  "tibble", \
  "purrr", \
  "stringr", \
  "forcats", \
  "readr", \
  "lubridate", \
  "janitor", \
  "writexl", \
  "fs", \
  "glue", \
  "tidymodels", \
  "recipes", \
  "parsnip", \
  "workflows", \
  "rsample", \
  "tune", \
  "dials", \
  "yardstick", \
  "xgboost", \
  "future", \
  "doFuture", \
  "parallelly", \
  "foreach", \
  "tis" \
); \
missing <- required_packages[ \
  !vapply( \
    required_packages, \
    requireNamespace, \
    logical(1), \
    quietly = TRUE \
  ) \
]; \
if (length(missing) > 0L) { \
  stop( \
    paste( \
      "Missing runtime packages:", \
      paste(missing, collapse = ", ") \
    ) \
  ); \
}; \
for (package_name in required_packages) { \
  suppressPackageStartupMessages( \
    library( \
      package_name, \
      character.only = TRUE \
    ) \
  ); \
  cat( \
    "RUNTIME PACKAGE PASSED:", \
    package_name, \
    as.character(packageVersion(package_name)), \
    "\n" \
  ); \
}; \
files <- sort( \
  list.files( \
    "/opt/ml/processing/code", \
    pattern = "[.]R$", \
    full.names = TRUE \
  ) \
); \
for (file in files) { \
  parse(file = file); \
  cat( \
    "SYNTAX PASSED:", \
    basename(file), \
    "\n" \
  ); \
}; \
cat("ALL RUNTIME PACKAGES AND MODULES VALIDATED\n")'

WORKDIR /opt/ml/processing/code

ENTRYPOINT ["/usr/local/bin/model1-entrypoint"]



entrypoint.sh



#!/usr/bin/env bash

set -euo pipefail

# All runtime paths and module settings must be supplied by the pipeline.
: "${CODE_DIR:?CODE_DIR must be supplied by the SageMaker pipeline}"
: "${INPUT_DATA_DIR:?INPUT_DATA_DIR must be supplied by the SageMaker pipeline}"
: "${UPSTREAM_ARTIFACTS_DIR:?UPSTREAM_ARTIFACTS_DIR must be supplied by the SageMaker pipeline}"
: "${OUTPUT_DIR:?OUTPUT_DIR must be supplied by the SageMaker pipeline}"
: "${MODULE_NAME:?MODULE_NAME must be supplied by the SageMaker pipeline}"
: "${REQUIRES_UPSTREAM_ARTIFACTS:?REQUIRES_UPSTREAM_ARTIFACTS must be supplied by the SageMaker pipeline}"

echo "============================================================"
echo "ELASTICITY MODEL 1 PROCESSING CONTAINER"
echo "============================================================"
echo "UTC timestamp:        $(date -u '+%Y-%m-%dT%H:%M:%SZ')"
echo "Code directory:       ${CODE_DIR}"
echo "Input data directory: ${INPUT_DATA_DIR}"
echo "Upstream directory:   ${UPSTREAM_ARTIFACTS_DIR}"
echo "Output directory:     ${OUTPUT_DIR}"
echo "Upstream required:    ${REQUIRES_UPSTREAM_ARTIFACTS}"
echo "Module:               ${MODULE_NAME}"
echo "Environment:          ${PIPELINE_ENVIRONMENT:-prod}"
echo "Run mode:             ${RUN_MODE:-sample}"
echo "Model version:        ${MODEL_VERSION:-Q4_2026}"
echo "============================================================"

mkdir -p \
  "${INPUT_DATA_DIR}" \
  "${OUTPUT_DIR}/model/rds" \
  "${OUTPUT_DIR}/model/json" \
  "${OUTPUT_DIR}/model/ubj" \
  "${OUTPUT_DIR}/rds" \
  "${OUTPUT_DIR}/data" \
  "${OUTPUT_DIR}/validation" \
  "${OUTPUT_DIR}/evaluation" \
  "${OUTPUT_DIR}/reports" \
  "${OUTPUT_DIR}/logs" \
  "${OUTPUT_DIR}/manifests"

if [[ ! -d "${CODE_DIR}" ]]; then
  echo "ERROR: CODE_DIR does not exist: ${CODE_DIR}"
  exit 1
fi

if [[ ! -d "${INPUT_DATA_DIR}" ]]; then
  echo "ERROR: INPUT_DATA_DIR does not exist: ${INPUT_DATA_DIR}"
  exit 1
fi

# =============================================================================
# CARRY FORWARD PREVIOUS MODULE ARTIFACTS
# =============================================================================

case "${REQUIRES_UPSTREAM_ARTIFACTS,,}" in
  true)
    if [[ ! -d "${UPSTREAM_ARTIFACTS_DIR}" ]]; then
      echo "ERROR: Required upstream directory does not exist:"
      echo "${UPSTREAM_ARTIFACTS_DIR}"
      exit 1
    fi

    if [[ -z "$(find "${UPSTREAM_ARTIFACTS_DIR}" -type f -print -quit)" ]]; then
      echo "ERROR: Required upstream directory is empty:"
      echo "${UPSTREAM_ARTIFACTS_DIR}"
      exit 1
    fi

    echo "Copying upstream artifacts into output directory..."
    mkdir -p "${OUTPUT_DIR}"
    cp -a "${UPSTREAM_ARTIFACTS_DIR}/." "${OUTPUT_DIR}/"
    echo "Upstream artifact carry-forward completed."
    ;;
  false)
    echo "This module does not require upstream artifacts."
    ;;
  *)
    echo "ERROR: REQUIRES_UPSTREAM_ARTIFACTS must be true or false."
    exit 1
    ;;
esac

echo
echo "R version:"
Rscript --version

echo
echo "Validating R syntax:"

Rscript --vanilla -e '
code_dir <- Sys.getenv("CODE_DIR")

files <- sort(
  list.files(
    code_dir,
    pattern = "[.]R$",
    full.names = TRUE
  )
)

if (length(files) == 0L) {
  stop(
    paste0(
      "No R files were found in CODE_DIR: ",
      code_dir
    )
  )
}

for (file in files) {
  parse(file = file)
  cat("SYNTAX PASSED:", basename(file), "\n")
}
'

cd "${CODE_DIR}"

if [[ "${MODULE_NAME}" == "ALL" ]]; then
  echo "ERROR: MODULE_NAME=ALL is not supported by the nine-step pipeline."
  echo "The pipeline must execute one numbered module per Processing job."
  exit 1
else
  MODULE_PATH="${CODE_DIR}/${MODULE_NAME}"

  if [[ ! -f "${MODULE_PATH}" ]]; then
    echo "ERROR: Requested module does not exist: ${MODULE_PATH}"
    exit 1
  fi

  echo "Running module: ${MODULE_NAME}"

  Rscript \
    --vanilla \
    "${MODULE_PATH}" \
    2>&1 |
  tee "${OUTPUT_DIR}/logs/${MODULE_NAME%.R}.log"
fi

echo
echo "Container output files:"

find "${OUTPUT_DIR}" \
  -type f \
  -printf '%p %s bytes\n' |
sort

echo
echo "CONTAINER COMPLETED SUCCESSFULLY"
