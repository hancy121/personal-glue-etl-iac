
#!/usr/bin/env bash

set -euo pipefail

export CODE_DIR="${CODE_DIR:-/opt/ml/processing/code}"
export INPUT_DATA_DIR="${INPUT_DATA_DIR:-/opt/ml/processing/input/data}"
export UPSTREAM_ARTIFACTS_DIR="${UPSTREAM_ARTIFACTS_DIR:-/opt/ml/processing/input/upstream}"
export OUTPUT_DIR="${OUTPUT_DIR:-/opt/ml/processing/output}"
export MODULE_NAME="${MODULE_NAME:-ALL}"

echo "============================================================"
echo "ELASTICITY MODEL 1 PROCESSING CONTAINER"
echo "============================================================"
echo "UTC timestamp:        $(date -u '+%Y-%m-%dT%H:%M:%SZ')"
echo "Code directory:       ${CODE_DIR}"
echo "Input data directory: ${INPUT_DATA_DIR}"
echo "Upstream directory:   ${UPSTREAM_ARTIFACTS_DIR}"
echo "Output directory:     ${OUTPUT_DIR}"
echo "Module:               ${MODULE_NAME}"
echo "Environment:          ${PIPELINE_ENVIRONMENT:-prod}"
echo "Run mode:             ${RUN_MODE:-sample}"
echo "Model version:        ${MODEL_VERSION:-Q4_2026}"
echo "============================================================"

# =============================================================================
# CREATE OUTPUT DIRECTORIES
# =============================================================================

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

# =============================================================================
# VALIDATE REQUIRED DIRECTORIES
# =============================================================================

if [[ ! -d "${CODE_DIR}" ]]; then
  echo "ERROR: CODE_DIR does not exist: ${CODE_DIR}"
  exit 1
fi

if [[ ! -d "${INPUT_DATA_DIR}" ]]; then
  echo "ERROR: INPUT_DATA_DIR does not exist: ${INPUT_DATA_DIR}"
  exit 1
fi

# =============================================================================
# DETERMINE WHETHER THIS MODULE REQUIRES UPSTREAM ARTIFACTS
# =============================================================================

MODULE_BASENAME="$(basename "${MODULE_NAME}")"

if [[ "${MODULE_NAME}" == "ALL" ]]; then
  MODULE_NUMBER="ALL"
elif [[ "${MODULE_BASENAME}" =~ ^0?([0-9]{1,2})[_-] ]]; then
  MODULE_NUMBER="${BASH_REMATCH[1]}"
else
  echo "ERROR: Cannot determine module number from MODULE_NAME:"
  echo "${MODULE_NAME}"
  exit 1
fi

# =============================================================================
# CARRY FORWARD PREVIOUS MODULE ARTIFACTS
#
# Module 01 has no upstream dependency.
# Modules 02-09 must receive artifacts from the previous module.
# =============================================================================

if [[ "${MODULE_NUMBER}" == "ALL" ]]; then
  echo "Running ALL mode. Upstream carry-forward is not applied."
elif [[ "${MODULE_NUMBER}" == "1" ]]; then
  echo "Module 01 detected. No upstream artifacts required."
else
  echo "Module ${MODULE_NUMBER} requires upstream artifacts."

  if [[ ! -d "${UPSTREAM_ARTIFACTS_DIR}" ]]; then
    echo "ERROR: Upstream artifacts directory is missing:"
    echo "${UPSTREAM_ARTIFACTS_DIR}"
    exit 1
  fi

  if [[ -z "$(find "${UPSTREAM_ARTIFACTS_DIR}" -type f -print -quit)" ]]; then
    echo "ERROR: Upstream artifacts directory is empty:"
    echo "${UPSTREAM_ARTIFACTS_DIR}"
    exit 1
  fi

  echo "Upstream artifacts found."
  echo "Copying upstream artifacts into current output directory..."

  cp -a \
    "${UPSTREAM_ARTIFACTS_DIR}/." \
    "${OUTPUT_DIR}/"

  echo "Upstream artifacts copied successfully."

  echo "Verifying copied artifacts..."

  if [[ -z "$(find "${OUTPUT_DIR}" -type f -print -quit)" ]]; then
    echo "ERROR: No files found in OUTPUT_DIR after artifact copy."
    exit 1
  fi

  echo "Artifact carry-forward completed."
fi

# =============================================================================
# RUNTIME VALIDATION
# =============================================================================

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

# =============================================================================
# EXECUTE MODULE
# =============================================================================

cd "${CODE_DIR}"

if [[ "${MODULE_NAME}" == "ALL" ]]; then

  echo "Running complete Model 1 pipeline."

  if [[ ! -f "${CODE_DIR}/run_model1.R" ]]; then
    echo "ERROR: run_model1.R not found."
    exit 1
  fi

  Rscript \
    --vanilla \
    "${CODE_DIR}/run_model1.R" \
    2>&1 |
  tee "${OUTPUT_DIR}/logs/model1_all_modules.log"

else

  MODULE_PATH="${CODE_DIR}/${MODULE_NAME}"

  if [[ ! -f "${MODULE_PATH}" ]]; then
    echo "ERROR: Requested module does not exist:"
    echo "${MODULE_PATH}"
    exit 1
  fi

  echo "Running module: ${MODULE_NAME}"

  Rscript \
    --vanilla \
    "${MODULE_PATH}" \
    2>&1 |
  tee "${OUTPUT_DIR}/logs/${MODULE_BASENAME%.R}.log"

fi

# =============================================================================
# VERIFY AND LIST OUTPUT FILES
# =============================================================================

echo
echo "Container output files:"

find "${OUTPUT_DIR}" \
  -type f \
  -printf '%p %s bytes\n' |
sort

echo
echo "CONTAINER COMPLETED SUCCESSFULLY"
