
# ==========================================
# AWS MODEL ACCURACY EVALUATION
# ==========================================

$OUTPUT_DIR = ".\03_daily_missing_days\outputs"

# 1. Verify AWS model exists
$AWS_MODEL = ".\03_daily_missing_days\intermediate\official_missing_days_model_merch_Q4_2026.rds"

if (-not (Test-Path $AWS_MODEL)) {
    throw "AWS model RDS not found: $AWS_MODEL"
}

# 2. Back up existing production results
$BACKUP_DIR = Join-Path $OUTPUT_DIR "production_backup"
New-Item -ItemType Directory -Force -Path $BACKUP_DIR | Out-Null

Copy-Item "$OUTPUT_DIR\production_model_accuracy_predictions_mar_may_sep_2026.csv" $BACKUP_DIR -ErrorAction Stop
Copy-Item "$OUTPUT_DIR\production_model_accuracy_summary_mar_may_sep_2026.csv" $BACKUP_DIR -ErrorAction Stop
Copy-Item "$OUTPUT_DIR\production_model_accuracy_by_month_mar_may_sep_2026.csv" $BACKUP_DIR -ErrorAction Stop

# 3. Update model path in the R script
$CODE = [System.IO.File]::ReadAllText($SCRIPT_FILE)

$OLD = 'model_file <- file.path(root, "01_missing_days_model/artifacts", "official_missing_days_model_merch_Q4_2026.rds")'

$NEW = 'model_file <- file.path(root, "03_daily_missing_days/intermediate", "official_missing_days_model_merch_Q4_2026.rds")'

if (-not $CODE.Contains($OLD)) {
    throw "Expected model path not found. No script changes made."
}

$CODE = $CODE.Replace($OLD, $NEW)

[System.IO.File]::WriteAllText(
    $SCRIPT_FILE,
    $CODE,
    [System.Text.Encoding]::UTF8
)

Write-Host "AWS model path configured."

# 4. Syntax check
$R_SCRIPT_PATH = $SCRIPT_FILE.Replace('\', '/')

& $RSCRIPT -e "parse(file='$R_SCRIPT_PATH'); cat('R SYNTAX OK\n')"

if ($LASTEXITCODE -ne 0) {
    throw "R syntax check failed."
}

# 5. Run AWS model accuracy evaluation
& $RSCRIPT $SCRIPT_FILE

$STATUS = $LASTEXITCODE

Write-Host ""
Write-Host "AWS MODEL ACCURACY EXIT STATUS: $STATUS"

if ($STATUS -ne 0) {
    throw "AWS model accuracy evaluation failed."
}

# 6. Rename outputs as AWS results
Rename-Item "$OUTPUT_DIR\production_model_accuracy_predictions_mar_may_sep_2026.csv" "aws_model_accuracy_predictions_mar_may_sep_2026.csv"

Rename-Item "$OUTPUT_DIR\production_model_accuracy_summary_mar_may_sep_2026.csv" "aws_model_accuracy_summary_mar_may_sep_2026.csv"

Rename-Item "$OUTPUT_DIR\production_model_accuracy_by_month_mar_may_sep_2026.csv" "aws_model_accuracy_by_month_mar_may_sep_2026.csv"

Write-Host ""
Write-Host "=========================================="
Write-Host "AWS MODEL ACCURACY EXPORT COMPLETE"
Write-Host "=========================================="
