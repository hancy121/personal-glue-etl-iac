
# 1. Backup existing production results
$OUTPUT_DIR = ".\03_daily_missing_days\outputs"
$BACKUP_DIR = Join-Path $OUTPUT_DIR "production_backup"

New-Item -ItemType Directory -Force -Path $BACKUP_DIR | Out-Null

Copy-Item "$OUTPUT_DIR\production_model_accuracy_predictions_mar_may_sep_2026.csv" $BACKUP_DIR -ErrorAction Stop
Copy-Item "$OUTPUT_DIR\production_model_accuracy_summary_mar_may_sep_2026.csv" $BACKUP_DIR -ErrorAction Stop
Copy-Item "$OUTPUT_DIR\production_model_accuracy_by_month_mar_may_sep_2026.csv" $BACKUP_DIR -ErrorAction Stop

# 2. Replace only the model_file declaration
$CODE = [System.IO.File]::ReadAllText($SCRIPT_FILE)

$PATTERN = '(?s)model_file\s*<-\s*file\.path\(\s*root\s*,\s*"01_missing_days_model/artifacts"\s*,\s*"official_missing_days_model_merch_Q4_2026\.rds"\s*\)'

$NEW = 'model_file <- file.path(root, "03_daily_missing_days/intermediate", "official_missing_days_model_merch_Q4_2026.rds")'

if (-not [regex]::IsMatch($CODE, $PATTERN)) {
    throw "Could not identify the original model_file declaration. Script unchanged."
}

$CODE = [regex]::Replace($CODE, $PATTERN, $NEW, 1)

[System.IO.File]::WriteAllText(
    $SCRIPT_FILE,
    $CODE,
    [System.Text.UTF8Encoding]::new($false)
)

# 3. Verify configured AWS model path
Select-String -Path $SCRIPT_FILE -Pattern "model_file"

# 4. Syntax check
$R_SCRIPT_PATH = $SCRIPT_FILE.Replace('\', '/')

& $RSCRIPT -e "parse(file='$R_SCRIPT_PATH'); cat('R SYNTAX OK\n')"

if ($LASTEXITCODE -ne 0) {
    throw "R syntax check failed."
}

# 5. Execute AWS model accuracy evaluation
& $RSCRIPT $SCRIPT_FILE

$STATUS = $LASTEXITCODE

Write-Host "`nAWS MODEL ACCURACY EXIT STATUS: $STATUS"

if ($STATUS -ne 0) {
    throw "AWS model evaluation failed."
}

Write-Host "AWS evaluation completed. Check the generated metrics."
