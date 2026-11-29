$OUT = "C:\Users\13632717\OneDrive - Signet Jewelers\Documents\Knowledge\Jeff Traffic Model\R\03_daily_missing_days\outputs"

$PROD = Join-Path $OUT "production_backup\production_model_accuracy_by_month_mar_may_sep_2026.csv"
$AWS  = Join-Path $OUT "production_model_accuracy_by_month_mar_may_sep_2026.csv"

foreach ($FILE in @($PROD, $AWS)) {
    Write-Host "`n========================================" -ForegroundColor Cyan
    Write-Host "FILE: $FILE" -ForegroundColor Yellow

    if (Test-Path $FILE) {
        Import-Csv $FILE | Format-Table -AutoSize
    }
    else {
        Write-Host "FILE NOT FOUND" -ForegroundColor Red
    }
}
