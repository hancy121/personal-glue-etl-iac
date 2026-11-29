$PROD_MODEL = "C:\Users\13632717\OneDrive - Signet Jewelers\Desktop\temp\official_missing_days_model_merch_Q4_2026.rds"

$AWS_MODEL = "C:\Users\13632717\OneDrive - Signet Jewelers\Documents\Knowledge\Jeff Traffic Model\R\03_daily_missing_days\intermediate\official_missing_days_model_merch_Q4_2026.rds"

Write-Host "`n========== PRODUCTION MODEL =========="
Get-Item $PROD_MODEL | Select-Object FullName, Length, LastWriteTime
Get-FileHash $PROD_MODEL -Algorithm SHA256

Write-Host "`n========== AWS MODEL =========="
Get-Item $AWS_MODEL | Select-Object FullName, Length, LastWriteTime
Get-FileHash $AWS_MODEL -Algorithm SHA256

Write-Host "`n========== HASH COMPARISON =========="
if ((Get-FileHash $PROD_MODEL).Hash -eq (Get-FileHash $AWS_MODEL).Hash) {
    Write-Host "IDENTICAL MODELS"
} else {
    Write-Host "DIFFERENT MODELS"
}
