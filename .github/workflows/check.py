$PROD_MODEL = "C:\Users\13632717\OneDrive - Signet Jewelers\Desktop\temp\off....rds"

$AWS_MODEL = "C:\Users\13632717\OneDrive - Signet Jewelers\Documents\Knowledge\Jeff Traffic Model\R\03_daily_missing_day\intermediate\off.....rds"

Write-Host "`n========== PRODUCTION MODEL =========="

Get-Item $PROD_MODEL | Select-Object FullName, Length, LastWriteTime
Get-FileHash $PROD_MODEL -Algorithm SHA256

Write-Host "`n========== AWS MODEL =========="

Get-Item $AWS_MODEL | Select-Object FullName, Length, LastWriteTime
Get-FileHash $AWS_MODEL -Algorithm SHA256

Write-Host "`n========== COMPARISON =========="

$PROD_HASH = (Get-FileHash $PROD_MODEL -Algorithm SHA256).Hash
$AWS_HASH = (Get-FileHash $AWS_MODEL -Algorithm SHA256).Hash

if ($PROD_HASH -eq $AWS_HASH) {
    Write-Host "Both files are IDENTICAL."
} else {
    Write-Host "The files are DIFFERENT."
}
