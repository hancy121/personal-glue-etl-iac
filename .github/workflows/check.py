$OUT = "C:\Users\13632717\OneDrive - Signet Jewelers\Documents\Knowledge\Jeff Traffic Model\R\03_daily_missing_days\outputs"

$PROD = Join-Path $OUT "production_backup\production_model_accuracy_by_month_mar_may_sep_2026.csv"
$AWS  = Join-Path $OUT "production_model_accuracy_by_month_mar_may_sep_2026.csv"

$SCRIPT = Join-Path $OUT "create_model_accuracy_report.R"
$REPORT = Join-Path $OUT "Model_Accuracy_Validation_Mar_May_Sep_2026.xlsx"

if (!(Test-Path $PROD)) { throw "Production CSV not found: $PROD" }
if (!(Test-Path $AWS))  { throw "AWS CSV not found: $AWS" }

$R_CODE = @'
if (!requireNamespace("openxlsx", quietly = TRUE)) {
  install.packages("openxlsx", repos = "https://cloud.r-project.org")
}

prod <- read.csv(Sys.getenv("PROD_FILE"), check.names = FALSE)
aws  <- read.csv(Sys.getenv("AWS_FILE"), check.names = FALSE)

combined <- merge(
  prod, aws,
  by = "Evaluation_Period",
  suffixes = c("_Production", "_AWS")
)

report <- data.frame(
  Month = combined$Evaluation_Period,
  Rows = combined$Rows_Production,
  Stores = combined$Stores_Production,
  Actual_Traffic = combined$Actual_Traffic_Production,
  Production_Predicted = combined$Predicted_Traffic_Production,
  AWS_Predicted = combined$Predicted_Traffic_AWS,
  Production_MAE = combined$MAE_Production,
  AWS_MAE = combined$MAE_AWS,
  Production_WAPE_Percent = combined$WAPE_Percent_Production,
  AWS_WAPE_Percent = combined$WAPE_Percent_AWS,
  Production_Bias_Percent = combined$Bias_Percent_Production,
  AWS_Bias_Percent = combined$Bias_Percent_AWS,
  check.names = FALSE
)

report$Month <- factor(
  report$Month,
  levels = c("2026-03", "2026-05", "2026-09")
)
report <- report[order(report$Month), ]
report$Month <- as.character(report$Month)

names(report) <- c(
  "Month", "Rows", "Stores", "Actual Traffic",
  "Production Predicted", "AWS Predicted",
  "Production MAE", "AWS MAE",
  "Production WAPE (%)", "AWS WAPE (%)",
  "Production Bias (%)", "AWS Bias (%)"
)

wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Monthly Results")
openxlsx::writeData(wb, "Monthly Results", report, startRow = 3)

openxlsx::writeData(
  wb, "Monthly Results",
  "Model Accuracy Validation - March, May and September 2026",
  startRow = 1, startCol = 1
)

openxlsx::mergeCells(wb, "Monthly Results", cols = 1:12, rows = 1)

header_style <- openxlsx::createStyle(
  fontColour = "#FFFFFF", fgFill = "#4472C4",
  textDecoration = "bold", halign = "center",
  wrapText = TRUE
)

title_style <- openxlsx::createStyle(
  fontSize = 14, textDecoration = "bold",
  fontColour = "#FFFFFF", fgFill = "#1F4E78"
)

openxlsx::addStyle(wb, "Monthly Results", title_style,
                   rows = 1, cols = 1:12, gridExpand = TRUE)
openxlsx::addStyle(wb, "Monthly Results", header_style,
                   rows = 3, cols = 1:12, gridExpand = TRUE)

openxlsx::setColWidths(wb, "Monthly Results", cols = 1:12,
                       widths = c(16, 10, 10, 16, 20, 16,
                                  15, 12, 18, 14, 19, 15))

openxlsx::freezePane(wb, "Monthly Results", firstActiveRow = 4)
openxlsx::addFilter(wb, "Monthly Results", rows = 3, cols = 1:12)

openxlsx::saveWorkbook(
  wb,
  file = Sys.getenv("REPORT_FILE"),
  overwrite = TRUE
)

cat("Report created successfully.\n")
'@

Set-Content -Path $SCRIPT -Value $R_CODE -Encoding ASCII

$env:PROD_FILE = $PROD
$env:AWS_FILE = $AWS
$env:REPORT_FILE = $REPORT

& $RSCRIPT $SCRIPT

if ($LASTEXITCODE -ne 0) {
    throw "Report generation failed. Check the R error above."
}

Invoke-Item $REPORT
