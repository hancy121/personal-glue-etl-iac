# CELL 2 — REFRESH STAGE 3 INPUTS, RESOLVE LATEST BUSINESS DATE,
#           RUN ALL FOUR REPORTS, AND VERIFY OUTPUTS.
#
# Run this cell after each successful Stage 3 pipeline execution.

from pathlib import Path
from datetime import datetime
import os
import re
import shutil
import subprocess

BASE_DIR = Path(
    "/home/ec2-user/SageMaker/"
    "stage3-notebooks/stage3_validations"
)

CODE_DIR = BASE_DIR / "code"
INPUT_DIR = BASE_DIR / "input"
WORK_DIR = BASE_DIR / "work"
VALIDATION_DIR = WORK_DIR / "validation"
OUTPUT_DIR = BASE_DIR / "output"
REPORT_DIR = OUTPUT_DIR / "combined_reports"
LOG_DIR = BASE_DIR / "logs"
SCRIPTS_DIR = BASE_DIR / "scripts"

R_ENV_DIR = BASE_DIR / "r-validation-env"
RSCRIPT = R_ENV_DIR / "bin" / "Rscript"

SYNC_SCRIPT = SCRIPTS_DIR / "sync_stage3_validation_files.sh"
RUNNER_FILE = CODE_DIR / "run_validation_reports.R"
CONFIG_FILE = CODE_DIR / "00_packages_and_configuration_for_validations.R"
STAGE3_FILE = INPUT_DIR / "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"

for folder in [
    CODE_DIR, INPUT_DIR, WORK_DIR, VALIDATION_DIR,
    OUTPUT_DIR, REPORT_DIR, LOG_DIR
]:
    folder.mkdir(parents=True, exist_ok=True)

if not RSCRIPT.exists():
    raise RuntimeError(f"R environment missing. Run Cell 1 first: {RSCRIPT}")

if not SYNC_SCRIPT.exists():
    raise RuntimeError(f"S3 sync script not found: {SYNC_SCRIPT}")

SYNC_SCRIPT.chmod(0o755)

# 1. Refresh code and inputs from S3.
print("=" * 72)
print("STEP 1 — SYNC LATEST STAGE 3 VALIDATION FILES")
print("=" * 72)

sync = subprocess.run(
    ["bash", str(SYNC_SCRIPT)],
    cwd=str(BASE_DIR),
    text=True,
    capture_output=True,
)

if sync.stdout:
    print(sync.stdout, end="")
if sync.stderr:
    print(sync.stderr, end="")
if sync.returncode != 0:
    raise RuntimeError(f"S3 sync failed with exit code {sync.returncode}.")

# 2. Verify the approved code and input set.
required_code_files = [
    "00_packages_and_configuration_for_validations.R",
    "daily_validation.R",
    "daily_report.R",
    "weekly_validation.R",
    "weekly_report.R",
    "monthly_feature_drift.R",
    "monthly_prediction_drift.R",
    "monthly_model_accuracy.R",
    "monthly_report.R",
    "12_year_over_year_validation.R",
    "12_year_over_year_report.R",
    "run_validation_reports.R",
]

required_input_files = [
    "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv",
    "full_traffic_history.rds",
    "traff_locs_tbl.rds",
    "time_dimension_tbl.rds",
    "sales.rds",
    "transactions.rds",
    "traffic_training.rds",
    "official_missing_days_model_merch_Q4_2026.rds",
    "missing_days_recipe_prep.rds",
]

missing = [
    str(CODE_DIR / name)
    for name in required_code_files
    if not (CODE_DIR / name).is_file()
]
missing += [
    str(INPUT_DIR / name)
    for name in required_input_files
    if not (INPUT_DIR / name).is_file()
]

empty = [
    str(path)
    for path in (
        [CODE_DIR / name for name in required_code_files]
        + [INPUT_DIR / name for name in required_input_files]
    )
    if path.exists() and path.stat().st_size == 0
]

if missing or empty:
    details = []
    if missing:
        details.append("Missing files:\n" + "\n".join(missing))
    if empty:
        details.append("Empty files:\n" + "\n".join(empty))
    raise RuntimeError("\n\n".join(details))

print(
    f"Verified {len(required_code_files)} R code files and "
    f"{len(required_input_files)} input files."
)

# 3. Resolve the latest completed Stage 3 business date.
# Same date rule used by daily_validation.R:
# latest common sales + transactions date, bounded by the latest
# counter-traffic date in full_traffic_history.rds.
print()
print("=" * 72)
print("STEP 2 — RESOLVE LATEST COMPLETED BUSINESS DATE")
print("=" * 72)

date_resolver = r'''
sales <- readRDS(Sys.getenv("SALES_FILE"))
transactions <- readRDS(Sys.getenv("TRANSACTIONS_FILE"))
traffic_history <- readRDS(Sys.getenv("TRAFFIC_HISTORY_FILE"))

required_columns <- list(
  sales = "trans_date",
  transactions = "trans_date",
  traffic_history = "trans_date"
)

objects <- list(
  sales = sales,
  transactions = transactions,
  traffic_history = traffic_history
)

for (nm in names(objects)) {
  missing <- setdiff(required_columns[[nm]], names(objects[[nm]]))
  if (length(missing)) {
    stop(
      paste0(nm, " is missing column(s): ", paste(missing, collapse = ", ")),
      call. = FALSE
    )
  }
}

to_date <- function(x, label) {
  result <- suppressWarnings(as.Date(x))
  if (all(is.na(result))) {
    result <- suppressWarnings(as.Date(as.character(x)))
  }
  if (all(is.na(result))) {
    stop(paste("Could not parse", label, "as dates."), call. = FALSE)
  }
  result
}

sales_dates <- to_date(sales$trans_date, "sales$trans_date")
transaction_dates <- to_date(transactions$trans_date, "transactions$trans_date")
traffic_dates <- to_date(
  traffic_history$trans_date,
  "full_traffic_history$trans_date"
)

traffic_through <- max(traffic_dates, na.rm = TRUE)
common_dates <- intersect(sales_dates, transaction_dates)
common_dates <- common_dates[
  !is.na(common_dates) & common_dates <= traffic_through
]

if (!length(common_dates)) {
  stop("No completed common business date was found.", call. = FALSE)
}

latest_date <- max(common_dates, na.rm = TRUE)
cat("LATEST_STAGE3_BUSINESS_DATE=", format(latest_date, "%Y-%m-%d"), "\n", sep = "")
cat("COUNTER_TRAFFIC_THROUGH_DATE=", format(traffic_through, "%Y-%m-%d"), "\n", sep = "")
'''

date_environment = os.environ.copy()
date_environment.update({
    "SALES_FILE": str(INPUT_DIR / "sales.rds"),
    "TRANSACTIONS_FILE": str(INPUT_DIR / "transactions.rds"),
    "TRAFFIC_HISTORY_FILE": str(INPUT_DIR / "full_traffic_history.rds"),
})

date_result = subprocess.run(
    [str(RSCRIPT), "-e", date_resolver],
    cwd=str(CODE_DIR),
    env=date_environment,
    text=True,
    capture_output=True,
)

if date_result.stdout:
    print(date_result.stdout, end="")
if date_result.stderr:
    print(date_result.stderr, end="")
if date_result.returncode != 0:
    raise RuntimeError("Could not resolve the latest completed Stage 3 business date.")

match = re.search(
    r"LATEST_STAGE3_BUSINESS_DATE=(\d{4}-\d{2}-\d{2})",
    date_result.stdout,
)
if not match:
    raise RuntimeError("Date resolver did not return a valid YYYY-MM-DD date.")

STAGE3_BUSINESS_DATE = match.group(1)
print("Business date selected for all reports:", STAGE3_BUSINESS_DATE)

# 4. Build the R execution environment.
validation_environment = os.environ.copy()
validation_environment.update({
    "PATH": f"{R_ENV_DIR / 'bin'}:{os.environ.get('PATH', '')}",
    "AWS_REGION": "us-east-2",
    "AWS_DEFAULT_REGION": "us-east-2",
    "VALIDATION_TIME_ZONE": "America/Chicago",

    "STAGE3_VALIDATION_CODE_DIR": str(CODE_DIR),
    "STAGE3_VALIDATION_INPUT_DIR": str(INPUT_DIR),
    "STAGE3_VALIDATION_WORK_ROOT": str(WORK_DIR),
    "STAGE3_VALIDATION_WORK_DIR": str(VALIDATION_DIR),
    "STAGE3_VALIDATION_OUTPUT_DIR": str(OUTPUT_DIR),
    "STAGE3_COMBINED_REPORTS_DIR": str(REPORT_DIR),
    "STAGE3_CONFIGURATION_FILE": str(CONFIG_FILE),

    # Explicit date prevents using today's Central date when Stage 3 data
    # has not yet reached today.
    "STAGE3_BUSINESS_DATE": STAGE3_BUSINESS_DATE,
    "VALIDATION_OVERWRITE_REPORTS": "true",

    "VALIDATION_S3_BUCKET": "analytics-ea-ds-dev",
    "VALIDATION_S3_INPUT_PREFIX": (
        "ELASTICITY/Missing_Days_Imputation/output/output"
    ),
    "VALIDATION_S3_REPORT_PREFIX": (
        "ELASTICITY/Missing_Days_Imputation/output/output/combined_reports"
    ),

    "YOY_PRIOR_YEAR": "2025",
    "YOY_CURRENT_YEAR": "2026",
    "YOY_MINIMUM_COVERAGE_PERCENT": "80",
    "YOY_PASS_COVERAGE_PERCENT": "90",
    "YOY_MAXIMUM_PASS_GAP_POINTS": "5",
    "YOY_FLAT_TOLERANCE_PERCENT": "1",

    "YOY_STAGE3_FILE": str(STAGE3_FILE),
    "YOY_TRAFFIC_HISTORY_FILE": str(INPUT_DIR / "full_traffic_history.rds"),
    "YOY_COUNTER_LOCATIONS_FILE": str(INPUT_DIR / "traff_locs_tbl.rds"),
    "YOY_CALENDAR_FILE": str(INPUT_DIR / "time_dimension_tbl.rds"),
    "STAGE3_FINAL_FILE": str(STAGE3_FILE),

    "TIME_DIMENSION_FILE": str(INPUT_DIR / "time_dimension_tbl.rds"),
    "VALIDATION_DIR": str(VALIDATION_DIR),
    "REPORT_DIR": str(REPORT_DIR),
})

# 5. Clear previous local outputs only. Keep synced source inputs and code.
for directory in [VALIDATION_DIR, REPORT_DIR]:
    directory.mkdir(parents=True, exist_ok=True)
    for item in directory.iterdir():
        if item.is_file() or item.is_symlink():
            item.unlink()
        elif item.is_dir():
            shutil.rmtree(item)

# 6. Parse-check all required R files.
print()
print("=" * 72)
print("STEP 3 — CHECK R SCRIPT SYNTAX")
print("=" * 72)

for filename in required_code_files:
    file_path = CODE_DIR / filename
    check = subprocess.run(
        [
            str(RSCRIPT),
            "-e",
            f"parse(file={str(file_path)!r}); cat('SYNTAX OK: {filename}\\n')",
        ],
        cwd=str(CODE_DIR),
        env=validation_environment,
        text=True,
        capture_output=True,
    )

    if check.stdout:
        print(check.stdout, end="")
    if check.stderr:
        print(check.stderr, end="")
    if check.returncode != 0:
        raise RuntimeError(f"R syntax check failed: {file_path}")

# 7. Run all 10 modules: daily, weekly, monthly and YoY.
# Seasonal modules are intentionally excluded.
run_timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
log_file = LOG_DIR / f"stage3_validation_{run_timestamp}.log"

print()
print("=" * 72)
print("STEP 4 — RUN DAILY, WEEKLY, MONTHLY AND YOY REPORTS")
print("=" * 72)
print("Stage 3 business date:", STAGE3_BUSINESS_DATE)
print("R runner:", RUNNER_FILE)
print("Execution log:", log_file)

with log_file.open("w", encoding="utf-8") as log_handle:
    process = subprocess.Popen(
        [str(RSCRIPT), str(RUNNER_FILE)],
        cwd=str(CODE_DIR),
        env=validation_environment,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        bufsize=1,
    )

    if process.stdout is None:
        raise RuntimeError("Could not capture R validation output.")

    for line in process.stdout:
        print(line, end="")
        log_handle.write(line)
        log_handle.flush()

    return_code = process.wait()

if return_code != 0:
    raise RuntimeError(
        f"Validation runner failed with exit code {return_code}. "
        f"Check: {log_file}"
    )

# 8. Verify exactly four reports were generated.
print()
print("=" * 72)
print("STEP 5 — VERIFY FINAL REPORTS")
print("=" * 72)

expected_types = {"daily", "weekly", "monthly", "yoy"}
reports = sorted(REPORT_DIR.glob("*.xlsx"))

reports_by_type = {}
for report in reports:
    report_type = report.name.split("_", 1)[0].lower()
    reports_by_type.setdefault(report_type, []).append(report)

missing_types = expected_types - set(reports_by_type)
unexpected_types = set(reports_by_type) - expected_types
duplicates = {
    report_type: files
    for report_type, files in reports_by_type.items()
    if len(files) != 1
}

if missing_types or unexpected_types or duplicates or len(reports) != 4:
    raise RuntimeError(
        "Report verification failed.\n"
        f"Missing types: {sorted(missing_types)}\n"
        f"Unexpected types: {sorted(unexpected_types)}\n"
        f"Duplicates: {list(duplicates)}\n"
        f"Files found: {[p.name for p in reports]}\n"
        f"Report directory: {REPORT_DIR}"
    )

for report_type in ["daily", "weekly", "monthly", "yoy"]:
    report = reports_by_type[report_type][0]
    if report.stat().st_size <= 0:
        raise RuntimeError(f"Generated report is empty: {report}")
    print(f"{report_type.upper():8} {report.name} ({report.stat().st_size:,} bytes)")

print()
print("=" * 72)
print("STAGE 3 VALIDATION REPORTS COMPLETED")
print("=" * 72)
print("Business date:", STAGE3_BUSINESS_DATE)
print("Reports:", REPORT_DIR)
print("Log:", log_file)
