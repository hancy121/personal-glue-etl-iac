
# ================================================================
# CELL 2 — AUTOMATED STAGE 3 VALIDATION REPORTS
# Run after every successful Stage 3 pipeline execution.
# Generates: Daily, Weekly, Monthly and YoY reports.
# ================================================================

from pathlib import Path
from datetime import datetime
import os
import re
import shutil
import subprocess

# ================================================================
# 1. PATH CONFIGURATION
# ================================================================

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

STAGE3_FILE = (
    INPUT_DIR / "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
)

for folder in [
    CODE_DIR, INPUT_DIR, WORK_DIR,
    VALIDATION_DIR, OUTPUT_DIR, REPORT_DIR, LOG_DIR
]:
    folder.mkdir(parents=True, exist_ok=True)

if not RSCRIPT.exists():
    raise RuntimeError("R environment not found. Run Cell 1 first.")

if not SYNC_SCRIPT.exists():
    raise FileNotFoundError(f"S3 sync script not found: {SYNC_SCRIPT}")

SYNC_SCRIPT.chmod(0o755)


# ================================================================
# 2. SYNC LATEST FILES FROM S3
# ================================================================

print("=" * 70)
print("STEP 1 — SYNC LATEST STAGE 3 FILES")
print("=" * 70)

sync = subprocess.run(
    ["bash", str(SYNC_SCRIPT)],
    cwd=str(BASE_DIR),
    capture_output=True,
    text=True
)

print(sync.stdout)
if sync.stderr:
    print(sync.stderr)

if sync.returncode != 0:
    raise RuntimeError("S3 synchronization failed.")

print("S3 synchronization completed.")


# ================================================================
# 3. VERIFY REQUIRED FILES
# ================================================================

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
    "run_validation_reports.R"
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
    "missing_days_recipe_prep.rds"
]

missing_files = [
    str(CODE_DIR / name)
    for name in required_code_files
    if not (CODE_DIR / name).is_file()
]

missing_files += [
    str(INPUT_DIR / name)
    for name in required_input_files
    if not (INPUT_DIR / name).is_file()
]

if missing_files:
    raise FileNotFoundError(
        "Missing required files:\n" + "\n".join(missing_files)
    )

print(
    f"Verified {len(required_code_files)} code files "
    f"and {len(required_input_files)} input files."
)


# ================================================================
# 4. RESOLVE LATEST COMPLETED STAGE 3 BUSINESS DATE
# ================================================================

print()
print("=" * 70)
print("STEP 2 — RESOLVE LATEST COMPLETED BUSINESS DATE")
print("=" * 70)

date_resolver = r'''
sales <- readRDS(Sys.getenv("SALES_FILE"))
transactions <- readRDS(Sys.getenv("TRANSACTIONS_FILE"))
traffic_history <- readRDS(Sys.getenv("TRAFFIC_HISTORY_FILE"))

# Actual schemas:
# Sales: trans_date
# Transactions: trans_date
# Full traffic history: date

if (!"trans_date" %in% names(sales)) {
    stop("Sales is missing trans_date.")
}

if (!"trans_date" %in% names(transactions)) {
    stop("Transactions is missing trans_date.")
}

if (!"date" %in% names(traffic_history)) {
    stop("Traffic history is missing date.")
}

# Convert to Date objects.
sales_dates <- as.Date(sales$trans_date)
transaction_dates <- as.Date(transactions$trans_date)
traffic_dates <- as.Date(traffic_history$date)

if (all(is.na(sales_dates))) {
    stop("No valid dates found in sales.")
}

if (all(is.na(transaction_dates))) {
    stop("No valid dates found in transactions.")
}

if (all(is.na(traffic_dates))) {
    stop("No valid dates found in traffic history.")
}

# Convert Date values to numeric days for safe comparison.
traffic_numeric <- as.numeric(traffic_dates)

sales_numeric <- unique(
    as.numeric(sales_dates[!is.na(sales_dates)])
)

transaction_numeric <- unique(
    as.numeric(transaction_dates[!is.na(transaction_dates)])
)

traffic_through_numeric <- max(
    traffic_numeric,
    na.rm = TRUE
)

# Find dates present in both sales and transactions.
common_dates <- intersect(
    sales_numeric,
    transaction_numeric
)

# Restrict to dates supported by counter-traffic history.
common_dates <- common_dates[
    common_dates <= traffic_through_numeric
]

if (length(common_dates) == 0) {
    stop("No completed common business date found.")
}

# Select latest completed business date.
latest_numeric <- max(common_dates, na.rm = TRUE)

# Restore Date class explicitly before formatting.
latest_date <- as.Date(
    latest_numeric,
    origin = "1970-01-01"
)

traffic_through <- as.Date(
    traffic_through_numeric,
    origin = "1970-01-01"
)

cat(
    "LATEST_STAGE3_BUSINESS_DATE=",
    format(latest_date, format = "%Y-%m-%d"),
    "\n",
    sep = ""
)

cat(
    "COUNTER_TRAFFIC_THROUGH_DATE=",
    format(traffic_through, format = "%Y-%m-%d"),
    "\n",
    sep = ""
)
'''

date_environment = os.environ.copy()

date_environment.update({
    "SALES_FILE": str(INPUT_DIR / "sales.rds"),
    "TRANSACTIONS_FILE": str(INPUT_DIR / "transactions.rds"),
    "TRAFFIC_HISTORY_FILE": str(
        INPUT_DIR / "full_traffic_history.rds"
    )
})

date_result = subprocess.run(
    [str(RSCRIPT), "-e", date_resolver],
    cwd=str(CODE_DIR),
    env=date_environment,
    capture_output=True,
    text=True
)

if date_result.stdout:
    print(date_result.stdout, end="")

if date_result.stderr:
    print(date_result.stderr, end="")

if date_result.returncode != 0:
    raise RuntimeError(
        "Could not resolve latest Stage 3 business date."
    )

date_match = re.search(
    r"LATEST_STAGE3_BUSINESS_DATE=(\d{4}-\d{2}-\d{2})",
    date_result.stdout
)

if not date_match:
    raise RuntimeError(
        "Date resolver did not return a valid business date."
    )

STAGE3_BUSINESS_DATE = date_match.group(1)

print("Selected business date:", STAGE3_BUSINESS_DATE)


# ================================================================
# 5. CONFIGURE VALIDATION ENVIRONMENT
# ================================================================

validation_environment = os.environ.copy()

validation_environment.update({

    "PATH": (
        f"{R_ENV_DIR / 'bin'}:"
        f"{os.environ.get('PATH', '')}"
    ),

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

    # Explicit latest Stage 3 business date.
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

    "YOY_TRAFFIC_HISTORY_FILE": str(
        INPUT_DIR / "full_traffic_history.rds"
    ),

    "YOY_COUNTER_LOCATIONS_FILE": str(
        INPUT_DIR / "traff_locs_tbl.rds"
    ),

    "YOY_CALENDAR_FILE": str(
        INPUT_DIR / "time_dimension_tbl.rds"
    ),

    "STAGE3_FINAL_FILE": str(STAGE3_FILE),

    "TIME_DIMENSION_FILE": str(
        INPUT_DIR / "time_dimension_tbl.rds"
    ),

    "VALIDATION_DIR": str(VALIDATION_DIR),
    "REPORT_DIR": str(REPORT_DIR)
})


# ================================================================
# 6. CLEAR PREVIOUS LOCAL OUTPUTS
# ================================================================

print()
print("STEP 3 — CLEAR PREVIOUS LOCAL OUTPUTS")

for directory in [VALIDATION_DIR, REPORT_DIR]:

    directory.mkdir(parents=True, exist_ok=True)

    for item in directory.iterdir():

        if item.is_file() or item.is_symlink():
            item.unlink()

        elif item.is_dir():
            shutil.rmtree(item)

print("Previous local validation outputs cleared.")


# ================================================================
# 7. CHECK R SCRIPT SYNTAX
# ================================================================

print()
print("=" * 70)
print("STEP 4 — CHECK R SCRIPT SYNTAX")
print("=" * 70)

for filename in required_code_files:

    file_path = CODE_DIR / filename

    check = subprocess.run(
        [
            str(RSCRIPT),
            "-e",
            (
                f"parse(file={str(file_path)!r}); "
                f"cat('SYNTAX OK: {filename}\\n')"
            )
        ],
        cwd=str(CODE_DIR),
        env=validation_environment,
        capture_output=True,
        text=True
    )

    if check.stdout:
        print(check.stdout, end="")

    if check.stderr:
        print(check.stderr, end="")

    if check.returncode != 0:
        raise RuntimeError(
            f"R syntax check failed: {filename}"
        )

print("All R scripts passed syntax checks.")


# ================================================================
# 8. EXECUTE VALIDATION RUNNER
# ================================================================

print()
print("=" * 70)
print("STEP 5 — EXECUTE ALL VALIDATION REPORTS")
print("=" * 70)

print("Stage 3 business date:", STAGE3_BUSINESS_DATE)

run_timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")

log_file = (
    LOG_DIR /
    f"stage3_validation_{run_timestamp}.log"
)

print("Runner:", RUNNER_FILE)
print("Log:", log_file)

with log_file.open("w", encoding="utf-8") as log_handle:

    process = subprocess.Popen(
        [str(RSCRIPT), str(RUNNER_FILE)],
        cwd=str(CODE_DIR),
        env=validation_environment,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        bufsize=1
    )

    if process.stdout is None:
        raise RuntimeError(
            "Could not capture validation output."
        )

    for line in process.stdout:

        print(line, end="")

        log_handle.write(line)
        log_handle.flush()

    return_code = process.wait()

if return_code != 0:
    raise RuntimeError(
        f"Validation runner failed with exit code {return_code}. "
        f"Check log: {log_file}"
    )


# ================================================================
# 9. VERIFY FOUR FINAL REPORTS
# ================================================================

print()
print("=" * 70)
print("STEP 6 — VERIFY FINAL REPORTS")
print("=" * 70)

expected_types = {
    "daily",
    "weekly",
    "monthly",
    "yoy"
}

reports = sorted(
    REPORT_DIR.glob("*.xlsx")
)

reports_by_type = {}

for report in reports:

    report_type = report.name.split("_", 1)[0].lower()

    reports_by_type.setdefault(
        report_type, []
    ).append(report)

missing_types = (
    expected_types - set(reports_by_type)
)

unexpected_types = (
    set(reports_by_type) - expected_types
)

duplicates = {
    report_type: files
    for report_type, files in reports_by_type.items()
    if len(files) != 1
}

if (
    missing_types
    or unexpected_types
    or duplicates
    or len(reports) != 4
):

    raise RuntimeError(
        "Report verification failed.\n"
        f"Missing: {sorted(missing_types)}\n"
        f"Unexpected: {sorted(unexpected_types)}\n"
        f"Duplicates: {list(duplicates)}\n"
        f"Found: {[p.name for p in reports]}"
    )

for report_type in [
    "daily",
    "weekly",
    "monthly",
    "yoy"
]:

    report = reports_by_type[report_type][0]

    if report.stat().st_size == 0:
        raise RuntimeError(
            f"Generated report is empty: {report}"
        )

    print(
        f"{report_type.upper():8} "
        f"{report.name} "
        f"({report.stat().st_size:,} bytes)"
    )


# ================================================================
# 10. COMPLETION
# ================================================================

print()
print("=" * 70)
print("STAGE 3 VALIDATION REPORTS COMPLETED")
print("=" * 70)

print("Business date:", STAGE3_BUSINESS_DATE)
print("Reports directory:", REPORT_DIR)
print("Execution log:", log_file)

print()
print("GENERATED REPORTS:")
print("1. Daily")
print("2. Weekly")
print("3. Monthly")
print("4. Year-over-Year")
