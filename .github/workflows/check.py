#!/usr/bin/env python3
"""
Fiscal period checker for the Final Traffic SageMaker pipeline.

Inputs:
  1. Stage 4 Module 03 final traffic CSV.
  2. Existing fiscal calendar CSV from the reference-data S3 prefix.

Outputs:
  /opt/ml/processing/output/fiscal_flags.json
  /opt/ml/processing/output/fiscal_period_status.csv

The JSON keys weekly, monthly, and yearly are intentionally aligned with
the JsonGet paths used by the current SageMaker pipeline.
"""

from __future__ import annotations

import json
import logging
import os
import sys
from pathlib import Path

import pandas as pd


# ---------------------------------------------------------------------
# CONFIGURATION
# ---------------------------------------------------------------------

STAGE4_OUTPUT_CSV = Path(
    os.environ.get(
        "STAGE4_OUTPUT_CSV",
        "/opt/ml/processing/input/stage4_final/"
        "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv",
    )
)

FISCAL_CALENDAR_CSV = Path(
    os.environ.get(
        "FISCAL_CALENDAR_CSV",
        "/opt/ml/processing/input/reference_data/time_dimension_tbl.csv",
    )
)

OUTPUT_DIR = Path(
    os.environ.get(
        "FISCAL_CHECKER_OUTPUT_DIR",
        "/opt/ml/processing/output",
    )
)

# Optional override. Normally leave unset so the script uses the maximum
# trans_date found in the Stage 4 final output.
STAGE4_RUN_DATE = os.environ.get("STAGE4_RUN_DATE", "").strip()


# ---------------------------------------------------------------------
# LOGGING
# ---------------------------------------------------------------------

logging.basicConfig(
    level=logging.INFO,
    format="%(asctime)s | %(levelname)s | %(message)s",
    handlers=[logging.StreamHandler(sys.stdout)],
)
logger = logging.getLogger("fiscal_period_checker")


# ---------------------------------------------------------------------
# HELPERS
# ---------------------------------------------------------------------

def require_columns(
    dataframe: pd.DataFrame,
    required_columns: set[str],
    label: str,
) -> None:
    missing = sorted(required_columns - set(dataframe.columns))
    if missing:
        raise ValueError(
            f"{label} is missing required columns: {missing}. "
            f"Available columns: {list(dataframe.columns)}"
        )


def parse_dates(series: pd.Series, label: str) -> pd.Series:
    parsed = pd.to_datetime(series, errors="coerce").dt.normalize()
    invalid_count = int(parsed.isna().sum())

    if invalid_count:
        raise ValueError(
            f"{label} contains {invalid_count} invalid or missing date value(s)."
        )

    return parsed


def normalize_period_values(series: pd.Series, label: str) -> pd.Series:
    values = series.astype("string").str.strip()
    invalid = values.isna() | values.eq("")

    if invalid.any():
        raise ValueError(
            f"{label} contains {int(invalid.sum())} missing period value(s)."
        )

    return values


# ---------------------------------------------------------------------
# LOAD INPUTS
# ---------------------------------------------------------------------

def load_inputs() -> tuple[pd.DataFrame, pd.DataFrame]:
    if not STAGE4_OUTPUT_CSV.is_file():
        raise FileNotFoundError(
            f"Stage 4 final CSV not found: {STAGE4_OUTPUT_CSV}. "
            "Check the stage4-final-output ProcessingInput mount and filename."
        )

    if not FISCAL_CALENDAR_CSV.is_file():
        raise FileNotFoundError(
            f"Fiscal calendar CSV not found: {FISCAL_CALENDAR_CSV}. "
            "Check that time_dimension_tbl.csv exists under "
            "REFERENCE_DATA_S3_URI and is mounted as reference_data."
        )

    logger.info("Reading Stage 4 final output...")
    stage4 = pd.read_csv(STAGE4_OUTPUT_CSV, low_memory=False)

    logger.info("Reading fiscal calendar...")
    calendar = pd.read_csv(FISCAL_CALENDAR_CSV, low_memory=False)

    if stage4.empty:
        raise ValueError("Stage 4 final output CSV is empty.")

    if calendar.empty:
        raise ValueError("Fiscal calendar CSV is empty.")

    require_columns(stage4, {"trans_date"}, "Stage 4 final output")
    require_columns(
        calendar,
        {"trans_date", "fiscal_year", "fiscal_month", "fiscal_week"},
        "Fiscal calendar",
    )

    stage4["trans_date"] = parse_dates(
        stage4["trans_date"],
        "Stage 4 trans_date",
    )

    calendar["trans_date"] = parse_dates(
        calendar["trans_date"],
        "Fiscal calendar trans_date",
    )

    for column in ("fiscal_year", "fiscal_month", "fiscal_week"):
        calendar[column] = normalize_period_values(
            calendar[column],
            f"Fiscal calendar {column}",
        )

    duplicate_dates = calendar.loc[
        calendar["trans_date"].duplicated(keep=False),
        "trans_date",
    ].drop_duplicates()

    if not duplicate_dates.empty:
        examples = [
            date.strftime("%Y-%m-%d")
            for date in duplicate_dates.head(10)
        ]
        raise ValueError(
            "Fiscal calendar contains duplicate trans_date values. "
            f"Examples: {examples}"
        )

    return stage4, calendar


# ---------------------------------------------------------------------
# DETERMINE FISCAL PERIOD BOUNDARIES
# ---------------------------------------------------------------------

def determine_periods(
    stage4: pd.DataFrame,
    calendar: pd.DataFrame,
) -> dict:
    if STAGE4_RUN_DATE:
        report_date = pd.to_datetime(
            STAGE4_RUN_DATE,
            format="%Y-%m-%d",
            errors="raise",
        ).normalize()
        date_source = "STAGE4_RUN_DATE environment variable"
    else:
        report_date = stage4["trans_date"].max()
        date_source = "maximum trans_date in Stage 4 final output"

    calendar_row = calendar.loc[
        calendar["trans_date"].eq(report_date)
    ]

    if len(calendar_row) != 1:
        raise ValueError(
            f"Report date {report_date:%Y-%m-%d} must match exactly one "
            "date in the fiscal calendar; "
            f"matches found: {len(calendar_row)}."
        )

    row = calendar_row.iloc[0]
    fiscal_year = row["fiscal_year"]
    fiscal_month = row["fiscal_month"]
    fiscal_week = row["fiscal_week"]

    # Determine period ends from the fiscal calendar, not calendar-month
    # assumptions. Fiscal week is grouped with fiscal year to avoid collisions.
    year_rows = calendar.loc[
        calendar["fiscal_year"].eq(fiscal_year)
    ]

    month_rows = calendar.loc[
        calendar["fiscal_year"].eq(fiscal_year)
        & calendar["fiscal_month"].eq(fiscal_month)
    ]

    week_rows = calendar.loc[
        calendar["fiscal_year"].eq(fiscal_year)
        & calendar["fiscal_week"].eq(fiscal_week)
    ]

    if year_rows.empty or month_rows.empty or week_rows.empty:
        raise ValueError(
            "Could not determine fiscal year, month, or week boundaries "
            "for the Stage 4 report date."
        )

    fiscal_year_end = year_rows["trans_date"].max()
    fiscal_month_end = month_rows["trans_date"].max()
    fiscal_week_end = week_rows["trans_date"].max()

    return {
        "report_date": report_date,
        "date_source": date_source,
        "fiscal_year": str(fiscal_year),
        "fiscal_month": str(fiscal_month),
        "fiscal_week": str(fiscal_week),
        "fiscal_week_end": fiscal_week_end,
        "fiscal_month_end": fiscal_month_end,
        "fiscal_year_end": fiscal_year_end,
        "weekly": bool(report_date == fiscal_week_end),
        "monthly": bool(report_date == fiscal_month_end),
        "yearly": bool(report_date == fiscal_year_end),
    }


# ---------------------------------------------------------------------
# WRITE PIPELINE FLAGS AND AUDIT OUTPUT
# ---------------------------------------------------------------------

def write_outputs(result: dict) -> None:
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)

    # These exact keys and this exact file path are required by the current
    # SageMaker PropertyFile and JsonGet configuration.
    flags = {
        "run_date": result["report_date"].strftime("%Y-%m-%d"),
        "weekly": result["weekly"],
        "monthly": result["monthly"],
        "yearly": result["yearly"],
    }

    audit_row = {
        "run_date": result["report_date"].strftime("%Y-%m-%d"),
        "date_source": result["date_source"],
        "fiscal_year": result["fiscal_year"],
        "fiscal_month": result["fiscal_month"],
        "fiscal_week": result["fiscal_week"],
        "fiscal_week_end": result["fiscal_week_end"].strftime("%Y-%m-%d"),
        "fiscal_month_end": result["fiscal_month_end"].strftime("%Y-%m-%d"),
        "fiscal_year_end": result["fiscal_year_end"].strftime("%Y-%m-%d"),
        "weekly": result["weekly"],
        "monthly": result["monthly"],
        "yearly": result["yearly"],
    }

    flags_path = OUTPUT_DIR / "fiscal_flags.json"
    audit_path = OUTPUT_DIR / "fiscal_period_status.csv"

    with flags_path.open("w", encoding="utf-8") as file:
        json.dump(flags, file, indent=2)

    pd.DataFrame([audit_row]).to_csv(audit_path, index=False)

    logger.info("Saved pipeline flags: %s", flags_path)
    logger.info("Saved fiscal audit CSV: %s", audit_path)
    logger.info("Flags: %s", json.dumps(flags))


# ---------------------------------------------------------------------
# MAIN
# ---------------------------------------------------------------------

def main() -> None:
    logger.info("FISCAL PERIOD CHECKER STARTED")
    logger.info("Stage 4 output: %s", STAGE4_OUTPUT_CSV)
    logger.info("Fiscal calendar: %s", FISCAL_CALENDAR_CSV)
    logger.info("Output directory: %s", OUTPUT_DIR)

    stage4, calendar = load_inputs()
    result = determine_periods(stage4, calendar)

    logger.info(
        "Report date: %s",
        result["report_date"].strftime("%Y-%m-%d"),
    )
    logger.info("Date source: %s", result["date_source"])
    logger.info(
        "Fiscal period: FY%s | Month %s | Week %s",
        result["fiscal_year"],
        result["fiscal_month"],
        result["fiscal_week"],
    )
    logger.info(
        "Fiscal week end: %s",
        result["fiscal_week_end"].strftime("%Y-%m-%d"),
    )
    logger.info(
        "Fiscal month end: %s",
        result["fiscal_month_end"].strftime("%Y-%m-%d"),
    )
    logger.info(
        "Fiscal year end: %s",
        result["fiscal_year_end"].strftime("%Y-%m-%d"),
    )

    write_outputs(result)

    logger.info("Daily report: YES (handled by its separate pipeline step)")
    logger.info("Weekly report due: %s", result["weekly"])
    logger.info("Monthly report due: %s", result["monthly"])
    logger.info("YoY report due: %s", result["yearly"])
    logger.info("FISCAL PERIOD CHECKER COMPLETED")


if __name__ == "__main__":
    main()
