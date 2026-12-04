#!/usr/bin/env python3
"""
Stage 4 - Weekly validation report

Generates one row per brand and fiscal week using:
  - Stage 4 Module 03 final traffic output
  - Existing fiscal calendar: time_dimension_tbl.csv

The report follows the daily validation metric structure, aggregated
across each fiscal week.

Required Stage 4 columns:
  banner, ssc_store_number, trans_date, traffic_out, complete_day_status

Required fiscal calendar columns:
  trans_date, fiscal_year, fiscal_week

Output:
  /opt/ml/processing/output/weekly_validation/weekly_validation.csv
"""

from __future__ import annotations

import logging
import os
import sys
from pathlib import Path

import numpy as np
import pandas as pd


# ---------------------------------------------------------------------
# SAGEMAKER PATH CONFIGURATION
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

REPORT_OUTPUT_DIR = Path(
    os.environ.get(
        "WEEKLY_VALIDATION_OUTPUT_DIR",
        "/opt/ml/processing/output/weekly_validation",
    )
)

REPORT_FILE_NAME = os.environ.get(
    "WEEKLY_REPORT_FILE_NAME",
    "weekly_validation.csv",
)

# Optional. If supplied, only fiscal weeks containing this date are reported.
# Normally leave unset to report all fiscal weeks in the Stage 4 output.
STAGE4_RUN_DATE = os.environ.get("STAGE4_RUN_DATE", "").strip()


# ---------------------------------------------------------------------
# LOGGING
# ---------------------------------------------------------------------

logging.basicConfig(
    level=logging.INFO,
    format="%(asctime)s | %(levelname)s | %(message)s",
    handlers=[logging.StreamHandler(sys.stdout)],
)
logger = logging.getLogger("stage4_weekly_validation")


# ---------------------------------------------------------------------
# INPUT VALIDATION
# ---------------------------------------------------------------------

REQUIRED_STAGE4_COLUMNS = {
    "banner",
    "ssc_store_number",
    "trans_date",
    "traffic_out",
    "complete_day_status",
}

REQUIRED_CALENDAR_COLUMNS = {
    "trans_date",
    "fiscal_year",
    "fiscal_week",
}

VALID_STATUSES = {
    "complete",
    "missing",
    "imputed",
    "complete_zero",
}


def load_stage4_output(input_path: Path) -> pd.DataFrame:
    """Load and validate the full Stage 4 Module 03 output."""

    if not input_path.is_file():
        raise FileNotFoundError(
            f"Stage 4 final CSV was not found: {input_path}. "
            "Check the stage4-final-output ProcessingInput mount."
        )

    if input_path.stat().st_size == 0:
        raise ValueError(f"Stage 4 final CSV is empty: {input_path}")

    logger.info("Reading Stage 4 output: %s", input_path)
    df = pd.read_csv(input_path, low_memory=False)

    if df.empty:
        raise ValueError("Stage 4 final CSV contains no records.")

    missing_columns = sorted(REQUIRED_STAGE4_COLUMNS - set(df.columns))
    if missing_columns:
        raise ValueError(
            "Stage 4 final CSV is missing required columns: "
            f"{missing_columns}. Available columns: {list(df.columns)}"
        )

    df = df.copy()
    df["banner"] = df["banner"].astype("string").str.strip()
    df["ssc_store_number"] = (
        df["ssc_store_number"].astype("string").str.strip()
    )
    df["trans_date"] = pd.to_datetime(
        df["trans_date"], errors="coerce"
    ).dt.normalize()
    df["traffic_out"] = pd.to_numeric(
        df["traffic_out"], errors="coerce"
    )
    df["complete_day_status"] = (
        df["complete_day_status"]
        .astype("string")
        .str.strip()
        .str.lower()
        .str.replace(r"[\s-]+", "_", regex=True)
    )

    if df["banner"].isna().any() or df["banner"].eq("").any():
        raise ValueError("Stage 4 output contains blank banner values.")

    if (
        df["ssc_store_number"].isna().any()
        or df["ssc_store_number"].eq("").any()
    ):
        raise ValueError("Stage 4 output contains blank store identifiers.")

    invalid_dates = int(df["trans_date"].isna().sum())
    if invalid_dates:
        raise ValueError(
            f"{invalid_dates:,} rows have invalid trans_date values."
        )

    invalid_traffic = (
        df["traffic_out"].isna()
        | ~np.isfinite(df["traffic_out"].to_numpy(dtype=float))
    )
    if invalid_traffic.any():
        raise ValueError(
            f"{int(invalid_traffic.sum()):,} rows have missing or "
            "non-finite traffic_out values."
        )

    if df["complete_day_status"].isna().any():
        raise ValueError("Stage 4 output contains blank status values.")

    observed_statuses = set(df["complete_day_status"].unique())
    unexpected_statuses = sorted(observed_statuses - VALID_STATUSES)
    if unexpected_statuses:
        raise ValueError(
            "Unexpected complete_day_status values: "
            f"{unexpected_statuses}. Expected: {sorted(VALID_STATUSES)}"
        )

    duplicate_mask = df.duplicated(
        subset=["banner", "ssc_store_number", "trans_date"],
        keep=False,
    )
    if duplicate_mask.any():
        examples = (
            df.loc[
                duplicate_mask,
                ["banner", "ssc_store_number", "trans_date"],
            ]
            .head(10)
            .astype(str)
            .to_dict("records")
        )
        raise ValueError(
            f"Found {int(duplicate_mask.sum()):,} duplicate "
            "brand/store/date rows. Weekly store-day metrics would be "
            f"incorrect. Example duplicate keys: {examples}"
        )

    logger.info("Loaded %s Stage 4 rows.", f"{len(df):,}")
    logger.info(
        "Stage 4 date range: %s to %s",
        df["trans_date"].min().date(),
        df["trans_date"].max().date(),
    )
    return df


def load_fiscal_calendar(input_path: Path) -> pd.DataFrame:
    """Load the existing fiscal calendar used by Stage 4 Module 00."""

    if not input_path.is_file():
        raise FileNotFoundError(
            f"Fiscal calendar CSV was not found: {input_path}. "
            "Check that time_dimension_tbl.csv exists under "
            "REFERENCE_DATA_S3_URI and is mounted as reference_data."
        )

    if input_path.stat().st_size == 0:
        raise ValueError(f"Fiscal calendar CSV is empty: {input_path}")

    logger.info("Reading fiscal calendar: %s", input_path)
    calendar = pd.read_csv(input_path, low_memory=False)

    missing_columns = sorted(
        REQUIRED_CALENDAR_COLUMNS - set(calendar.columns)
    )
    if missing_columns:
        raise ValueError(
            "Fiscal calendar is missing required columns: "
            f"{missing_columns}. Available columns: {list(calendar.columns)}"
        )

    calendar = calendar[
        ["trans_date", "fiscal_year", "fiscal_week"]
    ].copy()

    calendar["trans_date"] = pd.to_datetime(
        calendar["trans_date"], errors="coerce"
    ).dt.normalize()

    if calendar["trans_date"].isna().any():
        raise ValueError("Fiscal calendar contains invalid trans_date values.")

    for column in ("fiscal_year", "fiscal_week"):
        calendar[column] = calendar[column].astype("string").str.strip()
        if calendar[column].isna().any() or calendar[column].eq("").any():
            raise ValueError(
                f"Fiscal calendar contains blank {column} values."
            )

    duplicate_mask = calendar["trans_date"].duplicated(keep=False)
    if duplicate_mask.any():
        examples = (
            calendar.loc[duplicate_mask, "trans_date"]
            .drop_duplicates()
            .head(10)
            .dt.strftime("%Y-%m-%d")
            .tolist()
        )
        raise ValueError(
            "Fiscal calendar has duplicate trans_date values. "
            f"Examples: {examples}"
        )

    return calendar


# ---------------------------------------------------------------------
# WEEKLY REPORT
# ---------------------------------------------------------------------

def build_weekly_report(
    stage4: pd.DataFrame,
    calendar: pd.DataFrame,
) -> pd.DataFrame:
    """
    Generate one row per brand and fiscal year/week.

    Store counts are distinct stores across the fiscal week.
    Store-day and row counts are summed across the dates in that week.
    Received stores are stores with at least one complete or complete_zero
    record during the week.
    """

    calendar_columns = calendar[
        ["trans_date", "fiscal_year", "fiscal_week"]
    ].copy()

    merged = stage4.merge(
        calendar_columns,
        on="trans_date",
        how="left",
        validate="many_to_one",
        indicator=True,
    )

    unmatched_dates = merged["_merge"].eq("left_only")
    if unmatched_dates.any():
        examples = (
            merged.loc[unmatched_dates, "trans_date"]
            .drop_duplicates()
            .head(10)
            .dt.strftime("%Y-%m-%d")
            .tolist()
        )
        raise ValueError(
            f"{int(unmatched_dates.sum()):,} Stage 4 rows have dates "
            "missing from the fiscal calendar. Example dates: "
            f"{examples}"
        )

    merged = merged.drop(columns=["_merge"])

    if STAGE4_RUN_DATE:
        selected_date = pd.to_datetime(
            STAGE4_RUN_DATE, errors="raise"
        ).normalize()

        selected_rows = merged.loc[
            merged["trans_date"].eq(selected_date)
        ]

        if selected_rows.empty:
            raise ValueError(
                f"No Stage 4 records found for run date "
                f"{selected_date.date()}."
            )

        selected_keys = selected_rows[
            ["fiscal_year", "fiscal_week"]
        ].drop_duplicates()

        merged = merged.merge(
            selected_keys,
            on=["fiscal_year", "fiscal_week"],
            how="inner",
            validate="many_to_one",
        )

        logger.info(
            "Reporting fiscal week(s) containing %s.",
            selected_date.date(),
        )
    else:
        logger.info(
            "Generating weekly reports for all fiscal weeks in Stage 4 output."
        )

    # Get the full fiscal week boundaries from the calendar, not just the
    # dates present in the Stage 4 output.
    week_boundaries = (
        calendar.groupby(
            ["fiscal_year", "fiscal_week"],
            as_index=False,
            sort=True,
        )
        .agg(
            week_start=("trans_date", "min"),
            week_end=("trans_date", "max"),
        )
    )

    merged = merged.merge(
        week_boundaries,
        on=["fiscal_year", "fiscal_week"],
        how="left",
        validate="many_to_one",
    )

    report_rows: list[dict] = []

    grouped = merged.groupby(
        ["banner", "fiscal_year", "fiscal_week", "week_start", "week_end"],
        sort=True,
        dropna=False,
    )

    for (brand, fiscal_year, fiscal_week, week_start, week_end), group in grouped:
        status = group["complete_day_status"]

        actual_mask = status.eq("complete")
        model1_prediction_mask = status.eq("missing")
        model2_prediction_mask = status.eq("imputed")
        predicted_mask = model1_prediction_mask | model2_prediction_mask
        complete_zero_mask = status.eq("complete_zero")
        received_mask = actual_mask | complete_zero_mask

        total_stores = int(group["ssc_store_number"].nunique())
        received_stores = int(
            group.loc[received_mask, "ssc_store_number"].nunique()
        )

        actual_traffic = float(group.loc[actual_mask, "traffic_out"].sum())
        predicted_traffic = float(
            group.loc[predicted_mask, "traffic_out"].sum()
        )
        final_traffic = float(group["traffic_out"].sum())

        report_rows.append(
            {
                "brand": str(brand),
                "fiscal_year": str(fiscal_year),
                "fiscal_week": str(fiscal_week),
                "week_start": pd.Timestamp(week_start).date().isoformat(),
                "week_end": pd.Timestamp(week_end).date().isoformat(),
                "total_stores": total_stores,
                "received_stores": received_stores,
                "total_store_days": int(len(group)),
                "missing_store_days": int(predicted_mask.sum()),
                "actual_rows": int(actual_mask.sum()),
                "predicted_rows": int(predicted_mask.sum()),
                "complete_zero_rows": int(complete_zero_mask.sum()),
                "actual_traffic": round(actual_traffic, 2),
                "predicted_traffic": round(predicted_traffic, 2),
                "final_traffic": round(final_traffic, 2),
                "avg_traffic": (
                    round(final_traffic / total_stores, 2)
                    if total_stores
                    else 0.0
                ),
            }
        )

    columns = [
        "brand",
        "fiscal_year",
        "fiscal_week",
        "week_start",
        "week_end",
        "total_stores",
        "received_stores",
        "total_store_days",
        "missing_store_days",
        "actual_rows",
        "predicted_rows",
        "complete_zero_rows",
        "actual_traffic",
        "predicted_traffic",
        "final_traffic",
        "avg_traffic",
    ]

    report = pd.DataFrame(report_rows, columns=columns)

    if report.empty:
        raise ValueError("Weekly report contains no rows.")

    return report.sort_values(
        ["week_start", "brand"],
        kind="stable",
    ).reset_index(drop=True)


# ---------------------------------------------------------------------
# SAVE REPORT
# ---------------------------------------------------------------------

def save_weekly_report(report: pd.DataFrame) -> Path:
    REPORT_OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    output_path = REPORT_OUTPUT_DIR / REPORT_FILE_NAME

    report.to_csv(output_path, index=False)

    if not output_path.is_file() or output_path.stat().st_size == 0:
        raise RuntimeError("Weekly report was not written successfully.")

    logger.info("Weekly report saved: %s", output_path)
    return output_path


# ---------------------------------------------------------------------
# MAIN
# ---------------------------------------------------------------------

def main() -> None:
    logger.info("=" * 65)
    logger.info("STAGE 4 WEEKLY VALIDATION STARTED")
    logger.info("=" * 65)

    stage4 = load_stage4_output(STAGE4_OUTPUT_CSV)
    calendar = load_fiscal_calendar(FISCAL_CALENDAR_CSV)

    report = build_weekly_report(stage4, calendar)
    report_path = save_weekly_report(report)

    logger.info("-" * 65)
    logger.info("WEEKLY REPORT SUMMARY")
    logger.info("Report rows: %s", f"{len(report):,}")
    logger.info("Brands: %s", report["brand"].nunique())
    logger.info(
        "Fiscal weeks: %s",
        report[["fiscal_year", "fiscal_week"]].drop_duplicates().shape[0],
    )
    logger.info("Actual rows: %s", f"{report['actual_rows'].sum():,}")
    logger.info("Predicted rows: %s", f"{report['predicted_rows'].sum():,}")
    logger.info(
        "Complete-zero rows: %s",
        f"{report['complete_zero_rows'].sum():,}",
    )
    logger.info("Report: %s", report_path)
    logger.info("STAGE 4 WEEKLY VALIDATION COMPLETED")
    logger.info("=" * 65)


if __name__ == "__main__":
    try:
        main()
    except Exception:
        logger.exception("STAGE 4 WEEKLY VALIDATION FAILED")
        raise
