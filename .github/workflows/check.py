#!/usr/bin/env python3
"""
Stage 4 - Daily validation report

Pipeline position:
    Stage 4 Module 04 (CDS incremental export)
        -> this script
        -> daily_validation.csv

Input:
    The full Module 03 traffic output:
    traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv

Do not use cds_traffic.csv as this report input. The daily report needs
the full Stage 4 dataset, including banner and complete_day_status.

Required columns:
    banner, ssc_store_number, trans_date, traffic_out,
    complete_day_status

Status meanings used by this report:
    complete      : actual traffic
    missing       : Stage 3 / Model 1 predicted traffic
    imputed       : Stage 4 / Model 2 predicted traffic
    complete_zero : zero-transaction counter-store record

Output:
    /opt/ml/processing/output/daily_validation/daily_validation.csv

Set STAGE4_OUTPUT_CSV in the SageMaker ProcessingStep to the mounted
CSV path from the preceding Stage 4 step.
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
        "/opt/ml/processing/input/stage4-output/"
        "traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv",
    )
)

REPORT_OUTPUT_DIR = Path(
    os.environ.get(
        "DAILY_VALIDATION_OUTPUT_DIR",
        "/opt/ml/processing/output/daily_validation",
    )
)

REPORT_FILE_NAME = os.environ.get(
    "DAILY_REPORT_FILE_NAME",
    "daily_validation.csv",
)

# Optional. If supplied, report only this date (YYYY-MM-DD).
# If not supplied, generate one daily row per brand/date in the input.
STAGE4_RUN_DATE = os.environ.get("STAGE4_RUN_DATE", "").strip()


# ---------------------------------------------------------------------
# LOGGING
# ---------------------------------------------------------------------

logging.basicConfig(
    level=logging.INFO,
    format="%(asctime)s | %(levelname)s | %(message)s",
    handlers=[logging.StreamHandler(sys.stdout)],
)
logger = logging.getLogger("stage4_daily_validation")


# ---------------------------------------------------------------------
# INPUT VALIDATION
# ---------------------------------------------------------------------

REQUIRED_COLUMNS = {
    "banner",
    "ssc_store_number",
    "trans_date",
    "traffic_out",
    "complete_day_status",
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
            "Mount the preceding Stage 4 output in this ProcessingStep "
            "and set STAGE4_OUTPUT_CSV to its container path."
        )

    if input_path.stat().st_size == 0:
        raise ValueError(f"Stage 4 final CSV is empty: {input_path}")

    logger.info("Reading Stage 4 output: %s", input_path)
    df = pd.read_csv(input_path, low_memory=False)

    if df.empty:
        raise ValueError("Stage 4 final CSV contains no records.")

    missing_columns = sorted(REQUIRED_COLUMNS - set(df.columns))
    if missing_columns:
        raise ValueError(
            "Stage 4 final CSV is missing required columns: "
            f"{missing_columns}. Available columns: {list(df.columns)}"
        )

    # Module 03 writes CSV with write.csv(), which includes a row-name
    # column by default. It is intentionally ignored by this report.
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

    observed_statuses = set(df["complete_day_status"].dropna().unique())
    unexpected_statuses = sorted(observed_statuses - VALID_STATUSES)
    if unexpected_statuses:
        raise ValueError(
            "Unexpected complete_day_status values: "
            f"{unexpected_statuses}. Expected: {sorted(VALID_STATUSES)}"
        )

    if df["complete_day_status"].isna().any():
        raise ValueError("Stage 4 output contains blank status values.")

    # One record per brand/store/date is required for store-day counts.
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
            "brand/store/date rows. Daily store-day metrics would be "
            f"incorrect. Example duplicate keys: {examples}"
        )

    logger.info("Loaded %s rows.", f"{len(df):,}")
    logger.info(
        "Input date range: %s to %s",
        df["trans_date"].min().date(),
        df["trans_date"].max().date(),
    )
    logger.info("Brands found: %s", df["banner"].nunique())

    return df


# ---------------------------------------------------------------------
# DAILY REPORT
# ---------------------------------------------------------------------

def build_daily_report(df: pd.DataFrame) -> pd.DataFrame:
    """
    Generate one row per brand and date.

    Received stores = stores with actual (complete) or complete_zero
    records. Predicted rows are not counted as received source records.
    """

    report_rows: list[dict] = []

    grouped = df.groupby(
        ["banner", "trans_date"],
        sort=True,
        dropna=False,
    )

    for (brand, report_date), group in grouped:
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

        actual_traffic = float(
            group.loc[actual_mask, "traffic_out"].sum()
        )
        predicted_traffic = float(
            group.loc[predicted_mask, "traffic_out"].sum()
        )
        final_traffic = float(group["traffic_out"].sum())

        report_rows.append(
            {
                "brand": str(brand),
                "date": pd.Timestamp(report_date).date().isoformat(),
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
        "date",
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
        raise ValueError("Daily report contains no rows.")

    return report.sort_values(
        ["date", "brand"],
        kind="stable",
    ).reset_index(drop=True)


# ---------------------------------------------------------------------
# SAVE REPORT
# ---------------------------------------------------------------------

def save_daily_report(report: pd.DataFrame) -> Path:
    REPORT_OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    output_path = REPORT_OUTPUT_DIR / REPORT_FILE_NAME

    report.to_csv(output_path, index=False)

    if not output_path.is_file() or output_path.stat().st_size == 0:
        raise RuntimeError("Daily report was not written successfully.")

    logger.info("Daily report saved: %s", output_path)
    return output_path


# ---------------------------------------------------------------------
# MAIN
# ---------------------------------------------------------------------

def main() -> None:
    logger.info("=" * 65)
    logger.info("STAGE 4 DAILY VALIDATION STARTED")
    logger.info("=" * 65)

    stage4_df = load_stage4_output(STAGE4_OUTPUT_CSV)

    if STAGE4_RUN_DATE:
        selected_date = pd.to_datetime(
            STAGE4_RUN_DATE, errors="raise"
        ).normalize()

        stage4_df = stage4_df.loc[
            stage4_df["trans_date"].eq(selected_date)
        ].copy()

        if stage4_df.empty:
            raise ValueError(
                f"No Stage 4 records found for run date "
                f"{selected_date.date()}."
            )

        logger.info("Reporting date: %s", selected_date.date())
    else:
        logger.info(
            "Generating daily reports for all dates in the Stage 4 output."
        )

    report = build_daily_report(stage4_df)
    report_path = save_daily_report(report)

    logger.info("-" * 65)
    logger.info("DAILY REPORT SUMMARY")
    logger.info("Report rows: %s", f"{len(report):,}")
    logger.info("Brands: %s", report["brand"].nunique())
    logger.info("Dates: %s", report["date"].nunique())
    logger.info("Actual rows: %s", f"{report['actual_rows'].sum():,}")
    logger.info("Predicted rows: %s", f"{report['predicted_rows'].sum():,}")
    logger.info(
        "Complete-zero rows: %s",
        f"{report['complete_zero_rows'].sum():,}",
    )
    logger.info("Report: %s", report_path)
    logger.info("STAGE 4 DAILY VALIDATION COMPLETED")
    logger.info("=" * 65)


if __name__ == "__main__":
    try:
        main()
    except Exception:
        logger.exception("STAGE 4 DAILY VALIDATION FAILED")
        raise
