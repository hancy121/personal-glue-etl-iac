"""
Simple FY2027 vs FY2026 store-day YoY comparison.

Matching key:
    Store + brand + fiscal week + weekday

Classification:
    complete + valid traffic_out       -> ACTUAL
    missing + valid traffic_out        -> PREDICTED
    complete_zero + traffic_out == 0   -> CONFIRMED_ZERO
    complete_zero + traffic_out != 0   -> REVIEW
    anything else                      -> UNKNOWN

Comparisons:
    Actual:    ACTUAL vs ACTUAL
    Predicted: PREDICTED vs PREDICTED
    Final:     ACTUAL/PREDICTED/CONFIRMED_ZERO vs same eligible final classes

No minimum coverage threshold. One input CSV. One output CSV.
"""

from pathlib import Path

import numpy as np
import pandas as pd


# ----------------------------- CONFIGURATION -----------------------------

PRIOR_FY = 2026
CURRENT_FY = 2027

BASE_DIR = Path(__file__).resolve().parents[1]
INPUT_FILE = BASE_DIR / "input" / "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
OUTPUT_FILE = BASE_DIR / "output" / "year_over_year_summary.csv"

MATCH_KEYS = [
    "ssc_store_number",
    "banner",
    "fiscal_week",
    "day_of_week",
]


# ----------------------------- LOAD DATA ----------------------------------

def load_data():
    required = [
        "ssc_store_number",
        "banner",
        "fiscal_year",
        "fiscal_week",
        "day_of_week",
        "traffic_out",
        "complete_day_status",
    ]

    if not INPUT_FILE.exists():
        raise FileNotFoundError(f"Input CSV not found: {INPUT_FILE}")

    df = pd.read_csv(INPUT_FILE, low_memory=False)

    missing = [column for column in required if column not in df.columns]
    if missing:
        raise ValueError(f"Missing required columns: {missing}")

    df = df[required].copy()

    df["ssc_store_number"] = df["ssc_store_number"].astype("string").str.strip()
    df["banner"] = df["banner"].astype("string").str.strip().str.upper()
    df["complete_day_status"] = (
        df["complete_day_status"].astype("string").str.strip().str.lower()
    )

    for column in ["fiscal_year", "fiscal_week", "day_of_week", "traffic_out"]:
        df[column] = pd.to_numeric(df[column], errors="coerce")

    df = df.dropna(
        subset=[
            "ssc_store_number",
            "banner",
            "fiscal_year",
            "fiscal_week",
            "day_of_week",
        ]
    ).copy()

    df[["fiscal_year", "fiscal_week", "day_of_week"]] = df[
        ["fiscal_year", "fiscal_week", "day_of_week"]
    ].astype(int)

    df = df[
        df["ssc_store_number"].ne("")
        & df["banner"].ne("")
        & df["day_of_week"].between(1, 7)
    ].copy()

    return df


# ----------------------------- CLASSIFY TRAFFIC --------------------------

def classify_traffic(df):
    valid_traffic = (
        df["traffic_out"].notna()
        & np.isfinite(df["traffic_out"])
        & df["traffic_out"].ge(0)
    )

    status = df["complete_day_status"]
    traffic = df["traffic_out"]

    df["traffic_class"] = "UNKNOWN"

    df.loc[status.eq("complete") & valid_traffic, "traffic_class"] = "ACTUAL"
    df.loc[status.eq("missing") & valid_traffic, "traffic_class"] = "PREDICTED"

    df.loc[
        status.eq("complete_zero") & traffic.eq(0),
        "traffic_class",
    ] = "CONFIRMED_ZERO"

    df.loc[
        status.eq("complete_zero") & traffic.notna() & traffic.ne(0),
        "traffic_class",
    ] = "REVIEW"

    return df


# ----------------------------- SET FY2027 CUTOFF -------------------------

def select_comparison_period(df):
    current = df[df["fiscal_year"].eq(CURRENT_FY)]

    if current.empty:
        raise ValueError(f"No data found for FY{CURRENT_FY}.")

    latest = current[["fiscal_week", "day_of_week"]].sort_values(
        ["fiscal_week", "day_of_week"]
    ).iloc[-1]

    cutoff_week = int(latest["fiscal_week"])
    cutoff_weekday = int(latest["day_of_week"])

    through_cutoff = (
        df["fiscal_week"].lt(cutoff_week)
        | (
            df["fiscal_week"].eq(cutoff_week)
            & df["day_of_week"].le(cutoff_weekday)
        )
    )

    selected = df[
        df["fiscal_year"].isin([PRIOR_FY, CURRENT_FY]) & through_cutoff
    ].copy()

    return selected, cutoff_week, cutoff_weekday


# ----------------------------- MATCH AND SUMMARIZE -----------------------

def compare_metric(df, metric_name, allowed_classes):
    metric_df = df[df["traffic_class"].isin(allowed_classes)].copy()

    prior = metric_df[metric_df["fiscal_year"].eq(PRIOR_FY)][
        MATCH_KEYS + ["traffic_out"]
    ].rename(columns={"traffic_out": "prior_traffic"})

    current = metric_df[metric_df["fiscal_year"].eq(CURRENT_FY)][
        MATCH_KEYS + ["traffic_out"]
    ].rename(columns={"traffic_out": "current_traffic"})

    # Duplicate store-days would make the comparison ambiguous.
    for year, year_df in [(PRIOR_FY, prior), (CURRENT_FY, current)]:
        duplicate_rows = year_df.duplicated(MATCH_KEYS, keep=False)
        if duplicate_rows.any():
            examples = year_df.loc[duplicate_rows, MATCH_KEYS].head(5)
            raise ValueError(
                f"Duplicate store-day rows in FY{year} for {metric_name}:\n"
                f"{examples.to_string(index=False)}"
            )

    matched = prior.merge(current, on=MATCH_KEYS, how="inner")

    if matched.empty:
        return pd.DataFrame()

    result = (
        matched.groupby("banner", as_index=False)
        .agg(
            prior_traffic=("prior_traffic", "sum"),
            current_traffic=("current_traffic", "sum"),
            matched_stores=("ssc_store_number", "nunique"),
            matched_store_days=("ssc_store_number", "size"),
        )
        .rename(columns={"banner": "Brand"})
    )

    difference = result["current_traffic"] - result["prior_traffic"]

    result["Metric"] = metric_name
    result["Traffic_Difference"] = difference
    result["YoY_Percent"] = np.where(
        result["prior_traffic"].ne(0),
        difference / result["prior_traffic"].abs() * 100,
        np.nan,
    )

    return result.rename(
        columns={
            "prior_traffic": f"FY{PRIOR_FY}_Traffic",
            "current_traffic": f"FY{CURRENT_FY}_Traffic",
            "matched_stores": "Matched_Stores",
            "matched_store_days": "Matched_Store_Days",
        }
    )


# ----------------------------- MAIN ---------------------------------------

def main():
    print("Starting YoY comparison...")

    df = classify_traffic(load_data())

    if not {PRIOR_FY, CURRENT_FY}.issubset(set(df["fiscal_year"].unique())):
        raise ValueError(f"Both FY{PRIOR_FY} and FY{CURRENT_FY} must exist in the CSV.")

    comparison_df, cutoff_week, cutoff_weekday = select_comparison_period(df)

    print(f"Comparing FY{PRIOR_FY} vs FY{CURRENT_FY}")
    print(f"FY{CURRENT_FY} cutoff: Week {cutoff_week}, weekday {cutoff_weekday}")

    results = [
        compare_metric(comparison_df, "Actual", {"ACTUAL"}),
        compare_metric(comparison_df, "Predicted", {"PREDICTED"}),
        compare_metric(
            comparison_df,
            "Final",
            {"ACTUAL", "PREDICTED", "CONFIRMED_ZERO"},
        ),
    ]

    report = pd.concat([part for part in results if not part.empty], ignore_index=True)

    if report.empty:
        raise ValueError("No matched store-day records found for the comparison.")

    # Add an ALL BRANDS total for each metric using the matched pairs.
    all_brand_rows = []
    for metric in report["Metric"].unique():
        metric_rows = report[report["Metric"].eq(metric)]

        prior_total = metric_rows[f"FY{PRIOR_FY}_Traffic"].sum()
        current_total = metric_rows[f"FY{CURRENT_FY}_Traffic"].sum()
        difference = current_total - prior_total

        all_brand_rows.append(
            {
                "Brand": "ALL BRANDS",
                "Metric": metric,
                f"FY{PRIOR_FY}_Traffic": prior_total,
                f"FY{CURRENT_FY}_Traffic": current_total,
                "Traffic_Difference": difference,
                "YoY_Percent": (
                    difference / abs(prior_total) * 100
                    if prior_total != 0 else np.nan
                ),
                "Matched_Stores": metric_rows["Matched_Stores"].sum(),
                "Matched_Store_Days": metric_rows["Matched_Store_Days"].sum(),
            }
        )

    report = pd.concat(
        [report, pd.DataFrame(all_brand_rows)],
        ignore_index=True,
    )

    report["Comparison"] = f"FY{CURRENT_FY} vs FY{PRIOR_FY}"
    report[f"FY{CURRENT_FY}_Cutoff_Week"] = cutoff_week
    report[f"FY{CURRENT_FY}_Cutoff_Weekday"] = cutoff_weekday

    OUTPUT_FILE.parent.mkdir(parents=True, exist_ok=True)
    report.to_csv(OUTPUT_FILE, index=False)

    print(f"Completed. Output saved to: {OUTPUT_FILE}")
    print(report.to_string(index=False))


if __name__ == "__main__":
    main()
