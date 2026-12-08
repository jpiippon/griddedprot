#!/usr/bin/env python3
"""
2026-04-23 MY

Expand rows in a CSV by composite crop lookup.

For each row in the input CSV whose 'crop' matches a GAEZ_code in the lookup,
duplicate that row for each corresponding SPAM_code in the lookup table,
replacing 'crop' with the SPAM_code.

"TROF", "TEMF", "VEGE" are in SPAM but not in GAEZ, so we can't do pixel-level comparison for them. We use all crop country means for those crops instead, 
and add those as rows with GID_1 = "ADM0" in the expanded CSV.


RUN:

python 01_C_expand_sigma_tables.py --spam-version v1 # or v2, depending on which SPAM version you want to use for the output filenames.
python 01_C_expand_sigma_tables.py --plots

"""

from pathlib import Path
import argparse
import logging

import numpy as np
import pandas as pd

# plotting optional
try:
    import seaborn as sns
    import matplotlib.pyplot as plt
    PLOTTING_AVAILABLE = True
except Exception:
    PLOTTING_AVAILABLE = False

logging.basicConfig(level=logging.INFO, format="%(levelname)s: %(message)s")


# --- Project paths (adjust base if needed) ---
BASE = Path("/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot")
SPAM_TABLES_DIR = BASE / "Data" / "01_sigma_tables"


# --- crop lookup composite (from Reeti's R tribble) ---
CROP_LOOKUP_COMPOSITE = [
    {"match_name": "POTSWPO",  "SPAM_codes": ["POTA", "SWPO"],                          "GAEZ_code": "POT"},
    {"match_name": "YAMSORTS", "SPAM_codes": ["YAMS", "ORTS"],                          "GAEZ_code": "ORT"},
    {"match_name": "MILLETS",  "SPAM_codes": ["PMIL", "MILL"],                          "GAEZ_code": "MLT"},
    {"match_name": "PULSES",   "SPAM_codes": ["BEAN", "CHIC", "COWP", "PIGE", "OPUL", "LENT"], "GAEZ_code": "PLS"},
    {"match_name": "BANANAPLNT","SPAM_codes": ["BANA", "PLNT"],                         "GAEZ_code": "BAN"},
]
GAEZ_TO_SPAM = {e["GAEZ_code"]: e["SPAM_codes"] for e in CROP_LOOKUP_COMPOSITE}



# -----------------------
# FUNCTIONS:
# -----------------------
def expand_sigma_by_spam(input_csv: Path):
    df = pd.read_csv(input_csv)
    expanded_rows = []
    for _, row in df.iterrows():
        crop = row.get("crop")
        if pd.isna(crop):
            expanded_rows.append(row)
            continue
        if crop in GAEZ_TO_SPAM:
            for spam_code in GAEZ_TO_SPAM[crop]:
                new_row = row.copy()
                new_row["crop"] = spam_code
                expanded_rows.append(new_row)
        else:
            expanded_rows.append(row)
    expanded_df = pd.DataFrame(expanded_rows)


    return expanded_df


def f_dist_sigma(df: pd.DataFrame, group_vars):
    """
    Compute distribution summaries for sigma_spam grouped by 'crop' + group_vars.
    Skips groups with all-NaN sigma_spam.
    """
    if isinstance(group_vars, str):
        group_vars = [group_vars]
    cols = ["crop"] + list(group_vars)
    if "sigma_spam" not in df.columns:
        raise KeyError("Input DataFrame must contain 'sigma_spam' column")

    # Drop rows where sigma_spam is NaN
    dropped_rows = df[df["sigma_spam"].isna()]
    if not dropped_rows.empty:
        print("Rows dropped due to missing sigma_spam:")
        print(dropped_rows)
    else:
        print("No rows dropped due to missing sigma_spam.")

    # Now drop them for further processing
    df_valid = df.dropna(subset=["sigma_spam"])
    print(f"After dropping {len(dropped_rows)} NaN sigma_spam, {len(df_valid)} rows remain (out of {len(df)})")

    # Group and aggregate only if group has at least one valid value
    grouped = df_valid.groupby(cols, dropna=False)["sigma_spam"]
    out = grouped.agg(
        n_pixels=lambda x: x.size,
        sigma_mean=lambda x: np.nanmean(x) if x.size > 0 else np.nan,
        sigma_sd=lambda x: np.nanstd(x, ddof=1) if x.size > 1 else np.nan,
        sigma_median=lambda x: np.nanmedian(x) if x.size > 0 else np.nan,
        sigma_p05=lambda x: np.nanpercentile(x, 5) if x.size > 0 else np.nan,
        sigma_p25=lambda x: np.nanpercentile(x, 25) if x.size > 0 else np.nan,
        sigma_p75=lambda x: np.nanpercentile(x, 75) if x.size > 0 else np.nan,
        sigma_p95=lambda x: np.nanpercentile(x, 95) if x.size > 0 else np.nan,
    ).reset_index()
    return out.reset_index(drop=True)


def compute_distributions(expanded_df: pd.DataFrame, OUT_DIR):
    """
    Compute ADM1, country, and global aggregates for sigma_spam.
    """
    df = expanded_df.copy()

    # ADM1-level: group by crop, GID_1, NAME_1, GID_0, COUNTRY
    adm1_group_vars = []
    for col in ["GID_1", "adm1_country_gid"]:
        if col in df.columns:
            adm1_group_vars.append(col)
    if adm1_group_vars:
        dist_adm1 = f_dist_sigma(df, adm1_group_vars)
        logging.info("Computed dist_adm1")
    else:
        dist_adm1 = pd.DataFrame()
        logging.warning("ADM1 grouping not possible due to missing columns.")

    # Country-level: group by crop, GID_0, COUNTRY
    country_group_vars = []
    for col in ["adm1_country_gid"]:
        if col in df.columns:
            country_group_vars.append(col)
    if country_group_vars:
        dist_country = f_dist_sigma(df, country_group_vars)
        print(dist_country.head())
        logging.info("Computed dist_country")
    else:
        dist_country = pd.DataFrame()
        logging.warning("Country grouping not possible due to missing columns.")

    # Global: all rows, per crop
    if "sigma_spam" in df.columns and "crop" in df.columns:
        dist_global = df.groupby("crop")["sigma_spam"].agg(
            n_pixels="size",
            sigma_mean="mean",
            sigma_sd="std",
            sigma_median="median",
            sigma_p05=lambda x: np.nanpercentile(x.dropna(), 5) if x.count() > 0 else np.nan,
            sigma_p25=lambda x: np.nanpercentile(x.dropna(), 25) if x.count() > 0 else np.nan,
            sigma_p75=lambda x: np.nanpercentile(x.dropna(), 75) if x.count() > 0 else np.nan,
            sigma_p95=lambda x: np.nanpercentile(x.dropna(), 95) if x.count() > 0 else np.nan,
        ).reset_index()
        logging.info("Computed dist_global")
    else:
        dist_global = pd.DataFrame()
        logging.warning("Global summary not possible due to missing columns.")

    return {
        "dist_adm1": dist_adm1,
        "dist_country": dist_country,
        "dist_global": dist_global,
    }

def plot_hist_with_stats(data, color, **kwargs):
    ax = plt.gca()
    sns.histplot(data["sigma_spam"], bins=60, color=color, ax=ax)
    # Compute stats
    median = np.nanmedian(data["sigma_spam"])
    std = np.nanstd(data["sigma_spam"], ddof=1)
    # Annotate
    ax.text(
        0.98, 0.98,
        f"median={median:.3f}\nstd={std:.3f}",
        ha="right", va="top",
        transform=ax.transAxes,
        fontsize=8,
        bbox=dict(facecolor="white", alpha=0.7, edgecolor="none")
    )

def make_basic_plots(df: pd.DataFrame, output_png, spamversion, all_match_names=None):
    """Minimal diagnostics: histogram of sigma_spam faceted by crop (if seaborn available)."""
    if not PLOTTING_AVAILABLE:
        logging.warning("Plotting requested but seaborn/matplotlib not available; skipping plots.")
        return
    if "sigma_spam" not in df.columns or "crop" not in df.columns:
        logging.warning("Data lacks 'sigma_spam' or 'crop'; cannot plot.")
        return
    if all_match_names is None:
        all_match_names = sorted(df["crop"].dropna().unique())
    # sample for plotting if huge
    sample_df = df.sample(frac=0.1, random_state=1) if len(df) > 200000 else df
    g = sns.FacetGrid(sample_df, col="crop", col_wrap=7, sharex=False, sharey=False)
    g.map_dataframe(plot_hist_with_stats)
    g.fig.suptitle(f'SPAM2020{spamversion} vs. GAEZ, \nHierarchical Allocation Uncertainty (CV)')
    plt.tight_layout()
    plt.subplots_adjust(top=0.92)
    pfile = output_png
    g.savefig(pfile, dpi=150)
    logging.info("Saved plot: %s", pfile)

def add_country_mean_rows(expanded_df): # 
    """
    For each country, calculate means for all float columns across all crops,
    set non-float columns (e.g. GID_1) to 'ADM0', and append these rows to expanded_df.
    """
    float_cols = expanded_df.select_dtypes(include='float').columns.tolist()
    # Compute country means for all float columns
    country_means = (
        expanded_df
        .dropna(subset=float_cols)
        .groupby("adm1_country_gid")[float_cols]
        .mean()
        .reset_index()
    )
    # Identify columns that are country IDs and should be preserved
    country_id_cols = {"adm1_country_gid", "GID_0", "COUNTRY"}

    non_float_cols = [col for col in expanded_df.columns if col not in float_cols]
    for col in non_float_cols:
        if col == "GID_1":
            country_means[col] = "ADM0"
        elif col == "crop":
            country_means[col] = "ALL_CROPS"
        elif col == "sigma_regional_method":
            country_means[col] = "all_crop_country_mean"
        elif col in country_id_cols:
            # Do not overwrite country ID columns
            continue
        else:
            country_means[col] = None  # or another placeholder if you prefer

    # Reorder columns to match expanded_df
    country_means = country_means[expanded_df.columns]
    print(country_means.head())
    # Concatenate to expanded_df
    expanded_df = pd.concat([expanded_df, country_means], ignore_index=True)

    return expanded_df

# -----------------------
# main
# -----------------------
def main(spam_version: str = "V2", plots: bool = False):
    spam_version = spam_version
    OUT_DIR = SPAM_TABLES_DIR / spam_version 
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    input_csv = OUT_DIR / "sigma_by_adm1_crop.csv"
    output_csv = OUT_DIR / f"sigma_by_adm1_crop_expanded_{spam_version}.csv"
    output_png = OUT_DIR / f"plot_global_sigma_bycrop_{spam_version}.png"
    sigma_path   = OUT_DIR / "sigma_by_adm1_crop-expanded.parquet"
    #country_path = out_dir / "sigma_country_fallback-expanded.parquet"

    if not input_csv.exists():
        logging.error("Input CSV not found: %s", input_csv)
        return

    expanded_df = expand_sigma_by_spam(input_csv)
    # run distributions / diagnostics
    results = compute_distributions(expanded_df, OUT_DIR)

    expanded_df = add_country_mean_rows(expanded_df)

    # ── Save outputs ─────────────────────────────────────────────────────────

    expanded_df.to_parquet(sigma_path)
    #country_stats.to_parquet(country_path)

    # Write CSVs from results
    expanded_df.to_csv(output_csv, index=False)
    logging.info("Wrote expanded CSV: %s", output_csv)

    if not results["dist_adm1"].empty:
        results["dist_adm1"].to_csv(OUT_DIR / "gaez_spam_dist_adm1.csv", index=False)
        logging.info("Saved dist_adm1")
    if not results["dist_country"].empty:
        results["dist_country"].to_csv(OUT_DIR / "gaez_spam_dist_country.csv", index=False)
        logging.info("Saved dist_country")
    if not results["dist_global"].empty:
        results["dist_global"].to_csv(OUT_DIR / "gaez_spam_dist_global.csv", index=False)
        logging.info("Saved dist_global")
    # Write expanded parquet with country means added
    expanded_df.to_parquet(OUT_DIR / f"sigma_by_adm1_crop_expanded_{spam_version}.parquet", index=False)
    logging.info("Wrote expanded Parquet: %s", OUT_DIR / f"sigma_by_adm1_crop_expanded_{spam_version}.parquet")

    if plots:
        make_basic_plots(expanded_df, output_png=output_png, spamversion = spam_version)

    logging.info("All outputs written to %s", OUT_DIR)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Expand sigma_by_adm1_crop.csv and compute distribution summaries.")
    parser.add_argument("--spam-version", dest="spam_version", default="V2", help="SPAM version token (v1 or V2). Default: V2")
    parser.add_argument("--plots", dest="plots", action="store_true", help="Produce diagnostic plots (default: False)")
    args = parser.parse_args()
    main(args.spam_version, args.plots)