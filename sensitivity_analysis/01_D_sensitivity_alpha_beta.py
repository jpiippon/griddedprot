"""
01_D_sensitivity_alpha_beta.py
============================

Sensitivity analysis for alpha / beta weighting in the MC engine.

The MC engine draws:
    b_reg[r]  ~ N(0, sigma_regional[r])
    eps[i]    ~ N(0, sigma_local[r(i)])

Effective variance per pixel = sigma_local² + sigma_regional²
To apply alpha / beta weighting, we scale the sigma arrays before
passing them to run_mc():
    sigma_local_eff    = sqrt(alpha) * sigma_local
    sigma_regional_eff = sqrt(beta)  * sigma_regional

This makes the effective variance equal to:
    alpha * sigma_local² + beta * sigma_regional²
which is exactly the sigma_spam² formula from the decomposition.

Outputs:
    sensitivity_summary.csv   — per-crop × scenario CV statistics
    sensitivity_summary.parquet

Usage:
    python 01_D_sensitivity_alpha_beta.py # DEFAULT_CROPS
    python 01_D_sensitivity_alpha_beta.py --crops WHEA RICE BAN --n-simulations 200

27 crops, 5 scenarios, 100 simulations each → 13,500 MC runs → 1h18mins on 16-core MacBook Pro M1 Pro (2021) with 100% CPU utilization.

"""

import argparse
import sys
import numpy as np
import polars as pl
from pathlib import Path
import secrets


# ── Import shared utilities from the MC engine ────────────────────────────────
# Keep 02_mc_engine-PRD.py in the same directory, or adjust the import path.
sys.path.insert(0, str(Path(__file__).parent))
from importlib import import_module
mc_engine = import_module("02_mc_engine-PRD")

load_spam         = mc_engine.load_spam
spam_filename     = mc_engine.spam_filename
arr_stats         = mc_engine.arr_stats
build_adm1_mask   = mc_engine.build_adm1_mask
build_sigma_arrays_fallback = mc_engine.build_sigma_arrays_fallback
run_mc            = mc_engine.run_mc

# ─────────────────────────────────────────────────────────────────────────────
# Scenarios
# ─────────────────────────────────────────────────────────────────────────────

SCENARIOS = [
    {"label": "extreme_regional (0.9, 0.1)",   "alpha": 0.9, "beta": 0.1},
    {"label": "extreme_local (0.1, 0.9)", "alpha": 0.1, "beta": 0.9},
    {"label": "local-focused (0.7, 0.3)",   "alpha": 0.7, "beta": 0.3},
    {"label": "regional-focused (0.3, 0.7)", "alpha": 0.3, "beta": 0.7},
    {"label": "equal_weighting (1, 1)", "alpha": 1.0, "beta": 1.0},
]

DEFAULT_CROPS = ["WHEA", "RICE", "BARL", "MAIZ", "SORG", "CASS",
                 "SOYB", "GROU", "CNUT", "OCER", "POT", "ORT",
                 "MLT", "PLS", "BAN"]

ALL_CROPS = [ "WHEA", "RICE", "BARL", "MAIZ", "PMIL", "MILL","SORG",  "OCER", "CASS", "POTA", "SWPO", "YAMS", "ORTS", "BEAN", "CHIC", "COWP", "PIGE", "OPUL", "LENT", "SOYB", "GROU", "CNUT", "BANA", "PLNT", "TROF", "TEMF", "VEGE"]
DEFAULT_CROPS = ALL_CROPS

SPAM_MIN_TONNES = 10


rand_word = secrets.token_hex(4)  # 8 hex chars
print(f"Random word for this run (for traceability): {rand_word}")
# ─────────────────────────────────────────────────────────────────────────────
# CLI
# ─────────────────────────────────────────────────────────────────────────────

def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Alpha/beta sensitivity test for the MC engine.",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter,
    )
    parser.add_argument("--spam-version", type=str, default="V2", choices=["v1", "V2"])
    parser.add_argument("--crops", nargs="+", default=DEFAULT_CROPS, metavar="CROP")
    parser.add_argument(
        "--spam-dir", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/SPAM2020V2/spam2020V2r0_global_production",
    )
    parser.add_argument(
        "--sigma-file", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/01_sigma_tables/V2/sigma_by_adm1_crop_expanded_V2.parquet",
        help="Parquet from 01_C_expand_sigma_tables.py (raw sigma_local / sigma_regional columns).",
    )
    parser.add_argument(
        "--world-polygons", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/article_griddedprot/Data/Input/Polygons/gadm_410-levels.gpkg",
    )
    parser.add_argument(
        "--output-dir", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/01_sensitivity",
    )
    parser.add_argument("--n-simulations", type=int, default=100,
                        help="Keep low (100-200) for sensitivity runs — enough to rank scenarios.")
    parser.add_argument("--seed", type=int, default=42)
    return parser.parse_args()


# ─────────────────────────────────────────────────────────────────────────────
# Main
# ─────────────────────────────────────────────────────────────────────────────

def main() -> None:
    args = parse_args()

    out_dir = Path(args.output_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    # ── Load sigma table ──────────────────────────────────────────────────────
    sigma_path = Path(args.sigma_file)
    if not sigma_path.exists():
        print(f"ERROR: sigma file not found: {sigma_path}")
        sys.exit(1)

    sigma_df = pl.read_parquet(sigma_path)
    print(f"Loaded sigma table: {sigma_df.shape[0]} rows")

    # ── Build ADM_1 mask once (same grid for all crops) ───────────────────────
    print("Building ADM_1 mask …")
    ref_path = spam_filename(args.spam_dir, args.spam_version, args.crops[0])
    _, ref_profile = load_spam(ref_path)
    adm1_mask, adm1_df = build_adm1_mask(args.world_polygons, ref_profile)
    print(f"  {len(adm1_df)} ADM_1 regions on grid.")
  
    # ── Run scenarios ─────────────────────────────────────────────────────────
    records = []

    for crop in args.crops:
        print(f"\n{'='*60}")
        print(f"Crop: {crop}")
 
        spam_path = spam_filename(args.spam_dir, args.spam_version, crop)
        spam_arr, profile = load_spam(spam_path)
        spam_total = np.nansum(spam_arr)

        spam_valid_mask = np.isfinite(spam_arr) & (spam_arr > SPAM_MIN_TONNES)
        valid_px = int(spam_valid_mask.sum())
        print(f"  SPAM valid pixels: {valid_px:,}")
 
        # arr_stats now takes an explicit valid_mask — no more global `valid`
        arr_stats(spam_arr, crop, valid_mask=spam_valid_mask)
 
        # Check if crop is in sigma table
        if crop in sigma_df["crop"].to_list():
            sigma_local_arr, sigma_regional_arr = build_sigma_arrays_fallback(
                sigma_df, adm1_df, crop, global_fallback_sigma=0.20
            )
        else:
            print(f"  WARNING: {crop} not in sigma table — using ALL_CROPS fallback.")
            sigma_local_arr, sigma_regional_arr = build_sigma_arrays_fallback(
                sigma_df, adm1_df, "ALL_CROPS", global_fallback_sigma=0.30
            )
 
        for scenario in SCENARIOS:
            alpha = scenario["alpha"]
            beta  = scenario["beta"]
            label = scenario["label"]

            # Scale sigma arrays to apply alpha / beta weighting
            sigma_local_eff    = np.sqrt(alpha) * sigma_local_arr
            sigma_regional_eff = np.sqrt(beta)  * sigma_regional_arr

            mc_results = run_mc(
                spam                  = spam_arr,
                adm1_mask             = adm1_mask,
                sigma_local_arr       = sigma_local_eff,
                sigma_regional_arr    = sigma_regional_eff,
                n_simulations         = args.n_simulations,
                seed                  = args.seed,
            )
            cv = mc_results["cv"]
            valid_cv = cv[np.isfinite(cv) & (cv >= 0)]

            if len(valid_cv) == 0:
                print(f"  [{label}] No valid CV pixels.")
                continue

            rec = {
                "crop":          crop,
                "scenario":      label,
                "alpha":         alpha,
                "beta":          beta,
                "n_valid_px":    int(len(valid_cv)),
                "cv_median_pct": float(np.median(valid_cv) * 100),
                "cv_mean_pct":   float(np.mean(valid_cv)   * 100),
                "cv_p25_pct":    float(np.percentile(valid_cv, 25) * 100),
                "cv_p75_pct":    float(np.percentile(valid_cv, 75) * 100),
                "cv_p95_pct":    float(np.percentile(valid_cv, 95) * 100),
                # Mean total production across simulations (sanity check:
                # should be ~equal to SPAM total since perturbation is zero-centred)
                "mc_mean_total": float(np.nansum(mc_results["mean"])),
                "spam_total":    spam_total,
                "mc_mean_ratio": float(np.nansum(mc_results["mean"])) / spam_total if spam_total > 0 else None,
            }
            records.append(rec)

            print(
                f"  [{label}]  CV median={rec['cv_median_pct']:.1f}%  "
                f"p25={rec['cv_p25_pct']:.1f}%  p75={rec['cv_p75_pct']:.1f}%  "
                f"p95={rec['cv_p95_pct']:.1f}%"
            )

    # ── Save and print summary ────────────────────────────────────────────────
    results_df = pl.DataFrame(records)

    csv_path     = out_dir / f"sensitivity_summary_{rand_word}.csv"
    #parquet_path = out_dir / "sensitivity_summary.parquet"
    results_df.write_csv(csv_path)
    #results_df.write_parquet(parquet_path)

    print(f"\n{'='*55}")
    print("SENSITIVITY SUMMARY — CV median (%) per crop × scenario")
    print(f"{'='*55}")

    # Pivot for easy reading: crops as rows, scenarios as columns
    pivot = (
        results_df
        .select(["crop", "scenario", "cv_median_pct"])
        .pivot(index="crop", on="scenario", values="cv_median_pct")
    )
    print(pivot)

    # Sensitivity: max spread across scenarios per crop
    scenario_cols = [s["label"] for s in SCENARIOS]
    present_cols  = [c for c in scenario_cols if c in pivot.columns]

    if len(present_cols) >= 2:
        spread = (
            pivot
            .with_columns([
                (
                    pl.max_horizontal(*present_cols) - pl.min_horizontal(*present_cols)
                ).alias("cv_spread_pct")
            ])
            .select(["crop", "cv_spread_pct"])
            .sort("cv_spread_pct", descending=True)
        )
        print("\nCrop sensitivity (max CV spread across scenarios, %):")
        print(spread)
        print("\nCrops with spread < 5% are insensitive to alpha/beta choice.")
        print("Crops with spread > 20% warrant careful justification of weights.")

    print(f"\nSaved: {csv_path}")
    #print(f"Saved: {parquet_path}")


if __name__ == "__main__":
    main()
