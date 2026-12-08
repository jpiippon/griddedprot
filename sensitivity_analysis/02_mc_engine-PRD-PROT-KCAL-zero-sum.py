"""
MY 2026-04-27

02_mc_engine-PRD-PROT-KCAL-zero-sum.py
=======================================

Pixel-wise Monte Carlo uncertainty estimation for SPAM2020 crop production,
protein, and kcal outputs.

Reads:
  - SPAM2020 crop production GeoTIFFs (one per crop)
  - sigma_by_adm1_crop_expanded.parquet  (from 01_B + 01_C scripts)
  - ADM_1 mask cache  (adm1_mask_*.npy + adm1_index.csv, written by build_masks
    in 01_B_SPAM_PRD_bias_decomposition.py)
  - Protein fraction rasters  (<CROP>_protfrac.tif from R conversion script)

Drawing structure (preserves spatial correlation, conserves country totals):
  For each simulation s and pixel i in region r, country c:

      1. Draw raw regional perturbations:
         b_raw[r] ~ N(0, sigma_regional[r])  for each region r in country c

      2. Apply production-weighted zero-sum constraint within each country:
         w[r]       = spam_sum[r] / sum(spam_sum[r'] for r' in c)
         b_reg[r]   = b_raw[r] - sum(b_raw[r'] * w[r'] for r' in c)

         This ensures sum(b_reg[r] * spam_sum[r]) = 0 for every country c
         in every individual simulation — country totals are conserved exactly,
         consistent with the stated confidence in country-level SPAM data.

      3. Draw pixel-level noise independently:
         eps[i] ~ N(0, sigma_local[r(i)])

      4. Perturb in log space:
         Y*[i] = spam[i] * exp(b_reg[r(i)] + eps[i])

Alpha/beta weighting (see ALPHA, BETA constants):
  sigma_local_eff    = sqrt(ALPHA) * sigma_local
  sigma_regional_eff = sqrt(BETA)  * sigma_regional

  These scale the magnitude of each component independently before drawing.
  They are orthogonal to the zero-sum constraint — alpha/beta control how
  large the perturbations are; the zero-sum constraint controls their shape.

Protein and kcal statistics are derived analytically from production statistics
after the simulation loop — no second loop or second buffer needed:
  mean_prot  = mean_y  * protein_fraction
  std_prot   = std_y   * protein_fraction
  cv_prot    = cv_y    (scalar multiplier cancels in std/mean)
  p05_prot   = p05_y   * protein_fraction
  p95_prot   = p95_y   * protein_fraction
  (kcal analogously with kcal_fraction)

Outputs per crop (GeoTIFFs, one set per mode: production / protein / kcal):
  spam2020<VER>_<CROP>_<mode>_mc<N>_mean.tif
  spam2020<VER>_<CROP>_<mode>_mc<N>_std.tif
  spam2020<VER>_<CROP>_<mode>_mc<N>_cv.tif
  spam2020<VER>_<CROP>_<mode>_mc<N>_p05.tif
  spam2020<VER>_<CROP>_<mode>_mc<N>_p95.tif

Usage:
    python 02_mc_engine-PRD-PROT-KCAL-zero-sum.py \\
        --spam-version V2 \\
        --crops WHEA RICE MAIZ \\
        --spam-dir /data/spam \\
        --sigma-file outputs/sigma_by_adm1_crop_expanded_V2.parquet \\
        --protein-dir /data/protein_fractions \\
        --world-polygons /data/gadm_410-levels.gpkg \\
        --output-dir outputs/mc \\
        --n-simulations 1000 \\
        --seed 42

    # Diagnostic run (no raster output):
    python 02_mc_engine-PRD-PROT-KCAL-zero-sum.py --diagnostic --n-simulations 20

    # Smoke test (single-draw sanity check, then full run):
    python 02_mc_engine-PRD-PROT-KCAL-zero-sum.py --smoke-test --n-simulations 20

MY run:
V2:
python 02_mc_engine-PRD-PROT-KCAL-zero-sum.py --n-simulations 100 > logs/02_PROT_KCAL_log_V2.txt
v1:
python 02_mc_engine-PRD-PROT-KCAL-zero-sum.py --n-simulations 100 --spam-version v1 \\
--spam-dir /Users/myliheik/.../SPAM2020/global_prod \\
--sigma-file /Users/myliheik/.../sigma_by_adm1_crop_expanded_v1.parquet > logs/02_PROT_KCAL_log_v1.txt


--smoke-test # Run a single-draw sanity check before the full MC loop. Verifies the drawing structure is working correctly, especially the zero-sum constraint, without needing to run the full set of simulations.
--diagnostic # Print stats and plots for a single simulation draw, without writing rasters. Useful for verifying the drawing structure is working as intended before running the full MC loop.

"""

import argparse
import sys
import numpy as np
import pandas as pd
import polars as pl
import rasterio
from pathlib import Path
import time
import logging
import os
from importlib import import_module

SPAM_MIN_TONNES = 1  # Minimum SPAM production to consider pixel valid 

# ─────────────────────────────────────────────────────────────────────────────
# Logging
# ─────────────────────────────────────────────────────────────────────────────

logging.basicConfig(
    level=logging.INFO,
    format="%(asctime)s %(levelname)s %(message)s",
)

# ─────────────────────────────────────────────────────────────────────────────
# Import shared helpers from 02_mc_engine-PRD
# ─────────────────────────────────────────────────────────────────────────────

sys.path.insert(0, str(Path(__file__).parent))
_prd = import_module("02_mc_engine-PRD")

spam_filename               = _prd.spam_filename
load_spam                   = _prd.load_spam
build_adm1_mask             = _prd.build_adm1_mask
build_sigma_arrays_fallback = _prd.build_sigma_arrays_fallback
apply_alpha_beta            = _prd.apply_alpha_beta
arr_stats                   = _prd.arr_stats
write_uncertainty_rasters   = _prd.write_uncertainty_rasters
ALPHA                       = _prd.ALPHA
BETA                        = _prd.BETA
#SPAM_MIN_TONNES             = _prd.SPAM_MIN_TONNES

# ─────────────────────────────────────────────────────────────────────────────
# Constants
# ─────────────────────────────────────────────────────────────────────────────

ALL_CROPS = [
    "WHEA", "RICE", "BARL", "MAIZ", "PMIL", "MILL", "SORG", "OCER",
    "CASS", "POTA", "SWPO", "YAMS", "ORTS",
    "BEAN", "CHIC", "COWP", "PIGE", "OPUL", "LENT",
    "SOYB", "GROU", "CNUT", "BANA", "PLNT", "TROF", "TEMF", "VEGE",
]
DEFAULT_CROPS = ALL_CROPS

# ─────────────────────────────────────────────────────────────────────────────
# Protein / kcal raster loading
# ─────────────────────────────────────────────────────────────────────────────

def protein_filename(protein_dir: str, croptype: str) -> Path:
    return Path(protein_dir) / f"{croptype}_protfrac.tif"

def kcal_filename(kcal_dir: str, croptype: str) -> Path:
    return Path(kcal_dir) / f"{croptype}_one_kg_prot_to_kcal.tif"

def load_fraction_raster(path: Path) -> np.ndarray:
    """Load a fraction raster (protein or kcal). Returns float64 with NaN for nodata."""
    with rasterio.open(path) as src:
        data = src.read(1).astype(np.float64)
        if src.nodata is not None:
            data[data == src.nodata] = np.nan
    return data


# ─────────────────────────────────────────────────────────────────────────────
# Country–region map (needed for zero-sum constraint)
# ─────────────────────────────────────────────────────────────────────────────

def build_country_region_map(
    adm1_df: pd.DataFrame,
) -> tuple[np.ndarray, dict]:
    """
    Build a mapping from ADM1 region index → country index, and the inverse.

    Parameters
    ----------
    adm1_df : pd.DataFrame with columns adm1_index, GID_1, GID_0

    Returns
    -------
    region_to_country_arr : int32 array of length n_regions
        region_to_country_arr[r] = compact country index for region r.
        Regions not in adm1_df get -1.
    country_to_regions : dict { country_index -> np.ndarray of region indices }
    """
    adm1_df = adm1_df.dropna().copy()
    n_regions             = int(adm1_df["adm1_index"].max()) + 1
    region_to_country_arr = np.full(n_regions, -1, dtype=np.int32)

    unique_countries = adm1_df["GID_0"].unique()
    country_to_idx   = {gid: i for i, gid in enumerate(sorted(unique_countries))}

    for _, row in adm1_df.iterrows():
        r = int(row["adm1_index"])
        c = country_to_idx[row["GID_0"]]
        region_to_country_arr[r] = c

    country_to_regions: dict[int, np.ndarray] = {}
    for c_idx in country_to_idx.values():
        regions = adm1_df.loc[
            adm1_df["GID_0"].map(country_to_idx) == c_idx, "adm1_index"
        ].values.astype(np.int32)
        country_to_regions[c_idx] = np.sort(regions)

    return region_to_country_arr, country_to_regions


# ─────────────────────────────────────────────────────────────────────────────
# Smoke test (single-draw sanity check)
# ─────────────────────────────────────────────────────────────────────────────

def smoke_test_draw(
    spam: np.ndarray,
    adm1_mask: np.ndarray,
    sigma_local_arr: np.ndarray,
    sigma_regional_arr: np.ndarray,
    region_to_country_arr: np.ndarray,
    country_to_regions: dict,
    seed: int = 42,
) -> None:
    """
    Single-simulation draw sanity check. Verifies the draw structure is
    working correctly without running the full MC loop.

    Checks:
      1. y_star spatial stats — should be in same ballpark as spam
      2. Regional perturbation — b_reg should vary across regions, not be zero
      3. Zero-sum constraint — production-weighted sum of b_reg per country ~0
         (tolerance 1e-10) — the most critical test
      4. Spatial coherence — pixels in the same region share b_reg (b_reg_std ~0),
         while log_pert_std > 0 confirms epsilon contribution
      5. Country-level production conservation — ratio y_star_total/spam_total ~1.0
    """
    print("\n── Smoke test: single draw ──────────────────────────────────────")
    rng        = np.random.default_rng(seed)
    rows, cols = spam.shape
    n_regions  = len(sigma_local_arr)

    valid_mask = (
        np.isfinite(spam) &
        (spam > SPAM_MIN_TONNES) &
        (adm1_mask.ravel() >= 0).reshape(rows, cols)
    )
    valid_flat = valid_mask.ravel()
    spam_flat  = spam.ravel()
    adm1_flat  = adm1_mask.ravel()

    # Per-region SPAM sums for zero-sum weights
    spam_sum_by_region = np.zeros(n_regions, dtype=np.float64)
    for r in np.unique(adm1_flat[adm1_flat >= 0]):
        px_mask = valid_flat & (adm1_flat == r)
        spam_sum_by_region[r] = spam_flat[px_mask].sum()

    sigma_local_pix = np.where(
        (adm1_flat >= 0) & valid_flat,
        sigma_local_arr[np.clip(adm1_flat, 0, n_regions - 1)],
        0.0,
    )

    # ── Single draw with zero-sum constraint ──────────────────────────────────
    all_regions = np.concatenate(list(country_to_regions.values()))
    b_raw       = rng.normal(0.0, sigma_regional_arr[all_regions])
    b_all_raw   = np.zeros(n_regions, dtype=np.float64)
    b_all_raw[all_regions] = b_raw

    b_reg_by_region = np.zeros(n_regions, dtype=np.float64)
    for regions in country_to_regions.values():
        w       = spam_sum_by_region[regions]
        total_w = w.sum()
        if total_w > 0:
            weighted_mean            = np.dot(b_all_raw[regions], w) / total_w
            b_reg_by_region[regions] = b_all_raw[regions] - weighted_mean
        else:
            b_reg_by_region[regions] = b_all_raw[regions]

    regional_perturbation              = b_reg_by_region[np.clip(adm1_flat, 0, n_regions - 1)]
    regional_perturbation[~valid_flat] = 0.0
    epsilon  = rng.normal(0.0, np.where(valid_flat, sigma_local_pix, 0.0))
    log_pert = regional_perturbation + epsilon
    y_star   = spam_flat * np.exp(log_pert)
    y_star[~valid_flat] = np.nan

    # ── Check 1: y_star spatial stats ────────────────────────────────────────
    print("\n[1] y_star vs spam stats (valid pixels):")
    for label, arr in [("spam  ", spam_flat), ("y_star", y_star)]:
        vals = arr[valid_flat]
        print(f"    {label}  min={np.nanmin(vals):.2f}  max={np.nanmax(vals):.2f}"
              f"  mean={np.nanmean(vals):.2f}  median={np.nanmedian(vals):.2f}")

    # ── Check 2: regional perturbation is non-zero and varies ─────────────────
    b_valid = b_reg_by_region[b_reg_by_region != 0]
    print(f"\n[2] b_reg (non-zero regions): n={len(b_valid)}"
          f"  min={b_valid.min():.4f}  max={b_valid.max():.4f}"
          f"  std={b_valid.std():.4f}")
    if b_valid.std() < 1e-10:
        print("    WARNING: b_reg has near-zero variance — regional draw may not be working.")

    # ── Check 3: zero-sum constraint ──────────────────────────────────────────
    print("\n[3] Zero-sum constraint (production-weighted sum of b_reg per country):")
    violations = 0
    for c_idx, regions in country_to_regions.items():
        w            = spam_sum_by_region[regions]
        weighted_sum = np.dot(b_reg_by_region[regions], w)
        if abs(weighted_sum) > 1e-10 and w.sum() > 0:
            violations += 1
            print(f"    VIOLATION country_idx={c_idx}: weighted_sum={weighted_sum:.6e}")
    if violations == 0:
        print(f"    OK — all {len(country_to_regions)} countries satisfy zero-sum (tol=1e-10)")
    else:
        print(f"    {violations} VIOLATIONS found.")

    # ── Check 4: spatial coherence within vs across regions ──────────────────
    print("\n[4] Spatial coherence (first 5 regions with ≥2 valid pixels):")
    shown = 0
    for r in np.unique(adm1_flat[valid_flat]):
        px_in_r = np.where(valid_flat & (adm1_flat == r))[0]
        if len(px_in_r) < 2:
            continue
        b_vals   = regional_perturbation[px_in_r]
        log_vals = log_pert[px_in_r]
        print(f"    region {r}: n_pixels={len(px_in_r)}"
              f"  b_reg={b_vals[0]:.4f} (same for all pixels in region)"
              f"  b_reg_std={b_vals.std():.2e} (should be ~0)"
              f"  log_pert_std={log_vals.std():.4f} (epsilon contribution)")
        shown += 1
        if shown >= 5:
            break

    # ── Check 5: country-level production conservation ────────────────────────
    print("\n[5] Country total conservation (y_star vs spam, first 5 countries):")
    for c_idx in list(country_to_regions.keys())[:5]:
        regions      = country_to_regions[c_idx]
        country_mask = valid_flat & np.isin(adm1_flat, regions)
        spam_total   = spam_flat[country_mask].sum()
        ystar_total  = y_star[country_mask].sum()
        ratio        = ystar_total / spam_total if spam_total > 0 else np.nan
        status       = "OK" if abs(ratio - 1.0) < 0.05 else "WARNING: ratio far from 1.0"
        print(f"    country_idx={c_idx}: spam={spam_total:,.0f}"
              f"  y_star={ystar_total:,.0f}  ratio={ratio:.4f}  {status}")

    print("\n── Smoke test complete ──────────────────────────────────────────\n")


# ─────────────────────────────────────────────────────────────────────────────
# Monte Carlo engine
# ─────────────────────────────────────────────────────────────────────────────

def run_mc(
    spam: np.ndarray,
    protein_fraction_arr: np.ndarray,
    kcal_fraction_arr: np.ndarray,
    adm1_mask: np.ndarray,
    sigma_local_arr: np.ndarray,
    sigma_regional_arr: np.ndarray,
    region_to_country_arr: np.ndarray,
    country_to_regions: dict,
    n_simulations: int = 1000,
    seed: int = 42,
) -> dict:
    """
    Run Monte Carlo simulations and return production, protein, and kcal
    summary statistics.

    Drawing structure:
      - One zero-sum-constrained regional draw per country per simulation
      - One independent pixel draw per pixel per simulation
      - Both applied as log-space perturbations to SPAM production

    Protein and kcal statistics are derived analytically from production
    statistics after the loop (no second buffer or loop needed):
        mean_prot = mean_y * protein_fraction   (pixel-wise multiply)
        std_prot  = std_y  * protein_fraction
        cv_prot   = cv_y   (fraction cancels in std/mean)
        p05_prot  = p05_y  * protein_fraction
        p95_prot  = p95_y  * protein_fraction

    Returns
    -------
    dict with keys "production" and "protein", each containing a sub-dict
    with keys: mean, std, cv, p05, p95  (2D arrays, same shape as spam).
    """
    if n_simulations < 2:
        raise ValueError(
            f"n_simulations={n_simulations} is too low to compute variance. "
            "Use at least 2, and at least 50-100 for stable estimates."
        )

    rng        = np.random.default_rng(seed)
    rows, cols = spam.shape
    n_pixels   = rows * cols
    n_regions  = len(sigma_local_arr)

    valid_mask = (
        np.isfinite(spam) &
        (spam > SPAM_MIN_TONNES) &
        (adm1_mask.ravel() >= 0).reshape(rows, cols)
    )
    valid_flat   = valid_mask.ravel()
    n_valid_px   = int(valid_flat.sum())
    spam_flat    = spam.ravel()
    protein_flat = protein_fraction_arr.ravel()
    kcal_flat    = kcal_fraction_arr.ravel()
    adm1_flat    = adm1_mask.ravel()

    # ── Precompute per-region SPAM sums (zero-sum weights, crop-specific) ─────
    spam_sum_by_region = np.zeros(n_regions, dtype=np.float64)
    for r in np.unique(adm1_flat[adm1_flat >= 0]):
        px_mask = valid_flat & (adm1_flat == r)
        spam_sum_by_region[r] = spam_flat[px_mask].sum()

    # ── Per-pixel sigma_local lookup ──────────────────────────────────────────
    sigma_local_pix = np.where(
        (adm1_flat >= 0) & valid_flat,
        sigma_local_arr[np.clip(adm1_flat, 0, n_regions - 1)],
        0.0,
    )

    # ── Accumulators (production only — protein derived post-loop) ────────────
    acc_sum  = np.zeros(n_pixels, dtype=np.float64)
    acc_sum2 = np.zeros(n_pixels, dtype=np.float64)

    # Percentile buffer: valid pixels only, float32 to reduce memory
    # Global 5-arcmin grid: ~2M valid pixels × 1000 sims × 4 bytes ≈ 8 GB
    buffer = np.empty((n_simulations, n_valid_px), dtype=np.float32)

    print(f"  Running {n_simulations} simulations …", end="", flush=True)
    start_time = time.time()

    for s in range(n_simulations):
        if s % 100 == 0:
            print(f" {s}", end="", flush=True)

        # ── Regional draw with zero-sum constraint per country ────────────────
        #
        # Draw raw values for all regions at once, then for each country
        # subtract the production-weighted mean so that:
        #   sum(b_reg[r] * spam_sum[r])  = 0  for every country c
        # in this simulation — country totals are conserved exactly.
        #
        all_regions = np.concatenate(list(country_to_regions.values()))
        b_raw       = rng.normal(0.0, sigma_regional_arr[all_regions])
        b_all_raw   = np.zeros(n_regions, dtype=np.float64)
        b_all_raw[all_regions] = b_raw

        b_reg_by_region = np.zeros(n_regions, dtype=np.float64)
        for regions in country_to_regions.values():
            w       = spam_sum_by_region[regions]
            total_w = w.sum()
            if total_w > 0:
                weighted_mean            = np.dot(b_all_raw[regions], w) / total_w
                b_reg_by_region[regions] = b_all_raw[regions] - weighted_mean
            else:
                # No production for this crop in this country — zero-sum is
                # trivially satisfied; keep raw draws (pixels are invalid anyway)
                b_reg_by_region[regions] = b_all_raw[regions]

        regional_perturbation              = b_reg_by_region[np.clip(adm1_flat, 0, n_regions - 1)]
        regional_perturbation[~valid_flat] = 0.0

        # ── Pixel draw (independent per pixel) ───────────────────────────────
        epsilon  = rng.normal(0.0, np.where(valid_flat, sigma_local_pix, 0.0))

        # Use effective sigmas (already alpha/beta-scaled) for bias correction
        sigma_reg_pix = sigma_regional_arr[np.clip(adm1_flat, 0, n_regions - 1)]
        total_sigma2  = np.where(valid_flat, sigma_local_pix**2 + sigma_reg_pix**2, 0.0)

        log_pert = regional_perturbation + epsilon - 0.5 * total_sigma2
        y_star   = spam_flat * np.exp(log_pert)
        y_star[~valid_flat] = np.nan

        buffer[s] = y_star[valid_flat].astype(np.float32)
        acc_sum  += np.where(valid_flat, y_star, 0.0)
        acc_sum2 += np.where(valid_flat, y_star ** 2, 0.0)

    elapsed = time.time() - start_time
    print(f"\n  {n_simulations} simulations took {elapsed:.1f} seconds")

    # ── Production summary statistics ─────────────────────────────────────────
    n_valid_arr = np.where(valid_flat, float(n_simulations), np.nan)
    mean_y  = acc_sum / n_valid_arr
    var_y   = acc_sum2 / n_valid_arr - mean_y ** 2
    std_y   = np.sqrt(np.maximum(var_y, 0.0))
    cv_y    = std_y / np.where(mean_y > 0, mean_y, np.nan)

    p05_valid = np.nanpercentile(buffer, 5,  axis=0).astype(np.float64)
    p95_valid = np.nanpercentile(buffer, 95, axis=0).astype(np.float64)
    p05_y = np.full(n_pixels, np.nan, dtype=np.float64)
    p95_y = np.full(n_pixels, np.nan, dtype=np.float64)
    p05_y[valid_flat] = p05_valid
    p95_y[valid_flat] = p95_valid

    for arr in (mean_y, std_y, cv_y, p05_y, p95_y):
        arr[~valid_flat] = np.nan

    # ── Protein statistics: derived analytically — no second loop ────────────
    # protein_fraction is a fixed per-pixel scalar, so variance scales as pf²,
    # std scales linearly, and CV is invariant to the multiplier.
    pf        = protein_flat.reshape(rows, cols)
    mean_prot = mean_y.reshape(rows, cols) * pf
    std_prot  = std_y.reshape(rows, cols)  * pf
    cv_prot   = cv_y.reshape(rows, cols)           # identical to cv_y
    p05_prot  = p05_y.reshape(rows, cols)  * pf
    p95_prot  = p95_y.reshape(rows, cols)  * pf

    # the formula for converting from protein production to kcal production is:
    #  r_kcal_MM_perpix <-
    #    # divide as production unit = mt and our desired unit = million
    #    (r_production_crop_protein_mt_perpix * 1000)/1e6 * r_one_kg_prot_to_kcal
    #
    #  names(r_kcal_MM_perpix) <- paste0(cropname_mapspam, "_MMkcal")

    pfkcal    = kcal_flat.reshape(rows, cols)
    mean_kcal = (mean_prot * 1000)/1e6 * pfkcal # * 1000 converts metric tons to kilograms. / 1e6 converts kilograms to millions of kilograms.
    std_kcal  = (std_prot * 1000)/1e6 * pfkcal # * pfkcal multiplies by the kcal per kg protein for each pixel.
    cv_kcal   = cv_y.reshape(rows, cols)           # identical to cv_y
    p05_kcal  = (p05_prot * 1000)/1e6 * pfkcal
    p95_kcal  = (p95_prot * 1000)/1e6 * pfkcal

    return {
        "production": {
            "mean": mean_y.reshape(rows, cols),
            "std":  std_y.reshape(rows, cols),
            "cv":   cv_y.reshape(rows, cols),
            "p05":  p05_y.reshape(rows, cols),
            "p95":  p95_y.reshape(rows, cols),
        },
        "protein": {
            "mean": mean_prot,
            "std":  std_prot,
            "cv":   cv_prot,
            "p05":  p05_prot,
            "p95":  p95_prot,
        },
        "kcal": {
            "mean": mean_kcal,
            "std":  std_kcal,
            "cv":   cv_kcal,
            "p05":  p05_kcal,
            "p95":  p95_kcal,
        },
    }

# ─────────────────────────────────────────────────────────────────────────────
# Write outputs
# ─────────────────────────────────────────────────────────────────────────────

def write_mode_rasters(
    stats: dict[str, np.ndarray],
    profile: dict,
    crop: str,
    n_simulations: int,
    output_dir: Path,
    spam_version: str,
    mode: str,
) -> None:
    """
    Write mean, std, cv, p05, p95 GeoTIFFs for one mode (production / protein).

    Filename pattern:
        spam2020<VER>_<CROP>_<mode>_mc<N>_<stat>.tif
    """
    out_profile = profile.copy()
    # To remove block size and tiling from the output rasters, to suppress warnings about non-tiled output when saving.
    out_profile.pop("blockxsize", None)
    out_profile.pop("blockysize", None)
    out_profile.update(tiled=False)

    out_profile.update(
        dtype="float32", count=1, nodata=-9999.0,
        compress="lzw", bigtiff="IF_SAFER",
    )

    for stat_name, arr in stats.items():
        data = arr.astype(np.float32)
        data[~np.isfinite(data)] = -9999.0
        path = output_dir / f"spam2020{spam_version}_{crop}_{mode}_mc{n_simulations}_{stat_name}.tif"
        with rasterio.open(path, "w", **out_profile) as dst:
            dst.write(data, 1)
            dst.update_tags(crop=crop, mode=mode)
        print(f"    → {path}")


# ─────────────────────────────────────────────────────────────────────────────
# CLI
# ─────────────────────────────────────────────────────────────────────────────

def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Monte Carlo uncertainty rasters for SPAM2020 production and protein.",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter,
    )
    parser.add_argument(
        "--spam-version", type=str, default="V2", choices=["v1", "V2"],
        help="SPAM version (sets v1r0 or V2r0 in filename).",
    )
    parser.add_argument(
        "--crops", nargs="+", default=DEFAULT_CROPS, metavar="CROP",
    )
    parser.add_argument(
        "--spam-dir", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/SPAM2020V2/spam2020V2r0_global_production",
    )
    parser.add_argument(
        "--protein-dir", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/02_crop_protein_fraction_rasters",
        help="Directory containing <CROP>_protfrac.tif rasters.",
    )
    parser.add_argument(
        "--kcal-dir", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/02_crop_kcal_factor_rasters",
        help="Directory containing <CROP>_one_kg_prot_to_kcal.tif rasters.",
    )      
    parser.add_argument(
        "--sigma-file", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/01_sigma_tables/V2/sigma_by_adm1_crop_expanded_V2.parquet",
        help="Sigma parquet from 01_B + 01_C scripts.",
    )
    parser.add_argument(
        "--world-polygons", type=str,
        default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/article_griddedprot/Data/Input/Polygons/gadm_410-levels.gpkg",
    )
    parser.add_argument(
        "--output-dir", type=str,
        default=f"/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/02_MC_simulations",
    )
    parser.add_argument("--n-simulations", type=int, default=100)
    parser.add_argument("--seed",          type=int, default=42)
    parser.add_argument(
        "--diagnostic", action="store_true",
        help="Skip writing output GeoTIFF rasters (for testing/inspection runs).",
    )
    parser.add_argument(
        "--smoke-test", action="store_true",
        help="Run a single-draw sanity check before the full MC loop.",
    )
    return parser.parse_args()


# ─────────────────────────────────────────────────────────────────────────────
# Main
# ─────────────────────────────────────────────────────────────────────────────

def main() -> None:
    args = parse_args()

    output_dir0 = args.output_dir

    if args.spam_version not in output_dir0:
        output_dir = output_dir0 + '_' + args.spam_version
    else:    
        output_dir = output_dir0

    out_dir = Path(output_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    # ── Load sigma table ──────────────────────────────────────────────────────
    sigma_path = Path(args.sigma_file)
    if not sigma_path.exists():
        print(f"ERROR: sigma file not found: {sigma_path}")
        print("Run 01_B_SPAM_PRD_bias_decomposition.py and 01_C_expand_sigma_tables.py first.")
        sys.exit(1)

    sigma_df = pl.read_parquet(sigma_path)
    print(f"Loaded sigma table: {sigma_df.shape[0]} rows  "
          f"crops: {sorted(sigma_df['crop'].unique().to_list())}")

    # ── Validate input files ──────────────────────────────────────────────────
    missing_spam = [
        str(spam_filename(args.spam_dir, args.spam_version, c))
        for c in args.crops
        if not spam_filename(args.spam_dir, args.spam_version, c).exists()
    ]
    missing_prot = [
        str(protein_filename(args.protein_dir, c))
        for c in args.crops
        if not protein_filename(args.protein_dir, c).exists()
    ]
    missing_kcal = [
        str(kcal_filename(args.kcal_dir, c))
        for c in args.crops
        if not kcal_filename(args.kcal_dir, c).exists()
    ]
    if missing_spam or missing_prot or missing_kcal:
        for label, lst in [("SPAM", missing_spam), ("protein fraction", missing_prot), ("kcal fraction", missing_kcal)]:
            if lst:
                print(f"ERROR: Missing {label} files:")
                for f in lst:
                    print(f"  {f}")
        sys.exit(1)

    # ── Load ADM_1 mask once (grid is the same for all crops) ────────────────
    print("Loading ADM_1 mask …")
    ref_path = spam_filename(args.spam_dir, args.spam_version, args.crops[0])
    _, ref_profile = load_spam(ref_path)
    adm1_mask, adm1_df = build_adm1_mask(args.world_polygons, ref_profile)
    print(f"  {len(adm1_df)} ADM_1 regions on grid.")

    # ── Build country–region map once (crop-independent) ─────────────────────
    print("Building country-region map …")
    region_to_country_arr, country_to_regions = build_country_region_map(adm1_df)
    print(f"  {len(country_to_regions)} countries mapped.")

    # ── Process each crop ─────────────────────────────────────────────────────
    for crop in args.crops:
        print(f"\n{'='*60}")
        print(f"Crop: {crop}")

        # Load SPAM production
        spam_arr, profile = load_spam(spam_filename(args.spam_dir, args.spam_version, crop))
        spam_valid_mask   = np.isfinite(spam_arr) & (spam_arr >= SPAM_MIN_TONNES)
        spam_arr[~spam_valid_mask] = np.nan
        print(f"  SPAM valid pixels: {spam_valid_mask.sum():,}")
        arr_stats(spam_arr, crop, valid_mask=spam_valid_mask)

        # Load protein fraction raster
        protein_fraction_arr = load_fraction_raster(protein_filename(args.protein_dir, crop))
       # Load kcal fraction raster
        kcal_fraction_arr = load_fraction_raster(kcal_filename(args.kcal_dir, crop))

        # Build sigma arrays with fallback cascade
        if crop in sigma_df["crop"].to_list():
            sigma_local_arr, sigma_regional_arr = build_sigma_arrays_fallback(
                sigma_df, adm1_df, crop, global_fallback_sigma=0.20,
            )
        else:
            logging.info(f"  WARNING: {crop} not in sigma table — using ALL_CROPS fallback.")
            sigma_local_arr, sigma_regional_arr = build_sigma_arrays_fallback(
                sigma_df, adm1_df, "ALL_CROPS", global_fallback_sigma=0.20,
            )

        sigma_local_eff, sigma_regional_eff = apply_alpha_beta(
            sigma_local_arr, sigma_regional_arr
        )

        logging.info(
            f"sigma_local  base: min={np.nanmin(sigma_local_arr):.4f} "
            f"max={np.nanmax(sigma_local_arr):.4f} "
            f"mean={np.nanmean(sigma_local_arr):.4f}  "
            f"eff: min={np.nanmin(sigma_local_eff):.4f} "
            f"mean={np.nanmean(sigma_local_eff):.4f}"
        )
        logging.info(
            f"sigma_regional base: min={np.nanmin(sigma_regional_arr):.4f} "
            f"max={np.nanmax(sigma_regional_arr):.4f} "
            f"mean={np.nanmean(sigma_regional_arr):.4f}  "
            f"eff: min={np.nanmin(sigma_regional_eff):.4f} "
            f"mean={np.nanmean(sigma_regional_eff):.4f}"
        )

        # Optional smoke test
        if args.smoke_test:
            smoke_test_draw(
                spam_arr, adm1_mask,
                sigma_local_eff, sigma_regional_eff,
                region_to_country_arr, country_to_regions,
                seed=args.seed,
            )

        # Run MC
        mc_results = run_mc(
            spam                  = spam_arr,
            protein_fraction_arr  = protein_fraction_arr,
            kcal_fraction_arr     = kcal_fraction_arr,
            adm1_mask             = adm1_mask,
            sigma_local_arr       = sigma_local_eff,
            sigma_regional_arr    = sigma_regional_eff,
            region_to_country_arr = region_to_country_arr,
            country_to_regions    = country_to_regions,
            n_simulations         = args.n_simulations,
            seed                  = args.seed,
        )

        # Diagnostics
        for mode in ("production", "protein", "kcal"):
            stats    = mc_results[mode]
            mc_valid = np.isfinite(stats["mean"]) & (stats["mean"] > 0)
            arr_stats(stats["mean"], f"MC {mode} mean", valid_mask=mc_valid)
            arr_stats(stats["std"],  f"MC {mode} std",  valid_mask=mc_valid)
            arr_stats(stats["cv"],   f"MC {mode} cv",   valid_mask=mc_valid)

        # CV quick summary (production, which equals protein CV)
        cv        = mc_results["production"]["cv"]
        valid_cv  = cv[np.isfinite(cv)]
        if len(valid_cv) > 0:
            print(f"  CV summary (production = protein, linear CV) — "
                f"median: {np.median(valid_cv)*100:.1f}%  "
                f"p25: {np.percentile(valid_cv, 25)*100:.1f}%  "
                f"p75: {np.percentile(valid_cv, 75)*100:.1f}%  "
                f"p95: {np.percentile(valid_cv, 95)*100:.1f}%")

        # Write rasters
        if not args.diagnostic:
            for mode in ("production", "protein", "kcal"):
                print(f"  Writing {mode} rasters …")
                write_mode_rasters(
                    mc_results[mode], profile, crop,
                    args.n_simulations, out_dir, args.spam_version, mode,
                )
        else:
            print("  Diagnostic run — skipping raster output.")

    print(f"\nAll crops done. Outputs in: {out_dir}")


if __name__ == "__main__":
    main()