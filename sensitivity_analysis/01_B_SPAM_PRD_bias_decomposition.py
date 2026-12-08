"""
01_SPAM_PRD_bias_decomposition.py
==================================
Decomposes SPAM2020 vs GAEZ log-ratio into cross-regional and local (ADM1)variance components.

Variance model (in log space):
    log(GAEZ / SPAM)[i] = mu_country[c(i)]              # country mean (removed first)
                        + mu_reg[r(i)]                    # regional mean deviation
                        + epsilon_local[i]                # pixel-level local noise

Decomposition:
    epsilon_centered[i]  = log_ratio[i] - mu_country[c(i)]

    mu_reg[r]            = mean(epsilon_centered)  over region r
    sigma_local[r]       = std(epsilon_centered - mu_reg[r])  over region r

    sigma_regional[c]    = std(mu_reg[r])  over all regions r in country c
                           — cross-regional spread of allocation errors within a country
                           — shared by all ADM1 regions in the same country
                           — directly measures how uncertain SPAM's within-country
                             spatial allocation is, given the country total is trusted

    Fallback cascade (applied in order):
        1. ADM1 with n_pixels < min_pixels     → use country-level sigma estimates
        2. Country with n_adm1 < 2             → std(mu_reg) is undefined;
                                                  use |mu_reg| for that region
        3. Country with no sigma_regional at all → global median sigma_regional

    sigma_spam[r] = sqrt(alpha * sigma_local[r]^2 + beta * sigma_regional[c(r)]^2)
                    (alpha=beta=1 → mathematically equals sigma_total;
                     set beta < 1 only if you want to discount regional uncertainty)

Usage:
    python 01_SPAM_PRD_bias_decomposition.py \
        --spam-version V2 \
        --crops WHEA RICE MAIZ \\
        --spam-dir /data/spam \\
        --gaez-dir /data/gaez \\
        --world-polygons /data/world.gpkg \\
        --output-dir outputs/

MY run:
default version (V2):
python 01_B_SPAM_PRD_bias_decomposition.py > logs/01_log_V2.txt
v1:
python 01_B_SPAM_PRD_bias_decomposition.py --spam-version v1 \
--spam-dir /Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/article_griddedprot/Data/Input/mapspam/SPAM2020/global_prod > logs/01_log_v1.txt


"""
import os
import argparse
import sys
import numpy as np
import geopandas as gpd
import polars as pl
import pandas as pd
import rasterio
from rasterio.warp import reproject, Resampling
from rasterio.features import rasterize
from pathlib import Path



# ─────────────────────────────────────────────────────────────────────────────
# Constants
# ─────────────────────────────────────────────────────────────────────────────

DEFAULT_CROPS = ['WHEA', 'RICE', 'BARL', 'MAIZ', 'SORG', 'CASS', 'SOYB', 'GROU', 'CNUT', 'OCER', 'POT', 'ORT', 'MLT', 'PLS', 'BAN']
MIN_PIXELS_REGION = 30 # 30
SPAM_MIN_TONNES = 10 # 100   # exclude pixels with negligible production

# ─────────────────────────────────────────────────────────────────────────────
# Helpers:
# ─────────────────────────────────────────────────────────────────────────────

def print_raster_stats(arr, name):
    print(f"Stats for {name}:")
    print(f".     min: {np.nanmin(arr):.3f}")
    print(f".     max: {np.nanmax(arr):.3f}")
    print(f".     mean: {np.nanmean(arr):.3f}")
    print(f".     std: {np.nanstd(arr):.3f}")
    print(f".     nan count: {np.isnan(arr).sum()}")
    print(f".     total count: {arr.size}")
    print(f"\n")
    print(f".     Valid pixels: {np.sum(np.isfinite(arr))}")
    print(f".     Zeros remaining: {np.sum(arr == 0)}")

# ─────────────────────────────────────────────────────────────────────────────
# File naming
# ─────────────────────────────────────────────────────────────────────────────

def spam_filename(spam_dir: str, spam_version: int, croptype: str) -> Path:
    return Path(spam_dir) / f"spam2020_{spam_version}r0_global_P_{croptype}_A.tif"


def gaez_filename(gaez_dir: str, croptype: str) -> Path:
    
    crop_lookup_direct = {
        "WHEA": "WHE",
        "RICE": "RCW",
        "BARL": "BRL",
        "MAIZ": "MZE",
        "SORG": "SRG",
        "CASS": "CSV",
        "SOYB": "SOY",
        "GROU": "GRD",
        "CNUT": "CON",
        "OCER": "OCE",
        "POT": "POT",
        "ORT": "ORT",
        "MLT": "MLT",
        "PLS": "PLS",
        "BAN": "BAN"
    }
    return Path(gaez_dir) / f"GAEZ-V5.RES06-PRD.{crop_lookup_direct.get(croptype)}.WST.tif"


# ─────────────────────────────────────────────────────────────────────────────
# Raster utilities
# ─────────────────────────────────────────────────────────────────────────────

def load_spam(path: Path) -> tuple[np.ndarray, dict]:
    """Load SPAM raster. Returns (float64 array with NaN, profile)."""
    with rasterio.open(path) as src:
        data = src.read(1).astype(np.float64)
        if src.nodata is not None:
            data[data == src.nodata] = np.nan
        # Mask out values <= SPAM_MIN_TONNES
        data[data <= SPAM_MIN_TONNES] = np.nan
        profile = src.profile.copy()
    return data, profile


def load_gaez_aligned(gaez_path: Path, spam_profile: dict) -> np.ndarray:
    """
    Reproject GAEZ onto the SPAM grid (bilinear resampling).
    Returns a float64 array with NaN for nodata.
    """
    height = spam_profile["height"]
    width  = spam_profile["width"]
    _FILL  = -9999.0

    gaez_aligned = np.full((height, width), _FILL, dtype=np.float64)

    with rasterio.open(gaez_path) as src:
        scale = src.scales[0] if src.scales else 1.0

        reproject(
            source=rasterio.band(src, 1),
            destination=gaez_aligned,
            src_transform=src.transform,
            src_crs=src.crs,
            dst_transform=spam_profile["transform"],
            dst_crs=spam_profile["crs"],
            resampling=Resampling.bilinear,
            dst_nodata=_FILL,
        )

    gaez_aligned[gaez_aligned == _FILL] = np.nan
    gaez_aligned = gaez_aligned * scale
    return gaez_aligned


def build_masks(
    world_polygons: str,
    profile: dict,
) -> tuple[np.ndarray, np.ndarray, pd.DataFrame, pd.DataFrame]:
    """
    Rasterise ADM_0 and ADM_1 onto the SPAM grid.

    Caches:
        adm0_mask_{W}x{H}.npy   — ADM_0 raster mask
        adm1_mask_{W}x{H}.npy   — ADM_1 raster mask
        adm0_index.csv           — adm0_index, GID_0
        adm1_index.csv           — adm1_index, GID_1, GID_0

    Returns
    -------
    adm0_mask : int32 array, value = adm0_index, -1 outside
    adm1_mask : int32 array, value = adm1_index, -1 outside
    adm0_df   : pd.DataFrame {adm0_index, GID_0}
    adm1_df   : pd.DataFrame {adm1_index, GID_1, GID_0}
    """
    polygons_dir = os.path.dirname(world_polygons)
    w, h = profile["width"], profile["height"]

    adm0_mask_cache = os.path.join(polygons_dir, f"adm0_mask_{w}x{h}.npy")
    adm1_mask_cache = os.path.join(polygons_dir, f"adm1_mask_{w}x{h}.npy")
    adm0_csv_cache  = os.path.join(polygons_dir, "adm0_index.csv")
    adm1_csv_cache  = os.path.join(polygons_dir, "adm1_index.csv")

    all_caches = [adm0_mask_cache, adm1_mask_cache, adm0_csv_cache, adm1_csv_cache]

    # ── Load from cache if all four files exist ───────────────────────────────
    if all(os.path.exists(p) for p in all_caches):
        print("  Loading masks from cache …")
        adm0_mask = np.load(adm0_mask_cache)
        adm1_mask = np.load(adm1_mask_cache)
        adm0_df   = pd.read_csv(adm0_csv_cache).reset_index(drop=True)
        adm1_df   = pd.read_csv(adm1_csv_cache).reset_index(drop=True)
        return adm0_mask, adm1_mask, adm0_df, adm1_df

    # ── Generate from scratch ─────────────────────────────────────────────────
    transform = profile["transform"]
    shape     = (h, w)

    # ── ADM_0 ─────────────────────────────────────────────────────────────────
    adm0 = (
        gpd.read_file(world_polygons, layer="ADM_0")[["GID_0", "geometry"]]
        .dropna(subset=["GID_0", "geometry"])   # guard against null GID_0
        .reset_index(drop=True)
    )
    adm0["adm0_index"] = adm0.index.astype(np.int32)

    adm0_mask = rasterize(
        shapes=((geom, int(idx)) for geom, idx in zip(adm0.geometry, adm0["adm0_index"])),
        out_shape=shape,
        transform=transform,
        fill=-1,
        dtype="int32",
    )

    # ── ADM_1 ─────────────────────────────────────────────────────────────────
    adm1 = (
        gpd.read_file(world_polygons, layer="ADM_1")[["GID_1", "GID_0", "geometry"]]
        .dropna(subset=["GID_1", "GID_0", "geometry"])   # guard all three
        .reset_index(drop=True)
    )
    adm1["adm1_index"] = adm1.index.astype(np.int32)
    # Fix any '?' GID_1 by assigning a unique ID based on the parent GID_0 (e.g. "IND_UNKNOWN"):
    mask = adm1['GID_1'] == '?'
    adm1.loc[mask, 'GID_1'] = adm1.loc[mask, 'GID_0'].astype(str) + '_UNKNOWN'

    adm1_mask = rasterize(
        shapes=((geom, int(idx)) for geom, idx in zip(adm1.geometry, adm1["adm1_index"])),
        out_shape=shape,
        transform=transform,
        fill=-1,
        dtype="int32",
    )

    # ── Strip geometry before caching — plain DataFrames only ─────────────────
    adm0_df = adm0[["adm0_index", "GID_0"]].reset_index(drop=True)
    adm1_df = adm1[["adm1_index", "GID_1", "GID_0"]].reset_index(drop=True)

    # ── Save caches ───────────────────────────────────────────────────────────
    np.save(adm0_mask_cache, adm0_mask)
    np.save(adm1_mask_cache, adm1_mask)
    adm0_df.to_csv(adm0_csv_cache, index=False)
    adm1_df.to_csv(adm1_csv_cache, index=False)
    print(f"  Cached masks to {polygons_dir}")

    return adm0_mask, adm1_mask, adm0_df, adm1_df


# ─────────────────────────────────────────────────────────────────────────────
# Raster → flat Polars DataFrame
# ─────────────────────────────────────────────────────────────────────────────

def raster_to_df(
    spam: np.ndarray,
    gaez: np.ndarray,
    adm0_mask: np.ndarray,
    adm1_mask: np.ndarray,
    adm0_df: pd.DataFrame,
    adm1_df: pd.DataFrame,
    crop: str,
) -> pl.DataFrame:
    """
    Flatten rasters to one Polars row per valid pixel.

    Columns
    -------
    pixel_row, pixel_col  : grid coordinates (int32)
    crop                  : crop code (str)
    spam_yield            : SPAM yield value (f64)
    gaez_yield            : GAEZ yield value, reprojected (f64)
    log_ratio             : log(gaez / spam) (f64)
    adm0_index            : integer index into adm0_df
    adm1_index            : integer index into adm1_df
    GID_0                 : ISO-3 country code
    GID_1                 : GADM ADM1 identifier
    adm1_country_gid      : GID_0 of the parent country of the ADM1 region
    """
    valid = (
        np.isfinite(spam) & np.isfinite(gaez) &
        (spam > SPAM_MIN_TONNES) & (gaez > SPAM_MIN_TONNES) & # masking SPAM and gaez production lower than SPAM_MIN_TONNES
        (adm1_mask >= 0) & (adm0_mask >= 0)
    )

    rows_idx, cols_idx = np.where(valid)
    adm0_idx = adm0_mask[valid].astype(np.int32)
    adm1_idx = adm1_mask[valid].astype(np.int32)

    adm0_gid_arr     = np.array(adm0_df["GID_0"])
    adm1_gid_arr     = np.array(adm1_df["GID_1"])
    adm1_country_arr = np.array(adm1_df["GID_0"])

    print_raster_stats(spam, "spam (before mask)")
    print_raster_stats(gaez, "gaez (before mask)")

    spam_vals = spam[valid]
    gaez_vals = gaez[valid]

    print_raster_stats(spam[valid], "spam (after mask)")
    print_raster_stats(gaez[valid], "gaez (after mask)")

    return pl.DataFrame({
        "pixel_row":        rows_idx.astype(np.int32),
        "pixel_col":        cols_idx.astype(np.int32),
        "crop":             pl.Series([crop] * len(rows_idx), dtype=pl.Utf8),
        "spam_yield":       spam_vals,
        "gaez_yield":       gaez_vals,
        "log_ratio":        np.log(gaez_vals / spam_vals),
        "adm0_index":       adm0_idx,
        "adm1_index":       adm1_idx,
        "GID_0":            adm0_gid_arr[adm0_idx].tolist(),
        "GID_1":            adm1_gid_arr[adm1_idx].tolist(),
        "adm1_country_gid": adm1_country_arr[adm1_idx].tolist(),
    })


# ─────────────────────────────────────────────────────────────────────────────
# Variance decomposition
# ─────────────────────────────────────────────────────────────────────────────

def decompose_variance(
    epsilon: pl.DataFrame,
    min_pixels: int = MIN_PIXELS_REGION,
    alpha: float = 0.3, # The region’s total yield is relatively stable, with most fluctuation coming from the regional effect.
    beta:  float = 0.7,
) -> tuple[pl.DataFrame, pl.DataFrame]:
    """
    Three-level variance decomposition.

    Step 1 — Remove country mean
    ----------------------------
    epsilon_centered[i] = log_ratio[i] - mean(log_ratio over country × crop)

    All subsequent steps operate on epsilon_centered, so the country-level
    systematic offset is removed before computing regional statistics.

    Step 2 — Regional mean (mu_reg) and local spread per (ADM1 × crop)
    -------------------------------------------------------------------
    mu_reg[r]      = mean(epsilon_centered)           over all pixels in r
    sigma_local[r] = std(epsilon_centered - mu_reg[r]) over all pixels in r

    mu_reg captures the regional allocation deviation that SPAM's spatial
    model introduced on top of the country calibration.

    Step 3 — sigma_regional as cross-regional std within (country × crop)
    -----------------------------------------------------------------------
    sigma_regional[c] = std(mu_reg[r])  over all ADM1 regions r in country c

    Rationale: SPAM trusts country totals (FAO calibration). The uncertainty
    lives in how the country total is distributed across regions. The observed
    spread of mu_reg values within a country directly measures how variable
    SPAM's within-country allocation is — without each region's own deviation
    acting as its own uncertainty (which would be self-referential).

    Fallback cascade
    ----------------
    A. ADM1 region has n_pixels < min_pixels
       → replace sigma_local and sigma_regional with country-level estimates

    B. Country has only 1 ADM1 region (std undefined over a single value)
       → sigma_regional = |mu_reg| for that region (conservative point estimate)

    C. sigma_regional still null after A/B (no country data at all)
       → sigma_regional = global median sigma_regional across all countries

    Step 4 — Combined sigma
    -----------------------
    sigma_spam[r] = sqrt(alpha * sigma_local[r]^2 + beta * sigma_regional[c(r)]^2)

    With alpha=beta=1 this equals sigma_total (variance decomposition identity).
    Supply alpha < 1 or beta < 1 only to deliberately downweight a component.
    Lower alpha → less fluctuation in ADM1 sum.
    Higher beta (relative to alpha) → more shared fluctuation, less independent noise.

    Returns
    -------
    results_df    : per-(GID_1, crop) sigma table  — primary output for mc_engine
    country_stats : per-(GID_0, crop) statistics   — diagnostics and fallback record
    """

    # ── Step 1: Country mean removal ─────────────────────────────────────────
    epsilon = epsilon.with_columns(
        (
            pl.col("log_ratio")
            - pl.col("log_ratio").mean().over(["crop", "adm1_country_gid"])
        ).alias("epsilon_centered")
    )

    # ── Pixel count per (ADM1 × crop) ────────────────────────────────────────
    n_pixels_df = (
        epsilon
        .filter(pl.col("GID_1").is_not_null())
        .group_by(["GID_1", "crop"])
        .agg(pl.len().alias("n_pixels"))
    )

    # ── Step 2: Regional mean and local spread ────────────────────────────────
    mu_by_adm1_crop = (
        epsilon
        .group_by(["GID_1", "adm1_country_gid", "crop"])
        .agg(
            pl.col("epsilon_centered").mean().alias("mu_reg"),
        )
    )

    sigma_local_by_adm1_crop = (
        epsilon
        .group_by(["GID_1", "crop"])
        .agg(
            (pl.col("epsilon_centered") - pl.col("epsilon_centered").mean())
            .std()
            .alias("sigma_local")
        )
    )

    # sigma_total is kept as a diagnostic: with alpha=beta=1, sigma_spam ≈ sigma_total
    sigma_total_by_adm1_crop = (
        epsilon
        .group_by(["GID_1", "crop"])
        .agg(
            pl.col("epsilon_centered").std().alias("sigma_total")
        )
    )

    # ── Step 3: Cross-regional std within (country × crop) ───────────────────
    #
    # For each country, collect all ADM1 mu_reg values and take their std.
    # A country calibrated only at national level (no sub-national FAO data)
    # will show large spread — SPAM had no regional constraint to pull
    # allocations toward reality. A country with sub-national data shows
    # smaller spread. This naturally encodes calibration quality without
    # needing explicit quality multipliers.
    #
    sigma_regional_by_country = (
        mu_by_adm1_crop
        .group_by(["adm1_country_gid", "crop"])
        .agg([
            pl.col("mu_reg").std().alias("sigma_regional"),
            pl.col("mu_reg").mean().alias("mu_reg_country_mean"),
            pl.len().alias("n_adm1_in_country"),
        ])
    )

    # ── Country-level fallback stats ──────────────────────────────────────────
    country_stats = (
        epsilon
        .group_by(["adm1_country_gid", "crop"])
        .agg([
            pl.col("epsilon_centered").mean().alias("mu_country_centered"),
            pl.col("epsilon_centered").std().alias("sigma_country_total"),
            pl.len().alias("n_pixels_country"),
        ])
        .join(sigma_regional_by_country, on=["adm1_country_gid", "crop"], how="left")
    )

    # ── Join all components to ADM1 level ────────────────────────────────────
    results_df = (
        n_pixels_df

        .join(
            mu_by_adm1_crop.select(["GID_1", "crop", "mu_reg", "adm1_country_gid"]),
            on=["GID_1", "crop"], how="left",
        )
        .join(sigma_local_by_adm1_crop,  on=["GID_1", "crop"], how="left")
        .join(sigma_total_by_adm1_crop,  on=["GID_1", "crop"], how="left")
        .join(
            sigma_regional_by_country.select([
                "adm1_country_gid", "crop",
                "sigma_regional", "n_adm1_in_country", "mu_reg_country_mean",
            ]),
            on=["adm1_country_gid", "crop"], how="left",
        )
        .join(
            country_stats.select([
                "adm1_country_gid", "crop",
                "mu_country_centered", "sigma_country_total",
            ]),
            on=["adm1_country_gid", "crop"], how="left",
        )
    )

    # ── Fallback B: single-ADM1 country → |mu_reg| ───────────────────────────
    results_df = results_df.with_columns(
        pl.when(
            pl.col("sigma_regional").is_null() |
            (pl.col("n_adm1_in_country") < 2)
        )
        .then(pl.col("mu_reg").abs())
        .otherwise(pl.col("sigma_regional"))
        .alias("sigma_regional")
    )
 
    # ── Fallback A: ADM1 with too few pixels → country-level estimates ────────
    results_df = results_df.with_columns([
 
        pl.when(pl.col("n_pixels") < min_pixels)
          .then(pl.col("sigma_country_total"))
          .otherwise(pl.col("sigma_local"))
          .alias("sigma_local"),
 
        pl.when(pl.col("n_pixels") < min_pixels)
          .then(
              pl.when(pl.col("n_adm1_in_country") >= 2)
                .then(pl.col("sigma_regional"))
                .otherwise(pl.col("mu_country_centered").abs())
          )
          .otherwise(pl.col("sigma_regional"))
          .alias("sigma_regional"),
 
        pl.when(pl.col("n_pixels") < min_pixels)
          .then(pl.col("sigma_country_total"))
          .otherwise(pl.col("sigma_total"))
          .alias("sigma_total"),
 
        # Audit column: which method was used for sigma_regional?
        pl.when(pl.col("n_pixels") < min_pixels)
          .then(pl.lit("country_fallback"))
          .when(pl.col("n_adm1_in_country") < 2)
          .then(pl.lit("abs_mu_reg"))
          .otherwise(pl.lit("cross_regional_std"))
          .alias("sigma_regional_method"),
    ])
 
    # ── Fallback C: sigma_regional still null → per-crop global median ────────
    #
    # Compute the median sigma_regional separately for each crop, using only
    # rows that successfully used 'cross_regional_std'. This respects the
    # fact that different crops have very different uncertainty profiles.
    #
    # Hard floor (0.10) is applied per crop if that crop has no
    # 'cross_regional_std' rows at all (e.g. a rarely-grown crop with
    # universally sparse pixel coverage).
    #
    global_median_per_crop = (
        results_df
        .filter(
            pl.col("sigma_regional").is_not_null() &
            (pl.col("sigma_regional_method") == "cross_regional_std")
        )
        .group_by("crop")
        .agg(pl.col("sigma_regional").median().alias("_global_median"))
    )
 
    # Overall fallback: median across all crops — used only if a crop has
    # zero cross_regional_std rows AND the per-crop join returns null.
    overall_fallback = (
        results_df
        .filter(pl.col("sigma_regional").is_not_null())
        ["sigma_regional"]
        .median()
    ) or 0.10
 
    # Record which rows genuinely need Fallback C before any filling occurs,
    # so the method label is applied precisely to those rows.
    results_df = (
        results_df
        .with_columns(pl.col("sigma_regional").is_null().alias("_needs_global_fallback"))
        .join(global_median_per_crop, on="crop", how="left")
        .with_columns(pl.col("_global_median").fill_null(overall_fallback))
        .with_columns([
            pl.when(pl.col("_needs_global_fallback"))
              .then(pl.col("_global_median"))
              .otherwise(pl.col("sigma_regional"))
              .alias("sigma_regional"),
 
            pl.when(pl.col("_needs_global_fallback"))
              .then(pl.lit("global_crop_fallback"))
              .otherwise(pl.col("sigma_regional_method"))
              .alias("sigma_regional_method"),
        ])
        .drop(["_needs_global_fallback", "_global_median"])
    )


    # ── Final null guard: fill any remaining NaN sigma_local / sigma_regional
    #    with per-crop global medians before computing sigma_spam ─────────────
    results_df = results_df.with_columns([
        pl.col("sigma_local")
        .fill_nan(None).alias("sigma_local"),
        pl.col("sigma_regional")
        .fill_nan(None).alias("sigma_regional"),
    ])

    results_df = (
        results_df
        .with_columns(
            (pl.col("sigma_local").is_null() | pl.col("sigma_regional").is_null())
            .alias("_needs_final_fallback")
        )
        .with_columns([
            pl.col("sigma_local")
            .fill_null(pl.col("sigma_local").median().over("crop"))
            .fill_null(0.10)
            .alias("sigma_local"),

            pl.col("sigma_regional")
            .fill_null(pl.col("sigma_regional").median().over("crop"))
            .fill_null(0.10)
            .alias("sigma_regional"),
        ])
        .with_columns(
            pl.when(pl.col("_needs_final_fallback"))
            .then(pl.lit("global_crop_fallback"))
            .otherwise(pl.col("sigma_regional_method"))
            .alias("sigma_regional_method")
        )
        .drop("_needs_final_fallback")
    )


    # ── Step 4: Combined sigma ────────────────────────────────────────────────
    results_df = results_df.with_columns(
        (
            (alpha * pl.col("sigma_local")    ** 2
           + beta  * pl.col("sigma_regional") ** 2)
            .sqrt()
            .alias("sigma_spam")
        )
    )

    return results_df.sort(["GID_1", "crop"]), country_stats


# ─────────────────────────────────────────────────────────────────────────────
# Variance budget summary
# ─────────────────────────────────────────────────────────────────────────────

def print_variance_budget(results_df: pl.DataFrame, crop: str) -> None:
    """Print a concise variance breakdown for one crop."""
    crop_df = results_df.filter(pl.col("crop") == crop)
    if crop_df.is_empty():
        return

    n_total      = len(crop_df)
    n_cross      = crop_df.filter(pl.col("sigma_regional_method") == "cross_regional_std").height
    n_abs_mu     = crop_df.filter(pl.col("sigma_regional_method") == "abs_mu_reg").height
    n_country_fb = crop_df.filter(pl.col("sigma_regional_method") == "country_fallback").height
    n_global_fb  = crop_df.filter(pl.col("sigma_regional_method") == "global_crop_fallback").height

    print(f"\n── Variance Budget: {crop}  ({n_total} ADM1 regions) ──────────────────────")
    print(f"  σ_regional method: cross_regional_std={n_cross}  "
          f"abs_mu_reg={n_abs_mu}  country_fallback={n_country_fb} ({n_country_fb/n_total:.1%}%)  "
          f"  global_crop_fallback={n_global_fb}")
    print(f"  sigma_spam     median={crop_df['sigma_spam'].median():.4f}"
          #f"  (≈{crop_df['sigma_spam'].median()*100:.1f}% CV)"
          f"  (≈{(((crop_df['sigma_spam'] ** 2).exp() - 1).sqrt()).median()*100:.1f}% linear CV)"
          f"  p25={crop_df['sigma_spam'].quantile(0.25):.4f}"
          f"  p75={crop_df['sigma_spam'].quantile(0.75):.4f}")
    print(f"  sigma_local    median={crop_df['sigma_local'].median():.4f}")
    print(f"  sigma_regional median={crop_df['sigma_regional'].median():.4f}")
    print(f"  sigma_total    median={crop_df['sigma_total'].median():.4f}")

    sl2 = (crop_df["sigma_local"]    ** 2).mean()
    sr2 = (crop_df["sigma_regional"] ** 2).mean()
    tot = (sl2 or 0.0) + (sr2 or 0.0)
    if tot > 0:
        print(f"  Variance share: local={100*sl2/tot:.1f}%  regional={100*sr2/tot:.1f}%")

    # Sanity checks:
    n_nan = crop_df["sigma_spam"].is_null().sum()
    print(f"Sanity check: {n_nan} ADM1 regions have NaN sigma_spam (should be 0)")
    n_zero = (crop_df["sigma_spam"] <= 0).sum()
    print(f"Sanity check: {n_zero} ADM1 regions have sigma_spam <= 0 (should be 0)")
    print("─" * 65)


# ─────────────────────────────────────────────────────────────────────────────
# CLI
# ─────────────────────────────────────────────────────────────────────────────

def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description=(
            "SPAM2020 vs GAEZ bias decomposition.\n"
            "Produces sigma tables per (GID_1, crop) for use in 02_mc_engine.py."
        ),
        formatter_class=argparse.ArgumentDefaultsHelpFormatter,
    )
    parser.add_argument(
        "--spam-version", type=str, default='V2', choices=['v1', 'V2'],
        help="SPAM version (sets v1r0 or V2r0 in filename).",
    )
    parser.add_argument(
        "--crops", nargs="+", default=DEFAULT_CROPS, metavar="CROP",
        help="Crop type codes, e.g. WHEA RICE MAIZ.",
    )
    parser.add_argument(
        "--spam-dir", type=str, default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/SPAM2020V2/spam2020V2r0_global_production",
        help="Directory containing SPAM GeoTIFF files.",
    )
    parser.add_argument(
        "--gaez-dir", type=str, default="/Users/myliheik/Documents/GISdata/GAEZv5/PRD",
        help="Directory containing GAEZ GeoTIFF files.",
    )
    parser.add_argument(
        "--world-polygons", type=str, default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/article_griddedprot/Data/Input/Polygons/gadm_410-levels.gpkg",
        help="GeoPackage with layers ADM_0 (GID_0) and ADM_1 (GID_1).",
    )
    parser.add_argument(
        "--output-dir", type=str, default="/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/01_sigma_tables",
        help="Output directory for sigma tables.",
    )
    parser.add_argument(
        "--alpha", type=float, default=1.0,
        help="Weight for local variance. 1.0 = unweighted total.",
    )
    parser.add_argument(
        "--beta", type=float, default=1.0,
        help="Weight for regional variance. 1.0 = unweighted total.",
    )
    parser.add_argument(
        "--min-pixels", type=int, default=MIN_PIXELS_REGION,
        help="ADM1 regions below this pixel count fall back to country-level estimates.",
    )
    return parser.parse_args()

# ─────────────────────────────────────────────────────────────────────────────
# Main
# ─────────────────────────────────────────────────────────────────────────────

def main() -> None:
    args = parse_args()

    out_dir = Path(os.path.join(args.output_dir, args.spam_version))
    out_dir.mkdir(parents=True, exist_ok=True)

    # ── Validate input files ──────────────────────────────────────────────────
    missing = []
    for crop in args.crops:
        for p in [spam_filename(args.spam_dir, args.spam_version, crop),
                  gaez_filename(args.gaez_dir, crop)]:
            if not p.exists():
                missing.append(str(p))
    if missing:
        print("ERROR: Missing input files:")
        for f in missing:
            print(f"  {f}")
        sys.exit(1)

    # ── Build masks once, using the first crop's grid as the reference ────────
    print("Building region masks …")
    ref_profile = load_spam(
        spam_filename(args.spam_dir, args.spam_version, args.crops[0])
    )[1]
    adm0_mask, adm1_mask, adm0_df, adm1_df = build_masks(args.world_polygons, ref_profile)
    print(f"  ADM_0: {len(adm0_df)} countries  |  ADM_1: {len(adm1_df)} regions")

    # ── Load and flatten rasters for each crop ────────────────────────────────
    all_dfs: list[pl.DataFrame] = []

    for crop in args.crops:
        print(f"\nLoading {crop} …")
        spam_arr, profile = load_spam(spam_filename(args.spam_dir, args.spam_version, crop))
        gaez_arr = load_gaez_aligned(gaez_filename(args.gaez_dir, crop), profile)

        # Mask GAEZ by SPAM valid mask
        spam_valid_mask = np.isfinite(spam_arr)
        gaez_arr[~spam_valid_mask] = np.nan

        # Mask out zero values in GAEZ (to avoid log(0))
        gaezzero_mask = (gaez_arr == 0)
        if np.any(gaezzero_mask):
            print(f"Warning: {np.sum(gaezzero_mask)} zero values in GAEZ for {crop}, masking as NaN.")
            gaez_arr[gaezzero_mask] = np.nan

        df = raster_to_df(spam_arr, gaez_arr, adm0_mask, adm1_mask, adm0_df, adm1_df, crop)
        print(f"  Valid pixels: {len(df):,}")
        all_dfs.append(df)

    # ── Decompose variance jointly across all crops ───────────────────────────
    # Processing all crops together keeps the output a single unified table
    # and lets Polars window functions operate consistently.
    print("\nDecomposing variance …")
    epsilon_all = pl.concat(all_dfs, how="vertical")

    results_df, country_stats = decompose_variance(
        epsilon_all,
        min_pixels=args.min_pixels,
        alpha=args.alpha,
        beta=args.beta,
    )

    for crop in args.crops:
        print_variance_budget(results_df, crop)

    # ── Save outputs ─────────────────────────────────────────────────────────
    sigma_path   = out_dir / "sigma_by_adm1_crop.parquet"
    country_path = out_dir / "sigma_country_fallback.parquet"

    results_df.write_parquet(sigma_path)
    country_stats.write_parquet(country_path)
    results_df.write_csv(out_dir / "sigma_by_adm1_crop.csv")

    epsilon_all.write_parquet(out_dir / "epsilon_all_pixels.parquet")
    
    print(f"\nSaved:")
    print(f"  {sigma_path}     ({len(results_df):,} rows)")
    print(f"  {country_path}   ({len(country_stats):,} rows)")
    print(f"  {out_dir / 'sigma_by_adm1_crop.csv'}  (CSV copy)")

    # ── Method coverage across all crops ─────────────────────────────────────
    print("\nσ_regional method coverage (all crops combined):")
    print(
        results_df
        .group_by("sigma_regional_method")
        .agg(pl.len().alias("n_adm1_regions"))
        .sort("sigma_regional_method")
    )
    

if __name__ == "__main__":
    main()
