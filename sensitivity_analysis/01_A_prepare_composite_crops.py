"""
2026-04-23 MY 

Make composite rasters for GAEZ crop types by summing SPAM rasters for matching crop codes.



When matching SPAM2020 and GAEZv5, we can match the crop only partially:

# 1-to-1 direct matches:
['WHEA', 'RICE', 'BARL', 'MAIZ', 'SORG', 'CASS', 'SOYB', 'GROU', 'CNUT']

# Many SPAM → one GAEZ composites (sum SPAM layers before comparing)
crop_lookup_composite <- tribble(
  ~match_name,   ~SPAM_codes,                                    ~GAEZ_code,
  "POTSWPO",     c("POTA","SWPO"),                               "POT",
  "YAMSORTS",    c("YAMS","ORTS"),                               "ORT",
  "MILLETS",     c("PMIL","MILL"),                               "MLT",
  "PULSES",      c("BEAN","CHIC","COWP","PIGE","OPUL","LENT"),   "PLS",
  "OTHERCER",    c("OCER"),                                      "OCE",
  "BANANAPLNT",  c("BANA","PLNT"),                               "BAN"
)


# unmatched_crops are those in SPAM but not in GAEZ, so we can't do pixel-level comparison for them.
"TROF", "TEMF", "VEGE"


Combine SPAM rasters into GAEZ crop-type rasters.

RUN:

python 01_prepare_composite_crops.py --spam-version v1

- Default spam_version: V2
"""
from pathlib import Path
import os
import glob
import logging
import argparse
import numpy as np
import rasterio
from rasterio.warp import reproject, Resampling

logging.basicConfig(level=logging.INFO, format="%(levelname)s: %(message)s")


# --- crop lookup composite (from Reeti's R tribble) ---
CROP_LOOKUP_COMPOSITE = [
    {"match_name": "POTSWPO",  "SPAM_codes": ["POTA", "SWPO"],                          "GAEZ_code": "POT"},
    {"match_name": "YAMSORTS", "SPAM_codes": ["YAMS", "ORTS"],                          "GAEZ_code": "ORT"},
    {"match_name": "MILLETS",  "SPAM_codes": ["PMIL", "MILL"],                          "GAEZ_code": "MLT"},
    {"match_name": "PULSES",   "SPAM_codes": ["BEAN", "CHIC", "COWP", "PIGE", "OPUL", "LENT"], "GAEZ_code": "PLS"},
#    {"match_name": "OTHERCER", "SPAM_codes": ["OCER"],                                  "GAEZ_code": "OCE"}, # already listed in perfect matches, so skip here
    {"match_name": "BANANAPLNT","SPAM_codes": ["BANA", "PLNT"],                         "GAEZ_code": "BAN"},
]


def spam_filename(spam_dir: str, spam_version: str, croptype: str):
    """
    Return sorted list of SPAM raster filepaths for a given SPAM code and spam_version.

    Pattern used:
      spam2020_{spam_version}r0_global_P_{croptype}_A*.tif
    """
    pattern = str(Path(spam_dir) / f"spam2020_{spam_version}r0_global_P_{croptype}_A*.tif")
    return sorted(glob.glob(pattern))


def reproject_to_template(src_array, src_transform, src_crs, dst_shape, dst_transform, dst_crs, resampling=Resampling.nearest):
    """Reproject a 2D numpy array to the destination template."""
    dst = np.zeros(dst_shape, dtype="float64")
    reproject(
        source=src_array,
        destination=dst,
        src_transform=src_transform,
        src_crs=src_crs,
        dst_transform=dst_transform,
        dst_crs=dst_crs,
        resampling=resampling,
        dtype="float64",
    )
    return dst


def main(spam_version: str):
    """
    Main processing: for each composite crop group, find SPAM files for listed codes,
    sum them (reprojecting/resampling to a common template if necessary), and write
    one GeoTIFF named by the GAEZ code.
    """

    if args.spam_version.lower() == "v1":
        SPAM_DIR = "/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/article_griddedprot/Data/Input/mapspam/SPAM2020/global_prod"
    else:
        SPAM_DIR = "/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/SPAM2020V2/spam2020V2r0_global_production"



    for entry in CROP_LOOKUP_COMPOSITE:
        #match_name = entry["match_name"]
        gaez = entry["GAEZ_code"]
        spam_codes = entry["SPAM_codes"]
        logging.info(f"Processing {gaez} with SPAM codes {spam_codes}...")
        accum = None
        valid_count = None
        template_profile = None
        template_transform = None
        template_crs = None
        template_shape = None

        for code in spam_codes:
            #print(code)
            files = spam_filename(SPAM_DIR, spam_version, code)
            #print(files)
            if not files:
                logging.warning(f"No SPAM files found for code {code}; skipping.")
                continue

            for fp in files:
                #print(fp)
                with rasterio.open(fp) as src:
                    data = src.read(1)
                    nod = src.nodata
                    if nod is None:
                        valid = np.isfinite(data).astype("uint8")
                        data = np.where(valid, data, 0.0).astype("float64")
                    else:
                        valid = (data != nod).astype("uint8")
                        data = np.where(valid, data, 0.0).astype("float64")

                    if accum is None:
                        template_profile = src.profile.copy()
                        template_transform = src.transform
                        template_crs = src.crs
                        template_shape = (src.height, src.width)
                        accum = np.zeros(template_shape, dtype="float64")
                        valid_count = np.zeros(template_shape, dtype="uint16")
                        needs_reproj = False
                    else:
                        needs_reproj = (src.crs != template_crs) or (src.transform != template_transform) or (src.height, src.width) != template_shape

                    if needs_reproj:
                        dst_data = reproject_to_template(data, src.transform, src.crs, template_shape, template_transform, template_crs, resampling=Resampling.nearest)
                        dst_mask = reproject_to_template(valid.astype("uint8"), src.transform, src.crs, template_shape, template_transform, template_crs, resampling=Resampling.nearest)
                        dst_mask = np.rint(dst_mask).astype("uint8")
                    else:
                        dst_data = data
                        dst_mask = valid

                    accum += dst_data
                    valid_count += dst_mask

        if accum is None:
            logging.warning(f"No data found for group {gaez} (codes: {spam_codes}) — nothing written.")
            continue

        out_profile = template_profile.copy()
        out_nodata = out_profile.get("nodata", -9999)
        out_array = accum.copy()
        out_array[valid_count == 0] = out_nodata

        out_profile.update(count=1, compress="LZW", nodata=out_nodata)
        match_name = entry["match_name"]
        out_fp = os.path.join(SPAM_DIR, f"spam2020_{args.spam_version}r0_global_P_{gaez}_A.tif")
        with rasterio.open(out_fp, "w", **out_profile) as dst:
            dst.write(out_array.astype("float32"), 1)

        logging.info(f"Wrote combined raster for {gaez} -> {out_fp}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Combine SPAM rasters into GAEZ crop-type rasters.")
    parser.add_argument("--spam-version", dest="spam_version", default="V2", help="SPAM version token used in filenames (default: V2)")
    args = parser.parse_args()
    main(args.spam_version)