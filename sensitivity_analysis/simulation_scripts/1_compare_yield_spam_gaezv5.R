# author: Reeti Nykänen
# 2026
#uses new v2.2 spam data now


# estimated cv is computed from all logratios in adm1, so that special crops affect the uncertainty less
# so do not compute crop specific cv in adm1 first but use all logratios in adm1 to compute a single cv for the adm1 (which is used for protein and kcal etc.)
# -> pool all pixel log-ratios in the ADM1 (across all crops) and compute a single SD of those pooled log-ratios. 
# that gives the ADM1 CV that reflects the actual distribution of pixels (so crops with more pixels contribute proportionally).


# this was done with production earlier but later changed to yields, so some of the code and comments may still refer to production but should be interpreted as yields (kg/ha) now.
# ("median cv" is also an old var name from before)


#set terra temp to:
#"Data\Terra_temp"
terraOptions(tempdir = here("Data", "Terra_temp"))

gc()

# Crop matching table
list.files(here("Data","Input","gaez","gaez_v5_yields_production","YLD"))
#this excel file explains the crops in gaez v5
# READ SHEET "Module VI" from the xlsx!
gaez_v5_crop_list <- here("Data","Input","gaez","gaez_v5_yields_production","Appendix.4-1.List.of.Crops.xlsx")
readxl::read_excel(gaez_v5_crop_list, sheet = "Module VI") |>
  dplyr::select(GAEZ_code = `GAEZ crop code`, name = `Name`) |>
  print(n = 100)

# 1-to-1 direct matches (unchanged)
crop_lookup_direct <- tribble(
  ~SPAM_code, ~SPAM_name,    ~GAEZ_code,
  "WHEA",     "Wheat",       "WHE",
  "RICE",     "Rice",        "RCW",
  "BARL",     "Barley",      "BRL",
  "MAIZ",     "Maize",       "MZE",
  "SORG",     "Sorghum",     "SRG",
  "CASS",     "Cassava",     "CSV",
  "SOYB",     "Soybean",     "SOY",
  "GROU",     "Groundnuts",  "GRD",
  "CNUT",     "Coconut",     "CON"
)

# Many SPAM → one GAEZ composites (should these even be used if we have to average SPAM layers?)
crop_lookup_composite <- tribble(
  ~match_name,   ~SPAM_codes,                                    ~GAEZ_code,
  "POTSWPO",     c("POTA","SWPO"),                               "POT",
  "YAMSORTS",    c("YAMS","ORTS"),                               "ORT",
  "MILLETS",     c("PMIL","MILL"),                               "MLT",
  "PULSES",      c("BEAN","CHIC","COWP","PIGE","OPUL","LENT"),   "PLS",
  "OTHERCER",    c("OCER"),                                      "OCE",
  "BANANAPLNT",  c("BANA","PLNT"),                               "BAN"
)

perfect_crops    <- crop_lookup_direct$SPAM_code
composite_names  <- crop_lookup_composite$match_name
all_match_names  <- c(perfect_crops, composite_names)

# unmatched_crops are those in SPAM but not in GAEZ, so we can't do pixel-level comparison for them.
unmatched_crops <- c("TROF","TEMF","VEGE")


#Load SPAM production rasters
gaez_prd_path <- here("Data","Input","gaez","gaez_v5_yields_production","YLD") #NOTE PATH TO PRD FOLDER!!!!!!!!!!!!!!!!!!!

if (!exists("r_spam_prod_mt_raw")) {
  cat("Loading SPAM production rasters...\n")
  f_spam_prod_rast <- function(crop) {
    list.files(here("Data","Input","mapspam","v2.2","yield"),
               pattern = paste0("Y_", crop, "_A"), full.names = TRUE) |> rast()
  }
  r_spam_prod_all <- lapply(perfect_crops, f_spam_prod_rast) |> rast()
  names(r_spam_prod_all) <- perfect_crops
} else {
  r_spam_prod_all <- r_spam_prod_mt_raw[[
    intersect(perfect_crops, names(r_spam_prod_mt_raw))]]
  # Load any missing crops
  missing <- setdiff(perfect_crops, names(r_spam_prod_all))
  if (length(missing) > 0) {
    f_spam_prod_rast <- function(crop) {
      list.files(here("Data","Input","mapspam","v2.2","yield"),
                 pattern = paste0("Y_", crop, "_A"), full.names = TRUE) |> rast()
    }
    extra <- lapply(missing, f_spam_prod_rast) |> rast()
    names(extra) <- missing
    r_spam_prod_all <- c(r_spam_prod_all, extra)
  }
  r_spam_prod_all <- r_spam_prod_all[[perfect_crops]]
}

# Load GAEZ v5 production rasters (WST = all systems)
cat("Loading GAEZ v5 production rasters...\n")
f_gaez_prod_rast <- function(gaez_code) {
  f <- file.path(gaez_prd_path,
                 paste0("GAEZ-V5.RES06-YLD.", gaez_code, ".WST.tif"))
  if (!file.exists(f)) stop("GAEZ file not found: ", f)
  rast(f) * 1000 # convert from t/ha to kg/ha for yield comparison
}
r_gaez_prod <- lapply(crop_lookup_direct$GAEZ_code, f_gaez_prod_rast) |> rast()
names(r_gaez_prod) <- perfect_crops


# correct sanity check for yields — compare pixel-level means and medians
cat("=== summing global totals makes no sense for yields, so here is per pix ratios ===\n")
cat("=== Yield sanity check (pixel-level, kg/ha) ===\n")
for (crop in perfect_crops) {
  s_mean <- global(r_spam_prod_all[[crop]], "mean", na.rm=TRUE)[[1]]
  g_mean <- global(r_gaez_prod[[crop]],     "mean", na.rm=TRUE)[[1]]
  s_med  <- median(values(r_spam_prod_all[[crop]]), na.rm=TRUE)
  g_med  <- median(values(r_gaez_prod[[crop]]),     na.rm=TRUE)
  cat(sprintf("  %-6s  SPAM mean: %6.0f kg/ha  GAEZ mean: %6.0f kg/ha  ratio: %.2f  |  SPAM median: %5.0f  GAEZ median: %5.0f\n",
              crop, s_mean, g_mean, g_mean/s_mean, s_med, g_med))
}


# Spatial layers — template, country raster, ADM1 raster, continent raster
if (!exists("template_rast_5arcmin"))
  template_rast_5arcmin <- rast(nrows=2160, ncols=4320, crs="EPSG:4326")

# --- ADM0: country FAO_ID raster ---
if (!exists("adm10_simple_faoadded"))
  adm10_simple_faoadded <-
    here("Data","Intermediate_input","adm10_simple_faoadded.gpkg") |>
    st_read(quiet=TRUE)

if (!exists("cntry_raster"))
  cntry_raster <- rasterize(vect(adm10_simple_faoadded),
                             template_rast_5arcmin, field="FAO_ID")

country_lookup <- adm10_simple_faoadded |>
  st_drop_geometry() |>
  dplyr::select(FAO_ID, ADMIN, REGION_UN) |>
  distinct()

# --- ADM1: first-level subdivision raster ---
cat("Loading and rasterising ADM1 boundaries...\n")
# load ONCE as sf
adm1_poly <- st_read(
  here("Data","Input","Polygons","gadm_410-levels.gpkg"),
  layer = "ADM_1", quiet = TRUE
) |>
  dplyr::select(GID_0, COUNTRY, GID_1, NAME_1) |> # unique integer for each
  mutate(adm1_id = as.integer(factor(GID_1)))

#had an ID mismathc issue here before

# convert to SpatVector from the SAME sf object — guaranteed same IDs
adm1_spvect <- vect(adm1_poly)  # ← from adm1_poly, not re-read from file
r_adm1 <- rasterize(adm1_spvect, template_rast_5arcmin, field = "adm1_id")

adm1_lookup <- adm1_poly |>
  st_drop_geometry() |>
  dplyr::select(adm1_id, GID_0, GID_1, NAME_1, COUNTRY) |>
  distinct()

# --- Continent raster ---
continent_rcl <- country_lookup |>
  mutate(cont_id = as.integer(factor(REGION_UN))) |>
  dplyr::select(FAO_ID, cont_id) |>
  filter(!is.na(FAO_ID)) |>
  as.matrix()
r_continent <- classify(cntry_raster, continent_rcl, others=NA)

continent_id_lkp <- country_lookup |>
  mutate(cont_id = as.integer(factor(REGION_UN))) |>
  distinct(cont_id, continent = REGION_UN)

# Per-pixel log-ratio rasters
SPAM_MIN_KG_HA <- 0.001  # effectively no threshold — only removes truly absent crops

compute_log_ratio <- function(crop) {
  r_spam <- r_spam_prod_all[[crop]]
  r_gaez <- r_gaez_prod[[crop]]
  # mask where EITHER is below threshold — not just SPAM             (is this justified?)
  r_masked <- ifel(r_spam < SPAM_MIN_KG_HA | r_gaez < SPAM_MIN_KG_HA, NA, r_spam)
  r_ratio  <- log(r_gaez / r_masked)
  r_ratio  <- classify(r_ratio,
               matrix(c(-Inf, NA, Inf, NA), ncol = 2, byrow = TRUE))
  names(r_ratio) <- crop
  r_ratio
}

cat("\nComputing per-pixel log-ratios...\n")
log_ratio_list <- lapply(perfect_crops, compute_log_ratio)
names(log_ratio_list) <- perfect_crops

cat("\nAdding composites...\n")
# After computing log_ratio_list for perfect_crops, add composites:
for (j in seq_len(nrow(crop_lookup_composite))) {
  mname     <- crop_lookup_composite$match_name[j]
  scodes    <- crop_lookup_composite$SPAM_codes[[j]]
  gcode     <- crop_lookup_composite$GAEZ_code[j]

  # take an average of SPAM layers
  r_spam_avg <- rast(lapply(scodes, function(sc) {
    list.files(here("Data","Input","mapspam","v2.2","yield"),
              pattern = paste0("Y_", sc, "_A"), full.names = TRUE) |> rast()
  })) |> mean(na.rm = TRUE)

  # Load GAEZ composite layer
  r_gaez_comp <- rast(file.path(gaez_prd_path,
                                paste0("GAEZ-V5.RES06-YLD.", gcode, ".WST.tif"))) *  1000 # convert from t/ha to kg/ha

  # Bilateral mask + log-ratio (same logic as compute_log_ratio)
  r_masked <- ifel(r_spam_avg < SPAM_MIN_KG_HA | r_gaez_comp < SPAM_MIN_KG_HA,
                   NA, r_spam_avg)
  r_ratio  <- log(r_gaez_comp / r_masked)
  r_ratio  <- classify(r_ratio,
                matrix(c(-Inf, NA, Inf, NA), ncol = 2, byrow = TRUE))
  names(r_ratio) <- mname
  log_ratio_list[[mname]] <- r_ratio

  cat("per pix ratios for the composite\n")
    s_mean <- global(r_spam_avg,   "mean", na.rm=TRUE)[[1]]
    g_mean <- global(r_gaez_comp,  "mean", na.rm=TRUE)[[1]]
    s_med  <- median(values(r_spam_avg),  na.rm=TRUE)
    g_med  <- median(values(r_gaez_comp), na.rm=TRUE)
    cat(sprintf("  %-12s  SPAM mean: %6.0f kg/ha  GAEZ mean: %6.0f kg/ha  ratio: %.2f  |  SPAM median: %5.0f  GAEZ median: %5.0f\n",
                mname, s_mean, g_mean, g_mean/s_mean, s_med, g_med))

}
gc()

# Extract pixel values — chunked by crop to avoid bad_alloc
cat("Extracting pixel values with spatial labels...\n")
# Pre-extract spatial label vectors once
fao_vals  <- values(cntry_raster, na.rm = FALSE)[, 1]
adm1_vals <- values(r_adm1,       na.rm = FALSE)[, 1]
cont_vals <- values(r_continent,  na.rm = FALSE)[, 1]

# Country + continent label lookup (small table join — fine in memory)
# deduplicate before joining — keep one row per fao_id
country_label_lkp <- country_lookup |>
  mutate(cont_id = as.integer(factor(REGION_UN))) |>
  distinct(fao_id = FAO_ID, country = ADMIN, continent = REGION_UN) |>
  group_by(fao_id) |>
  slice_head(n = 1) |>
  ungroup()

adm1_label_lkp <- adm1_lookup |>
  dplyr::select(adm1_id, adm1_name = NAME_1,
                adm1_gid = GID_1, adm1_country_gid = GID_0)

tmp_dir <- here("Data", "Terra_temp", "pixel_chunks")
dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)

for (crop in all_match_names) {
  cat("  extracting:", crop, "\n")

  ratio_vals <- values(log_ratio_list[[crop]], na.rm = FALSE)[, 1]
  spam_vals <- if (crop %in% perfect_crops) {
    values(r_spam_prod_all[[crop]], na.rm = FALSE)[, 1]
  } else {
    rep(NA_real_, ncell(log_ratio_list[[crop]]))
  }

  chunk <- tibble(
    crop      = crop,
    log_ratio = ratio_vals,
    spam_prod = spam_vals,
    fao_id    = fao_vals,
    adm1_id   = adm1_vals,
    cont_id   = cont_vals
  ) |>
    filter(!is.na(log_ratio), !is.na(fao_id), is.finite(log_ratio)) |>
    left_join(country_label_lkp, by = "fao_id") |>
    left_join(adm1_label_lkp,    by = "adm1_id")

  saveRDS(chunk, file.path(tmp_dir, paste0("chunk_", crop, ".rds")))
  rm(chunk, ratio_vals, spam_vals)
  gc(verbose = FALSE)
}

# Read chunks back and combine — each chunk is ~120k rows, fine individually
pixel_df <- lapply(all_match_names, function(crop)
  readRDS(file.path(tmp_dir, paste0("chunk_", crop, ".rds")))
) |> bind_rows()

# Free the large label vectors now that pixel_df is built
rm(fao_vals, adm1_vals, cont_vals)
gc()

cat(sprintf("Total pixels retained: %s\n",
            format(nrow(pixel_df), big.mark = ",")))

cat("Computing distributions at all spatial levels...\n")

# Level 4: full pixel (one row per crop × pixel — already in pixel_df)

# Level 3: ADM1 subdivision — POOL ALL PIXEL log-ratios ACROSS CROPS
cat("Computing ADM1 distributions (pooled across crops)...\n")

#(the datasets have some bias, which we could remove by subtracting the mean log-ratio per crop, so that the distributions reflect relative differences rather than absolute bias)
dist_adm1 <- pixel_df |>
  group_by(crop) |>
  mutate(log_ratio_debiased = log_ratio - mean(log_ratio, na.rm = TRUE)) |> # debias subtraction
  ungroup() |>
  group_by(adm1_gid) |>   # group by adm1_gid ONLY
  summarise(
    adm1_name        = first(adm1_name),       # take first value
    adm1_country_gid = first(adm1_country_gid),
    country          = first(country),
    continent        = first(continent),
    n_pixels         = n(),
    lr_sd_debiased   = sd(log_ratio_debiased, na.rm = TRUE),
    implied_cv       = lr_sd_debiased, # this is what sims use for CV in the MC, debiased SD of log-ratios
    lr_mean          = mean(log_ratio, na.rm = TRUE),
    lr_sd            = sd(log_ratio, na.rm = TRUE),
    lr_median        = median(log_ratio, na.rm = TRUE),
    lr_p05           = quantile(log_ratio, 0.05, na.rm = TRUE),
    lr_p25           = quantile(log_ratio, 0.25, na.rm = TRUE),
    lr_p75           = quantile(log_ratio, 0.75, na.rm = TRUE),
    lr_p95           = quantile(log_ratio, 0.95, na.rm = TRUE),
    ratio_median     = exp(lr_median),
    ratio_p05        = exp(lr_p05),
    ratio_p95        = exp(lr_p95),
    .groups = "drop"
  ) |>
  filter(n_pixels >= 10)

# add adm1_id for lookups (keep same name columns as before)
dist_adm1 <- dist_adm1 |> left_join(adm1_lookup |> dplyr::select(adm1_gid = GID_1, adm1_id),
                                    by = "adm1_gid")

gc()


# Level 2: national
# dist_national debiased version:
dist_national <- pixel_df |>
  group_by(crop) |>
  mutate(log_ratio_debiased = log_ratio - mean(log_ratio, na.rm = TRUE)) |>
  ungroup() |>
  group_by(crop, fao_id, country, continent) |>   # ← add country and continent
  summarise(
    n_pixels   = n(),
    lr_sd      = sd(log_ratio_debiased, na.rm = TRUE),
    implied_cv = lr_sd,
    lr_mean    = mean(log_ratio, na.rm = TRUE),
    lr_median  = median(log_ratio, na.rm = TRUE),
    lr_p05     = quantile(log_ratio, 0.05, na.rm = TRUE),
    lr_p25     = quantile(log_ratio, 0.25, na.rm = TRUE),
    lr_p75     = quantile(log_ratio, 0.75, na.rm = TRUE),
    lr_p95     = quantile(log_ratio, 0.95, na.rm = TRUE),
    ratio_median = exp(lr_median),
    ratio_p05    = exp(lr_p05),
    ratio_p95    = exp(lr_p95),
    .groups = "drop"
  ) |>
  filter(n_pixels >= 10)

# Level 1: continental
# Replace dist_continental with debiased version:
dist_continental <- pixel_df |>
  group_by(crop) |>
  mutate(log_ratio_debiased = log_ratio - mean(log_ratio, na.rm = TRUE)) |>
  ungroup() |>
  group_by(crop, continent) |>
  summarise(
    n_pixels   = n(),
    lr_sd      = sd(log_ratio_debiased, na.rm = TRUE),
    implied_cv = lr_sd,
    lr_mean    = mean(log_ratio, na.rm = TRUE),
    lr_median  = median(log_ratio, na.rm = TRUE),
    lr_p05     = quantile(log_ratio, 0.05, na.rm = TRUE),
    lr_p25     = quantile(log_ratio, 0.25, na.rm = TRUE),
    lr_p75     = quantile(log_ratio, 0.75, na.rm = TRUE),
    lr_p95     = quantile(log_ratio, 0.95, na.rm = TRUE),
    ratio_median = exp(lr_median),
    ratio_p05    = exp(lr_p05),
    ratio_p95    = exp(lr_p95),
    .groups = "drop"
  ) |>
  filter(n_pixels >= 10)

gc()
# Generalised continent-level distributions (across all matched crops combined)
cat("Computing generalised (cross-crop) continent distributions...\n")

dist_continental_general <- pixel_df |>
  group_by(crop) |>
  mutate(log_ratio_debiased = log_ratio - mean(log_ratio, na.rm = TRUE)) |>
  ungroup() |>
  group_by(continent) |>
  summarise(
    lr_sd      = sd(log_ratio_debiased, na.rm = TRUE),
    implied_cv = lr_sd,
    n_pixels        = n(),
    n_crops         = n_distinct(crop),
    lr_mean         = mean(log_ratio,           na.rm=TRUE),
    lr_median       = median(log_ratio,         na.rm=TRUE),
    lr_p05          = quantile(log_ratio, 0.05, na.rm=TRUE),
    lr_p25          = quantile(log_ratio, 0.25, na.rm=TRUE),
    lr_p75          = quantile(log_ratio, 0.75, na.rm=TRUE),
    lr_p95          = quantile(log_ratio, 0.95, na.rm=TRUE),
    ratio_median    = exp(lr_median),
    ratio_p05       = exp(lr_p05),
    ratio_p95       = exp(lr_p95),
    .groups = "drop"
  )

# Also a single global generalised fallback
dist_global_general <- pixel_df |>
  group_by(crop) |>
  mutate(log_ratio_debiased = log_ratio - mean(log_ratio, na.rm = TRUE)) |>
  ungroup() |>
  summarise(
    continent    = "GLOBAL",
    n_pixels     = n(),
    n_crops      = n_distinct(crop),
    lr_mean      = mean(log_ratio,              na.rm = TRUE),
    lr_sd        = sd(log_ratio_debiased,       na.rm = TRUE),  # debiased
    implied_cv   = lr_sd,
    lr_median    = median(log_ratio,            na.rm = TRUE),
    lr_p05       = quantile(log_ratio, 0.05,    na.rm = TRUE),
    lr_p25       = quantile(log_ratio, 0.25,    na.rm = TRUE),
    lr_p75       = quantile(log_ratio, 0.75,    na.rm = TRUE),
    lr_p95       = quantile(log_ratio, 0.95,    na.rm = TRUE),
    ratio_median = exp(lr_median),
    ratio_p05    = exp(lr_p05),
    ratio_p95    = exp(lr_p95)
  )

dist_continental_general_full <- bind_rows(dist_continental_general,
                                            dist_global_general)

# Per-crop summary for reference (national median CV per crop)
dist_crop_summary <- dist_national |>
  group_by(crop) |>
  summarise(
    n_countries  = n(),
    median_cv    = median(implied_cv, na.rm=TRUE),
    mean_cv      = mean(implied_cv,   na.rm=TRUE),
    p10_cv       = quantile(implied_cv, 0.10, na.rm=TRUE),
    p90_cv       = quantile(implied_cv, 0.90, na.rm=TRUE),
    .groups = "drop"
  )

out_dir <- here("Codes","sensitivity_analysis","MC_outputs")
dir.create(out_dir, showWarnings=FALSE, recursive=TRUE)

# CSVs — for use in MC script
write_csv(dist_continental,
          file.path(out_dir, "yield_gaez_spam_dist_continental_bycrop.csv"))
write_csv(dist_continental_general_full,
          file.path(out_dir, "yield_gaez_spam_dist_continental_general.csv"))
write_csv(dist_national,
          file.path(out_dir, "yield_gaez_spam_dist_national.csv"))
write_csv(dist_adm1,
          file.path(out_dir, "yield_gaez_spam_dist_adm1.csv"))
write_csv(dist_crop_summary,
          file.path(out_dir, "yield_gaez_spam_dist_crop_summary.csv"))

# Full pixel log-ratio data — save as RDS (too large for CSV, fast to reload)
saveRDS(pixel_df,
        file.path(out_dir, "yield_gaez_spam_pixel_logratio.rds"))

# Also a smaller CSV version (sample, for inspection)
set.seed(42)
pixel_df |>
  group_by(crop, continent) |>
  slice_sample(n = 500) |>
  ungroup() |>
  dplyr::select(crop, log_ratio, spam_prod, fao_id, country, continent,
                adm1_gid, adm1_name) |>
  write_csv(file.path(out_dir, "yield_gaez_spam_pixel_logratio_sample.csv"))

cat("\nFiles saved to MC_outputs/:\n")
cat("  yield_gaez_spam_dist_adm1.csv  ← pooled across crops ADM1 CV\n")

cat("=== (continent) distribution by crop (implied CV = log-ratio SD) ===\n")
dist_continental |>
  dplyr::select(crop, continent, n_pixels, ratio_median, implied_cv,
                ratio_p05, ratio_p95) |>
  arrange(crop, continent) |>
  print(n = 100)

cat("\n=== generalised continental CV (all matched crops pooled) ===\n")
cat("for SPAM crops with no GAEZ match\n")
dist_continental_general_full |>
  dplyr::select(continent, n_pixels, n_crops, lr_median, implied_cv,
                ratio_p05, ratio_p95) |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print()










library(ggplot2)



# adm1 distribution plotting


# # alias for plotting functions (adm1_sf used in extract_adm1_pixels)
# adm1_sf <- adm1_poly
# # WHEA and BARL pixel distributions for 4 random provinces
# target_adm1 <- tribble(
#   ~GID_1,      ~label,
#   "USA.16_1",  "Iowa, USA",
#   "BRA.13_1",  "Minas Gerais, Brazil",
#   "CHN.4_1",   "Fujian, China",
#   "FIN.4_1",   "Southern Finland, Finland"
# )

# # Load SPAM and GAEZ rasters for WHEA, BARL, MAIZ
# r_spam_whea <- list.files(here("Data","Input","mapspam","v2.2","yield"),
#                            pattern = "Y_WHEA_A", full.names = TRUE) |> rast()
# r_spam_barl <- list.files(here("Data","Input","mapspam","v2.2","yield"),
#                            pattern = "Y_BARL_A", full.names = TRUE) |> rast()
# r_spam_maiz <- list.files(here("Data","Input","mapspam","v2.2","yield"),
#                            pattern = "Y_MAIZ_A", full.names = TRUE) |> rast()

# r_gaez_whea <- rast(file.path(gaez_prd_path, "GAEZ-V5.RES06-YLD.WHE.WST.tif")) * 1000 # convert from t/ha to kg/ha for yield comparison
# r_gaez_barl <- rast(file.path(gaez_prd_path, "GAEZ-V5.RES06-YLD.BRL.WST.tif")) * 1000 # convert from t/ha to kg/ha for yield comparison
# r_gaez_maiz <- rast(file.path(gaez_prd_path, "GAEZ-V5.RES06-YLD.MZE.WST.tif")) * 1000 # convert from t/ha to kg/ha for yield comparison

# extract_adm1_pixels <- function(gid1, label, r_spam, r_gaez, crop_name) {
#   poly <- adm1_sf |> filter(GID_1 == gid1)
#   if (nrow(poly) == 0) { warning("GID_1 not found: ", gid1); return(NULL) }
#   v       <- vect(poly)
#   sp_vals <- terra::extract(r_spam, v)[, 2]
#   gz_vals <- terra::extract(r_gaez, v)[, 2]
#   bind_rows(
#     tibble(value = sp_vals[sp_vals > 0 & !is.na(sp_vals)],
#            source = "SPAM2020", label = label, crop = crop_name),
#     tibble(value = gz_vals[gz_vals > 0 & !is.na(gz_vals)],
#            source = "GAEZ v5",  label = label, crop = crop_name)
#   )
# }

# adm1_pix_whea <- pmap(target_adm1,
#   \(GID_1, label) extract_adm1_pixels(GID_1, label, r_spam_whea, r_gaez_whea, "WHEA")) |>
#   bind_rows()
# adm1_pix_barl <- pmap(target_adm1,
#   \(GID_1, label) extract_adm1_pixels(GID_1, label, r_spam_barl, r_gaez_barl, "BARL")) |>
#   bind_rows()
# adm1_pix_maiz <- pmap(target_adm1,
#   \(GID_1, label) extract_adm1_pixels(GID_1, label, r_spam_maiz, r_gaez_maiz, "MAIZ")) |>
#   bind_rows()

# f_adm1_dist_plot <- function(df, crop_name) {
#   df |>
#     mutate(label = factor(label, levels = target_adm1$label)) |>
#     ggplot(aes(x = value, fill = source, colour = source)) +
#     geom_density(alpha = 0.35, linewidth = 0.8) +
#     scale_x_log10(labels = scales::comma) +
#     scale_fill_manual(values   = c("SPAM2020" = "#2166ac", "GAEZ v5" = "#d73027")) +
#     scale_colour_manual(values = c("SPAM2020" = "#2166ac", "GAEZ v5" = "#d73027")) +
#     facet_wrap(~label, scales = "free", ncol = 2) +
#     labs(title    = sprintf("%s — pixel yield distribution: SPAM2020 vs GAEZ v5", crop_name),
#          subtitle = "Log scale | only pixels > 0 tonnes | each panel = one ADM1 province",
#          x = "Yield (log scale)", y = "Density",
#          fill = NULL, colour = NULL) +
#     theme_bw(base_size = 12) +
#     theme(legend.position = "bottom")
# }

# p_whea_4prov <- f_adm1_dist_plot(adm1_pix_whea, "Wheat (WHEA)")
# p_barl_4prov <- f_adm1_dist_plot(adm1_pix_barl, "Barley (BARL)")
# p_maiz_4prov <- f_adm1_dist_plot(adm1_pix_maiz, "Maize (MAIZ)")

# ggsave(file.path(out_dir, "yield_plot_adm1_dist_WHEA_4provinces.png"),
#        p_whea_4prov, width = 12, height = 8, dpi = 200)
# ggsave(file.path(out_dir, "yield_plot_adm1_dist_BARL_4provinces.png"),
#        p_barl_4prov, width = 12, height = 8, dpi = 200)
# ggsave(file.path(out_dir, "yield_plot_adm1_dist_MAIZ_4provinces.png"),
#        p_maiz_4prov, width = 12, height = 8, dpi = 200)

# print(p_whea_4prov)
# print(p_barl_4prov)
# print(p_maiz_4prov)
# cat("Province distribution plots saved.\n")


# # Same 4-province plots — linear x-axi
# f_adm1_dist_plot_linear <- function(df, crop_name) {
#   df |>
#     mutate(label = factor(label, levels = target_adm1$label)) |>
#     ggplot(aes(x = value, fill = source, colour = source)) +
#     geom_density(alpha = 0.35, linewidth = 0.8) +
#     scale_x_continuous(labels = scales::comma) +
#     scale_fill_manual(values   = c("SPAM2020" = "#2166ac",
#                                     "GAEZ v5"  = "#d73027")) +
#     scale_colour_manual(values = c("SPAM2020" = "#2166ac",
#                                     "GAEZ v5"  = "#d73027")) +
#     facet_wrap(~label, scales = "free", ncol = 2) +
#     labs(
#       title    = sprintf("%s — pixel yield distribution: SPAM2020 vs GAEZ v5", crop_name),
#       subtitle = "Linear scale | only pixels > 0 tonnes | each panel = one ADM1 province",
#       x = "Yield", y = "Density",
#       fill = NULL, colour = NULL
#     ) +
#     theme_bw(base_size = 12) +
#     theme(legend.position = "bottom")
# }

# p_whea_4prov_lin <- f_adm1_dist_plot_linear(adm1_pix_whea, "Wheat (WHEA)")
# p_barl_4prov_lin <- f_adm1_dist_plot_linear(adm1_pix_barl, "Barley (BARL)")
# p_maiz_4prov_lin <- f_adm1_dist_plot_linear(adm1_pix_maiz, "Maize (MAIZ)")

# ggsave(file.path(out_dir, "yield_plot_adm1_dist_WHEA_4provinces_linear.png"),
#        p_whea_4prov_lin, width = 12, height = 8, dpi = 200)
# ggsave(file.path(out_dir, "yield_plot_adm1_dist_BARL_4provinces_linear.png"),
#        p_barl_4prov_lin, width = 12, height = 8, dpi = 200)
# ggsave(file.path(out_dir, "yield_plot_adm1_dist_MAIZ_4provinces_linear.png"),
#        p_maiz_4prov_lin, width = 12, height = 8, dpi = 200)

# print(p_whea_4prov_lin)
# print(p_barl_4prov_lin)
# print(p_maiz_4prov_lin)
# cat("Linear province distribution plots saved.\n")


# summary(dist_adm1$implied_cv)
# hist(dist_adm1$implied_cv, breaks = 50, main = "Debiased pooled ADM1 CV")









# plot addition to "extended data fig 2"       


#ACTUAL FIGURE IS MADE IN extended_data_fig.Rmd (this is a pre-check)



pal_cv <- scico(n = 6, palette = "nuuk", direction = -1)


adm1_crop_count <- pixel_df |>
  group_by(adm1_gid) |>
  summarise(n_crops = n_distinct(crop), .groups = "drop")

adm1_median_cv <- dist_adm1 |>
  dplyr::select(adm1_gid, implied_cv) |>
  rename(median_cv = implied_cv) |>
  left_join(adm1_crop_count, by = "adm1_gid")

# check max median CV
max_median_cv <- max(adm1_median_cv$median_cv, na.rm = TRUE)
cat(sprintf("Max median CV across ADM1 units: %.2f\n", max_median_cv))


# join to polygon
adm1_map_cv <- adm1_poly |>
  left_join(adm1_median_cv, by = c("GID_1" = "adm1_gid"))


# alternative — bin first then use discrete scale
adm1_map_cv_pct <- adm1_map_cv |>
  mutate(
    cv_pct = median_cv * 100,
    cv_bin = cut(cv_pct,
                 breaks = c(0, 10, 20, 30, 40, 50, Inf),
                 labels = c("<10%", "10–20%", "20–30%", "30–40%", "40–50%", ">50%"),
                 include.lowest = TRUE, right = FALSE)
  )

p_adm1_cv_map_v2 <- ggplot(adm1_map_cv_pct) +
  geom_sf(aes(fill = cv_bin), colour = NA) +
  geom_sf(data = adm10_simple_faoadded, fill = NA,
          colour = "grey20", linewidth = 0.2) +
  scale_fill_manual(
    values   = setNames(pal_cv, c("<10%","10–20%","20–30%","30–40%","40–50%",">50%")),
    na.value = "transparent",
    name     = "Yield uncertainty (CV %)",
    drop     = FALSE,
    guide    = guide_legend(
      direction    = "horizontal",
      nrow         = 1,
      keywidth     = unit(1.8, "cm"),
      keyheight    = unit(0.4, "cm"),
      title.position = "top",
      title.hjust    = 0.5
    )
  ) +
  labs(
    title    = "Yield uncertainty per ADM1 — pooled CV across all crops",
    subtitle = "Debiased log-ratio SD (GAEZ v5 vs SPAM2020) | pooled across all available crops per ADM1"
  ) +
  coord_sf(crs = "ESRI:54030") +
  theme_void(base_size = 12) +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold", size = 13),
    plot.subtitle   = element_text(hjust = 0.5, size = 10, colour = "grey40"),
    legend.position = "bottom"
  )

p_adm1_cv_map_v2

ggsave(
  here("Codes", "sensitivity_analysis", "MC_outputs",
       "yield_map_adm1_pooled_cv_allcrops_pct.png"),
  plot  = p_adm1_cv_map_v2,
  width = 16, height = 8, dpi = 300
)



p_adm1_cv_map_v2_clean <- ggplot(adm1_map_cv_pct) +
  geom_sf(aes(fill = cv_bin), colour = NA) +
  geom_sf(data = adm10_simple_faoadded, fill = NA,
          colour = "grey20", linewidth = 0.2) +
  scale_fill_manual(
    values   = setNames(pal_cv, c("<10%","10–20%","20–30%","30–40%","40–50%",">50%")),
    na.value = "transparent",
    drop     = FALSE
  ) +
  coord_sf(crs = "ESRI:54030") +
  theme_void() +
  theme(legend.position = "none")

p_adm1_cv_map_v2_clean

ggsave(
  here("Codes", "sensitivity_analysis", "MC_outputs",
       "yield_map_adm1_pooled_cv_allcrops_pct_clean.png"),
  plot   = p_adm1_cv_map_v2_clean,
  width  = 16, height = 8, dpi = 300,
  bg     = "transparent"
)
