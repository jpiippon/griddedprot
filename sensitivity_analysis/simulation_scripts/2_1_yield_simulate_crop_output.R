# author: Reeti Nykänen
# 2026

#same as old crop sim but with yield-based CV instead of production-based CV

# Pre-simulate SPAM crop protein and kcal outputs with uncertainty.
# Loads deterministic intermediates directly from 6_0 and 6.1 (summed tifs).

# uses cv estimation from SPAM prod vs GAEZ V5 yield


# some places still refer to median cv or production etc. but everything should be correct. (old version did not use yields)

terraOptions(tempdir = here("Data", "Terra_temp"))
out_dir  <- here("Codes", "sensitivity_analysis", "MC_outputs_Rnew")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


cv_dir <- here("Codes", "sensitivity_analysis", "MC_outputs")

# 1) Load intermediates from main analysis (6_0 and 6.1)
r_prot_base <- rast(here("Data", "Intermediate_input",
                          "protein_production_27crops_sum_mt_perpix_Rnew.tif"))
r_kcal_base <- rast(here("Data", "Intermediate_input",
                          "kcal_production_of27crops_sum_MMkcal_perpix_Rnew.tif"))

baseline_prot_mmt  <- global(r_prot_base,       "sum", na.rm = TRUE)[[1]] / 1e6
baseline_kcal_tril <- global(r_kcal_base * 1e6, "sum", na.rm = TRUE)[[1]] / 1e12
cat(sprintf("Baseline crop protein: %.1f MMT  (paper: ~375 MMT)\n",    baseline_prot_mmt))
cat(sprintf("Baseline crop kcal:    %.0f trillion  (paper: ~10 466 trillion)\n", baseline_kcal_tril))

prot_base_vals <- values(r_prot_base, na.rm = FALSE)[, 1]
kcal_base_vals <- values(r_kcal_base, na.rm = FALSE)[, 1]
n_pixels       <- length(prot_base_vals)


# 2) Country/adm1 raster + pixel index
template_rast_5arcmin <- rast(nrows = 2160, ncols = 4320, crs = "EPSG:4326")

adm10_simple_faoadded <-
  here("Data", "Intermediate_input", "adm10_simple_faoadded.gpkg") |>
  st_read(quiet = TRUE)

cntry_raster <- rasterize(vect(adm10_simple_faoadded),
                           template_rast_5arcmin, field = "FAO_ID")
cntry_vals      <- values(cntry_raster, na.rm = FALSE)[, 1]
unique_fao_ids  <- sort(unique(cntry_vals[!is.na(cntry_vals)]))

if (!exists("adm1_sf")) {
  adm1_sf <- st_read(here("Data","Input","Polygons","gadm_410-levels.gpkg"),
                     layer = "ADM_1", quiet = TRUE) |>
    mutate(adm1_id = as.integer(factor(GID_1)))
}
if (!exists("r_adm1")) {
  r_adm1 <- rasterize(vect(adm1_sf), template_rast_5arcmin, field = "adm1_id")
}

adm1_lookup <- adm1_sf |> st_drop_geometry() |>
  dplyr::select(GID_1, GID_0, adm1_id) |> distinct() 
adm1_vals      <- values(r_adm1, na.rm = FALSE)[, 1]
unique_adm1    <- sort(unique(adm1_vals[!is.na(adm1_vals)]))
adm1_pixel_idx <- lapply(unique_adm1, \(id) which(adm1_vals == id))
names(adm1_pixel_idx) <- as.character(unique_adm1)
cat(sprintf("Unique ADM1 units in raster: %d\n", length(unique_adm1)))

# fao_id → pixel positions
fao_pixel_idx <- lapply(unique_fao_ids, \(id) which(cntry_vals == id))
names(fao_pixel_idx) <- as.character(unique_fao_ids)
cat(sprintf("Unique FAO_IDs in raster: %d\n", length(unique_fao_ids)))

# 3) Build CV lookup: one cv_final per FAO_ID
#    Hierarchy: ADM1 median (≥10? units) → national → continental/crop → continental/general
country_lookup <- adm10_simple_faoadded |>
  st_drop_geometry() |>
  dplyr::select(FAO_ID, ADMIN, REGION_UN) |>
  distinct()

# yield based cv instead of production based cv
cv_adm1      <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_adm1.csv"),      show_col_types = FALSE)
cv_national  <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_national.csv"),  show_col_types = FALSE)
cv_cont_crop <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_continental_bycrop.csv"), show_col_types = FALSE)
cv_cont_gen  <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_continental_general.csv"), show_col_types = FALSE)


cv_gen_global <- cv_cont_gen |> filter(continent == "GLOBAL") |> pull(implied_cv)
cv_gen_lookup  <- cv_cont_gen |> filter(continent != "GLOBAL") |>
  dplyr::select(continent, cv_cont_gen = implied_cv)

#gid0_to_fao block + cv_adm1_country
gid0_to_fao <- adm10_simple_faoadded |>
  st_drop_geometry() |>
  dplyr::select(FAO_ID, ISO3 = ISO_A3_EH) |>
  distinct() |>
  group_by(ISO3) |>
  slice_head(n = 1) |>
  ungroup()

cv_adm1_country <- cv_adm1 |>
  filter(!is.na(implied_cv), n_pixels >= 10) |>
  group_by(adm1_country_gid, continent) |>
  summarise(cv_adm1_median = median(implied_cv, na.rm = TRUE),
            n_adm1_units   = n_distinct(adm1_gid),
            .groups = "drop") |>
  left_join(gid0_to_fao, by = c("adm1_country_gid" = "ISO3"))
# now has FAO_ID column → join by fao_id downstream

# National: median across all crops per country
cv_national_country <- cv_national |>
  filter(!is.na(implied_cv)) |>
  group_by(fao_id, country, continent) |>
  summarise(cv_national = median(implied_cv, na.rm = TRUE), .groups = "drop")

# Continental: median across all crops per continent
cv_cont_crop_summary <- cv_cont_crop |>
  filter(!is.na(implied_cv)) |>
  group_by(continent) |>
  summarise(cv_cont_crop = median(implied_cv, na.rm = TRUE), .groups = "drop")

# Combine into one row per country
cv_country <- cv_national_country |>
  left_join(cv_adm1_country |>
              dplyr::select(FAO_ID, cv_adm1_median, n_adm1_units) |>
              rename(fao_id = FAO_ID),
            by = "fao_id") |>
  left_join(cv_cont_crop_summary, by = "continent") |>
  left_join(cv_gen_lookup,        by = "continent") |>
  mutate(
    cv_raw = case_when(
      !is.na(cv_adm1_median) & n_adm1_units >= 3 ~ cv_adm1_median,
      !is.na(cv_national)                         ~ cv_national,
      !is.na(cv_cont_crop)                        ~ cv_cont_crop,
      !is.na(cv_cont_gen)                         ~ cv_cont_gen,
      .default = cv_gen_global
    ),
    cv_source = case_when(
      !is.na(cv_adm1_median) & n_adm1_units >= 3 ~ "adm1_median",
      !is.na(cv_national)                         ~ "national",
      !is.na(cv_cont_crop)                        ~ "continental_bycrop",
      !is.na(cv_cont_gen)                         ~ "continental_general",
      .default = "global_fallback"
    ),
    cv_final = cv_raw
  )

cv_country <- cv_country |>
  group_by(fao_id) |>
  arrange(factor(cv_source, levels = c("adm1_median","national",
                                        "continental_bycrop",
                                        "continental_general",
                                        "global_fallback"))) |>
  slice_head(n = 1) |>
  ungroup()

global_median_cv <- median(cv_country$cv_final, na.rm = TRUE)

cv_adm1_final <- cv_adm1 |>
  filter(!is.na(implied_cv), n_pixels >= 10) |>
  left_join(gid0_to_fao, by = c("adm1_country_gid" = "ISO3")) |>
  left_join(cv_country |> dplyr::select(fao_id, cv_country = cv_final),
            by = c("FAO_ID" = "fao_id")) |>
  mutate(cv_final_adm1 = coalesce(implied_cv, cv_country, global_median_cv))         


# named vector: adm1_id → cv_final_adm1
adm1_cv_named <- cv_adm1_final |>
  filter(!is.na(adm1_id)) |>
  dplyr::select(adm1_id, cv_final_adm1) |>
  distinct() |>
  { \(d) setNames(d$cv_final_adm1, as.character(d$adm1_id)) }()

cat(sprintf("ADM1 units with CV: %d / %d\n",
            length(adm1_cv_named), length(unique_adm1)))

cat("CV source breakdown:\n")
cv_country |> dplyr::count(cv_source) |> print()
cat(sprintf("cv_raw  range: %.3f – %.3f (median %.3f)\n",
            min(cv_country$cv_raw,   na.rm = TRUE),
            max(cv_country$cv_raw,   na.rm = TRUE),
            median(cv_country$cv_raw, na.rm = TRUE)))

write_csv(cv_country |> dplyr::select(fao_id, country, continent,
                                       cv_final, cv_source, cv_raw),
          file.path(out_dir, "yield_crop_sim_cv_country.csv"))

# Build named vector fao_id → cv_final for fast vectorised noise assignment
fao_continent_lookup <- country_lookup |>
  dplyr::select(FAO_ID, REGION_UN) |>
  left_join(cv_gen_lookup |> rename(REGION_UN = continent), by = "REGION_UN")

# ensure one row per fao_id before building cv_named?
cv_vec <- cv_country |>
  dplyr::select(fao_id, cv_final) |>
  filter(!is.na(fao_id)) |>
  distinct()

# Fill FAO_IDs in raster not in cv_country with continental general fallback
missing_ids <- setdiff(unique_fao_ids, cv_vec$fao_id)
# missing countries get global MEDIAN cv ?
# these are absent from SPAM entirely so assume average uncertainty?

if (length(missing_ids) > 0) {
  fallback <- tibble(
    fao_id   = missing_ids,
    cv_final = global_median_cv
  )
  cv_vec <- bind_rows(cv_vec, fallback)
}

# Named vector for instant lookup: names = FAO_ID as character
cv_named <- setNames(cv_vec$cv_final, as.character(cv_vec$fao_id))
cv_named[is.na(cv_named)] <- cv_gen_global



# 4) Simulation: one draw per ADM1 per iteration, country fallback
n_sim <- 1000
cat(sprintf("\n=== RUNNING SIMULATION (n = %d) ===\n", n_sim))

sim_totals <- tibble(iter = integer(n_sim),
                     prot_total_mmt  = numeric(n_sim),
                     kcal_total_tril = numeric(n_sim))

pix_prot_sum  <- rep(0, n_pixels); pix_prot_sum2 <- rep(0, n_pixels)
pix_kcal_sum  <- rep(0, n_pixels); pix_kcal_sum2 <- rep(0, n_pixels)

# set.seed(42)

for (i in seq_len(n_sim)) {
  if (i %% 100 == 0 || i == 1) cat("  iter", i, "\n")

  # Draw one noise scalar per ADM1 unit
  cv_adm1_iter <- adm1_cv_named[as.character(unique_adm1)]
  cv_adm1_iter[is.na(cv_adm1_iter)] <- global_median_cv

  adm1_noise <- exp(rnorm(n    = length(unique_adm1),
                           mean = -cv_adm1_iter^2 / 2,
                           sd   = cv_adm1_iter))

  noise_vec <- rep(NA_real_, n_pixels)
  for (k in seq_along(unique_adm1)) {
    noise_vec[adm1_pixel_idx[[k]]] <- adm1_noise[k]
  }

  # Fallback: land pixels with no ADM1 match → one draw per country
  missing_pix <- which(!is.na(cntry_vals) & is.na(noise_vec))
  if (length(missing_pix) > 0) {
    missing_fids <- unique(cntry_vals[missing_pix])
    cv_missing   <- cv_named[as.character(missing_fids)]
    cv_missing[is.na(cv_missing)] <- global_median_cv
    country_fill <- setNames(
      exp(rnorm(n    = length(missing_fids),
                mean = -cv_missing^2 / 2,
                sd   = cv_missing)),
      as.character(missing_fids)
    )
    noise_vec[missing_pix] <- country_fill[as.character(cntry_vals[missing_pix])]
  }

  prot_noisy <- prot_base_vals * noise_vec; prot_noisy[is.na(prot_noisy)] <- 0
  kcal_noisy <- kcal_base_vals * noise_vec; kcal_noisy[is.na(kcal_noisy)] <- 0

  sim_totals[i, ] <- list(
    iter            = i,
    prot_total_mmt  = sum(prot_noisy) / 1e6,
    kcal_total_tril = sum(kcal_noisy) * 1e6 / 1e12
  )

  pix_prot_sum  <- pix_prot_sum  + prot_noisy
  pix_prot_sum2 <- pix_prot_sum2 + prot_noisy^2
  pix_kcal_sum  <- pix_kcal_sum  + kcal_noisy
  pix_kcal_sum2 <- pix_kcal_sum2 + kcal_noisy^2
}
cat(" done \n")


# 5) Per-pixel CV rasters
pix_prot_mean <- pix_prot_sum / n_sim
pix_prot_sd   <- sqrt(pmax((pix_prot_sum2 / n_sim) - pix_prot_mean^2, 0))
pix_prot_cv   <- ifelse(pix_prot_mean > 0, pix_prot_sd / pix_prot_mean, NA)

pix_kcal_mean <- pix_kcal_sum / n_sim
pix_kcal_sd   <- sqrt(pmax((pix_kcal_sum2 / n_sim) - pix_kcal_mean^2, 0))
pix_kcal_cv   <- ifelse(pix_kcal_mean > 0, pix_kcal_sd / pix_kcal_mean, NA)

make_rast <- function(vals, name) {
  r <- template_rast_5arcmin; r[] <- vals; names(r) <- name; r
}
r_prot_sim_mean <- make_rast(pix_prot_mean, "crop_prot_sim_mean_mt_perpix")
r_prot_sim_sd   <- make_rast(pix_prot_sd,   "crop_prot_sim_sd_mt_perpix")
r_prot_sim_cv   <- make_rast(pix_prot_cv,   "crop_prot_sim_cv_perpix")
r_kcal_sim_mean <- make_rast(pix_kcal_mean, "crop_kcal_sim_mean_MM_perpix")
r_kcal_sim_cv   <- make_rast(pix_kcal_cv,   "crop_kcal_sim_cv_perpix")


# 6) Summary
sim_mmt_mean  <- mean(sim_totals$prot_total_mmt)
sim_mmt_sd    <- sd(sim_totals$prot_total_mmt)
sim_kcal_mean <- mean(sim_totals$kcal_total_tril)
sim_kcal_sd   <- sd(sim_totals$kcal_total_tril)


cat(sprintf("  n_sim=%d | one draw per ADM1 (country fallback)\n", n_sim))
cat(sprintf("  PROTEIN\n    Baseline:  %.1f MMT\n", baseline_prot_mmt))
cat(sprintf("    Sim mean:  %.1f MMT  (bias ratio: %.4f)\n", sim_mmt_mean, sim_mmt_mean / baseline_prot_mmt))
cat(sprintf("    SD:        %.2f MMT\n    90%% CI:  %.1f – %.1f MMT\n    Global CV: %.1f%%\n",
            sim_mmt_sd,
            quantile(sim_totals$prot_total_mmt, 0.05),
            quantile(sim_totals$prot_total_mmt, 0.95),
            100 * sim_mmt_sd / sim_mmt_mean))
cat(sprintf("  KCAL\n    Baseline:  %.0f trillion\n", baseline_kcal_tril))
cat(sprintf("    Sim mean:  %.0f trillion  (bias ratio: %.4f)\n", sim_kcal_mean, sim_kcal_mean / baseline_kcal_tril))
cat(sprintf("    SD:        %.2f trillion\n    90%% CI:  %.0f – %.0f trillion\n    Global CV: %.1f%%\n",
            sim_kcal_sd,
            quantile(sim_totals$kcal_total_tril, 0.05),
            quantile(sim_totals$kcal_total_tril, 0.95),
            100 * sim_kcal_sd / sim_kcal_mean))


#save
writeRaster(r_prot_sim_mean, file.path(out_dir, "yield_crop_prot_sim_mean_mt_perpix.tif"), overwrite = TRUE)
writeRaster(r_prot_sim_sd,   file.path(out_dir, "yield_crop_prot_sim_sd_mt_perpix.tif"),   overwrite = TRUE)
writeRaster(r_prot_sim_cv,   file.path(out_dir, "yield_crop_prot_sim_cv_perpix.tif"),      overwrite = TRUE)
writeRaster(r_kcal_sim_mean, file.path(out_dir, "yield_crop_kcal_sim_mean_MM_perpix.tif"), overwrite = TRUE)
writeRaster(r_kcal_sim_cv,   file.path(out_dir, "yield_crop_kcal_sim_cv_perpix.tif"),      overwrite = TRUE)
write_csv(sim_totals, file.path(out_dir, "yield_crop_sim_global_totals.csv"))




# extra checks

cv_vals <- values(r_prot_sim_cv, na.rm = TRUE)

# how many pixels above 2?
cat(sprintf("Pixels with CV > 2:  %d  (%.1f%% of land pixels)\n",
    sum(cv_vals > 2), 100 * mean(cv_vals > 2)))
cat(sprintf("Max CV:  %.2f\n", max(cv_vals)))
cat(sprintf("Pixels with CV > 1:  %d  (%.1f%%)\n",
    sum(cv_vals > 1), 100 * mean(cv_vals > 1)))

# histogram of full distribution
tibble(cv = cv_vals) |>
  ggplot(aes(x = cv)) +
  geom_histogram(bins = 100, fill = "#2166ac", colour = "white", alpha = 0.85) +
  geom_vline(xintercept = 2, colour = "red", linetype = "dashed", linewidth = 0.8) +
  scale_x_continuous(limits = c(0, NA)) +
  labs(title = "Distribution of per-pixel crop protein CV",
       subtitle = "Red dashed line = map scale cutoff (CV = 2)",
       x = "CV", y = "Pixels") +
  theme_bw()


# For the record, print summary stats for the simulation global totals

cat("\n=================================================================\n")
cat("  CROP OUTPUT SIMULATION — SUMMARY\n")
cat("=================================================================\n")
cat(sprintf("  n_sim=%d | one draw per ADM1 (country fallback)\n", n_sim))
cat("-----------------------------------------------------------------\n")
cat(sprintf("  PROTEIN\n    Baseline:  %.1f MMT\n", baseline_prot_mmt))
cat(sprintf("    Sim mean:  %.1f MMT  (bias ratio: %.4f)\n", sim_mmt_mean, sim_mmt_mean / baseline_prot_mmt))
cat(sprintf("    SD:        %.2f MMT\n    90%% CI:  %.1f – %.1f MMT\n    Global CV: %.1f%%\n",
            sim_mmt_sd,
            quantile(sim_totals$prot_total_mmt, 0.05),
            quantile(sim_totals$prot_total_mmt, 0.95),
            100 * sim_mmt_sd / sim_mmt_mean))
cat("-----------------------------------------------------------------\n")
cat(sprintf("  KCAL\n    Baseline:  %.0f trillion\n", baseline_kcal_tril))
cat(sprintf("    Sim mean:  %.0f trillion  (bias ratio: %.4f)\n", sim_kcal_mean, sim_kcal_mean / baseline_kcal_tril))
cat(sprintf("    SD:        %.2f trillion\n    90%% CI:  %.0f – %.0f trillion\n    Global CV: %.1f%%\n",
            sim_kcal_sd,
            quantile(sim_totals$kcal_total_tril, 0.05),
            quantile(sim_totals$kcal_total_tril, 0.95),
            100 * sim_kcal_sd / sim_kcal_mean))
cat("=================================================================\n\n")




# =================================================================
#   CROP OUTPUT SIMULATION — SUMMARY
# =================================================================
#   n_sim=1000 | one draw per ADM1 (country fallback)
# -----------------------------------------------------------------
#   PROTEIN
#     Baseline:  317.0 MMT
#     Sim mean:  315.4 MMT  (bias ratio: 0.9949)
#     SD:        30.54 MMT
#     90% CI:  276.2 – 365.9 MMT
# -----------------------------------------------------------------
#   KCAL
#     Baseline:  10482 trillion
#     Sim mean:  10444 trillion  (bias ratio: 0.9964)
#     SD:        1071.38 trillion
#     90% CI:  9182 – 12235 trillion
# =================================================================