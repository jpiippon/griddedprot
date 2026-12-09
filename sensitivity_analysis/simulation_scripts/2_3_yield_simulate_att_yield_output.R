#author: Reeti Nykänen
# 2026

# pre-simulate the attainable yield outputs

# apply uncertainty to the already made prot/kcal rasters

# those rasters are made in scripts 8.1-8.4, (the v5 versions)  (also now in get_intermediate script!)
# pre-simulate the attainable yield outputs
# use same uncertainty as spam simulation (see crop simulation code and gaez spam comparison code)

# agb related rasters get their own cv (national/continental) built in agb sim code

# some places still refer to median cv or production etc. but everything should be correct. (old version did not use yields)


terraOptions(tempdir = here("Data", "Terra_temp"))
out_dir  <- here("Codes", "sensitivity_analysis", "MC_outputs")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
cv_dir <- here("Codes", "sensitivity_analysis", "MC_outputs")


n_sim <- 1000 

# v5 attainable yield rasters (the ones needed in script 11)
rasters_to_sim_agb <- list(
  v5_agb_prot_existing_plus_new_kg_ha = rast(here("Data","Intermediate_input",
    "r_v5_agb_prot_existing_plus_new_areas_kg_ha.tif")),
  v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas = rast(here("Data","Intermediate_input",
    "r_v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas.tif"))
)

rasters_to_sim_crop <- list(
  v5_crop_prot_existing_plus_new_kg_ha = rast(here("Data","Intermediate_input",
    "r_v5_crop_prot_existing_plus_new_areas_kg_ha_Rnew.tif")),
  v5_crop_kcal_existing_plus_new_MM_ha = rast(here("Data","Intermediate_input",
    "r_v5_crop_kcal_existing_plus_new_areas_MM_ha_Rnew.tif"))
)



#ADM1/country raster and CV lookup
template_rast_5arcmin <- rast(nrows = 2160, ncols = 4320, crs = "EPSG:4326")
adm10_simple_faoadded <- here("Data", "Intermediate_input", "adm10_simple_faoadded.gpkg") |> st_read(quiet = TRUE)
cntry_raster <- rasterize(vect(adm10_simple_faoadded), template_rast_5arcmin, field = "FAO_ID")
cntry_vals   <- values(cntry_raster, na.rm = FALSE)[, 1]
unique_fao_ids <- sort(unique(cntry_vals[!is.na(cntry_vals)]))

if (!exists("adm1_sf")) {
  adm1_sf <- st_read(here("Data","Input","Polygons","gadm_410-levels.gpkg"),
                     layer = "ADM_1", quiet = TRUE) |>
    mutate(adm1_id = as.integer(factor(GID_1)))
}
if (!exists("r_adm1")) {
  r_adm1 <- rasterize(vect(adm1_sf), template_rast_5arcmin, field = "adm1_id")
}
adm1_lookup <- adm1_sf |> st_drop_geometry() |> dplyr::select(GID_1, GID_0, adm1_id) |> distinct()
adm1_vals      <- values(r_adm1, na.rm = FALSE)[, 1]
unique_adm1    <- sort(unique(adm1_vals[!is.na(adm1_vals)]))
adm1_pixel_idx <- lapply(unique_adm1, \(id) which(adm1_vals == id))
names(adm1_pixel_idx) <- as.character(unique_adm1)

# CV lookup tables
cv_adm1      <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_adm1.csv"),      show_col_types = FALSE)
cv_national  <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_national.csv"),  show_col_types = FALSE)
cv_cont_crop <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_continental_bycrop.csv"), show_col_types = FALSE)
cv_cont_gen  <- read_csv(file.path(cv_dir, "yield_gaez_spam_dist_continental_general.csv"), show_col_types = FALSE)

country_lookup <- adm10_simple_faoadded |>
  st_drop_geometry() |>
  dplyr::select(FAO_ID, ADMIN, REGION_UN) |>
  group_by(FAO_ID) |>
  slice_head(n = 1) |>
  ungroup()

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

cv_national_country <- cv_national |>
  filter(!is.na(implied_cv)) |>
  group_by(fao_id, country, continent) |>
  summarise(cv_national = median(implied_cv, na.rm = TRUE), .groups = "drop")

cv_cont_crop_summary <- cv_cont_crop |>
  filter(!is.na(implied_cv)) |>
  group_by(continent) |>
  summarise(cv_cont_crop = median(implied_cv, na.rm = TRUE), .groups = "drop")

cv_gen_lookup  <- cv_cont_gen |> filter(continent != "GLOBAL") |>
  dplyr::select(continent, cv_cont_gen = implied_cv)
cv_gen_global <- cv_cont_gen |> filter(continent == "GLOBAL") |> pull(implied_cv)

cv_country <- cv_national_country |>
  left_join(cv_adm1_country |> dplyr::select(FAO_ID, cv_adm1_median, n_adm1_units) |> rename(fao_id = FAO_ID),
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
  ) |>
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

adm1_cv_named <- cv_adm1_final |>
  filter(!is.na(adm1_id)) |>
  dplyr::select(adm1_id, cv_final_adm1) |>
  distinct() |>
  { \(d) setNames(d$cv_final_adm1, as.character(d$adm1_id)) }()

cv_vec <- cv_country |>
  dplyr::select(fao_id, cv_final) |>
  filter(!is.na(fao_id)) |>
  distinct()
missing_ids <- setdiff(unique_fao_ids, cv_vec$fao_id)
if (length(missing_ids) > 0) {
  fallback <- tibble(
    fao_id   = missing_ids,
    cv_final = global_median_cv
  )
  cv_vec <- bind_rows(cv_vec, fallback)
}
cv_named <- setNames(cv_vec$cv_final, as.character(cv_vec$fao_id))
cv_named[is.na(cv_named)] <- cv_gen_global








# load AGB-specific CV lookup tables (built in simulate_agb_outputs.R)
agb_dir_cv <- here("Codes", "sensitivity_analysis", "agb_sim_results")
agb_cv_national    <- read_csv(file.path(agb_dir_cv, "agb_cv_national.csv"),
                                show_col_types = FALSE)
agb_cv_continental <- read_csv(file.path(agb_dir_cv, "agb_cv_continental.csv"),
                                show_col_types = FALSE)
agb_cv_global_fallback <- read_csv(file.path(agb_dir_cv, "agb_cv_global_fallback.csv"),
                                    show_col_types = FALSE)$agb_cv_global

# Build country-level AGB CV named vector (national → continental → global fallback)
agb_cv_continental_lookup <- setNames(
  agb_cv_continental$agb_cv_continental,
  agb_cv_continental$continent
)

agb_cv_country_df <- tibble(fao_id = unique_fao_ids) |>
  left_join(country_lookup |> rename(fao_id = FAO_ID), by = "fao_id") |>
  left_join(agb_cv_national |> dplyr::select(fao_id, agb_cv_national),
            by = "fao_id") |>
  mutate(
    agb_cv_final = case_when(
      !is.na(agb_cv_national) ~ agb_cv_national,
      !is.na(REGION_UN) & !is.na(agb_cv_continental_lookup[REGION_UN]) ~
        agb_cv_continental_lookup[REGION_UN],
      .default = agb_cv_global_fallback
    ),
    agb_cv_source = case_when(
      !is.na(agb_cv_national) ~ "national",
      !is.na(REGION_UN) & !is.na(agb_cv_continental_lookup[REGION_UN]) ~ "continental",
      .default = "global_fallback"
    )
  ) |>
  group_by(fao_id) |>
  slice_head(n = 1) |>
  ungroup()    

agb_cv_named_country <- setNames(
  agb_cv_country_df$agb_cv_final,
  as.character(agb_cv_country_df$fao_id)
)

cat("AGB CV source breakdown:\n")
agb_cv_country_df |> dplyr::count(agb_cv_source) |> print()
cat(sprintf("AGB CV range: %.3f – %.3f  median: %.3f\n",
    min(agb_cv_named_country), max(agb_cv_named_country),
    median(agb_cv_named_country)))





#Simulation functions
simulate_raster <- function(r, n_sim = n_sim, name = "output") {
  vals <- values(r, na.rm = FALSE)[, 1]
  n_pixels <- length(vals)
  sim_sum <- rep(0, n_pixels)
  sim_sum2 <- rep(0, n_pixels)
  global_sum <- numeric(n_sim)
  # set.seed(42)
  for (i in seq_len(n_sim)) {
    # Draw one noise scalar per ADM1 unit
    cv_adm1_iter <- adm1_cv_named[as.character(unique_adm1)]
    cv_adm1_iter[is.na(cv_adm1_iter)] <- global_median_cv
    adm1_noise <- exp(rnorm(n = length(unique_adm1),
                            mean = -cv_adm1_iter^2 / 2,
                            sd   = cv_adm1_iter))
    adm1_noise_full <- setNames(adm1_noise, as.character(unique_adm1))
    noise_vec <- adm1_noise_full[as.character(adm1_vals)]
    noise_vec[is.na(adm1_vals)] <- NA
    # Fallback: land pixels with no ADM1 match → one draw per country
    missing_pix <- which(!is.na(cntry_vals) & is.na(noise_vec))
    if (length(missing_pix) > 0) {
      missing_fids <- unique(cntry_vals[missing_pix])
      cv_missing   <- cv_named[as.character(missing_fids)]
      cv_missing[is.na(cv_missing)] <- global_median_cv
      country_fill <- setNames(
        exp(rnorm(n = length(missing_fids),
                  mean = -cv_missing^2 / 2,
                  sd   = cv_missing)),
        as.character(missing_fids)
      )
      noise_vec[missing_pix] <- country_fill[as.character(cntry_vals[missing_pix])]
    }
    noisy <- vals * noise_vec
    noisy[is.na(vals)] <- NA       # keep ocean/non-land as NA
    # do NOT zero out remaining NAs — let them stay NA for correct global_sum
    noisy_for_sum <- noisy; noisy_for_sum[is.na(noisy_for_sum)] <- 0
    sim_sum  <- sim_sum  + noisy_for_sum
    sim_sum2 <- sim_sum2 + noisy_for_sum^2
    global_sum[i] <- sum(noisy_for_sum, na.rm = TRUE)
  }
  mean_vals <- sim_sum / n_sim
  sd_vals   <- sqrt(pmax((sim_sum2 / n_sim) - mean_vals^2, 0))
  cv_vals   <- ifelse(mean_vals > 0, sd_vals / mean_vals, NA)
  list(
    mean = mean_vals,
    sd   = sd_vals,
    cv   = cv_vals,
    template = r,
    global_sum = global_sum
  ) 
}

# AGB-specific simulation function — uses country-level AGB CV instead of crop yield CV
simulate_raster_agb <- function(r, n_sim = n_sim, name = "output") {
  vals     <- values(r, na.rm = FALSE)[, 1]
  n_pixels <- length(vals)
  sim_sum  <- rep(0, n_pixels)
  sim_sum2 <- rep(0, n_pixels)
  global_sum <- numeric(n_sim)

  for (i in seq_len(n_sim)) {
    # draw one noise scalar per country using AGB CV
    cv_country_iter <- agb_cv_named_country[as.character(unique_fao_ids)]
    cv_country_iter[is.na(cv_country_iter)] <- agb_cv_global_fallback

    country_noise <- exp(rnorm(
      n    = length(unique_fao_ids),
      mean = -cv_country_iter^2 / 2,
      sd   = cv_country_iter
    ))
    country_noise_full <- setNames(country_noise, as.character(unique_fao_ids))

    # expand to pixel vector
    noise_vec <- country_noise_full[as.character(cntry_vals)]
    noise_vec[is.na(cntry_vals)] <- NA

    noisy <- vals * noise_vec
    noisy[is.na(vals)] <- NA
    noisy_for_sum <- noisy
    noisy_for_sum[is.na(noisy_for_sum)] <- 0

    sim_sum  <- sim_sum  + noisy_for_sum
    sim_sum2 <- sim_sum2 + noisy_for_sum^2
    global_sum[i] <- sum(noisy_for_sum, na.rm = TRUE)
  }

  mean_vals <- sim_sum / n_sim
  sd_vals   <- sqrt(pmax((sim_sum2 / n_sim) - mean_vals^2, 0))
  cv_vals   <- ifelse(mean_vals > 0, sd_vals / mean_vals, NA)

  list(
    mean       = mean_vals,
    sd         = sd_vals,
    cv         = cv_vals,
    template   = r,
    global_sum = global_sum
  )
}




# Run simulation for each raster and save outputs
# ---- Loop 1: CROP rasters, use GAEZ vs SPAM crop yield CV ----
cat("\n=== simulating CROP attainable yield rasters (GAEZ vs SPAM CV) ===\n")
for (nm in names(rasters_to_sim_crop)) {
  cat("Simulating:", nm, "\n")
  r   <- rasters_to_sim_crop[[nm]]
  sim <- simulate_raster(r, n_sim = n_sim, name = nm)  # ← original function

  r_mean <- sim$template; values(r_mean) <- sim$mean; names(r_mean) <- paste0(nm, "_sim_mean")
  r_sd   <- sim$template; values(r_sd)   <- sim$sd;   names(r_sd)   <- paste0(nm, "_sim_sd")
  r_cv   <- sim$template; values(r_cv)   <- sim$cv;   names(r_cv)   <- paste0(nm, "_sim_cv")

  writeRaster(r_mean, file.path(out_dir, paste0(nm, "_sim_mean_yield.tif")), overwrite = TRUE)
  writeRaster(r_sd,   file.path(out_dir, paste0(nm, "_sim_sd_yield.tif")),   overwrite = TRUE)
  writeRaster(r_cv,   file.path(out_dir, paste0(nm, "_sim_cv_yield.tif")),   overwrite = TRUE)
  write_csv(
    tibble(iter = seq_len(n_sim), global_sum = sim$global_sum),
    file.path(out_dir, paste0(nm, "_sim_global_sums_yield.csv"))
  )

  baseline_sum <- sum(values(r, na.rm = TRUE), na.rm = TRUE)
  sim_mean_sum <- sum(sim$mean, na.rm = TRUE)
cat(sprintf("  Baseline: %.2f | Sim mean: %.2f | bias ratio: %.4f\n",
    baseline_sum, sim_mean_sum, sim_mean_sum / baseline_sum))
}

# ---- Loop 2: AGB rasters, use AGB-specific national/continental CV ----
cat("\n=== simulating AGB based rasters (AGB national CV) ===\n")
for (nm in names(rasters_to_sim_agb)) {
  cat("Simulating:", nm, "\n")
  r   <- rasters_to_sim_agb[[nm]]
  sim <- simulate_raster_agb(r, n_sim = n_sim, name = nm)  # ← AGB function

  r_mean <- sim$template; values(r_mean) <- sim$mean; names(r_mean) <- paste0(nm, "_sim_mean")
  r_sd   <- sim$template; values(r_sd)   <- sim$sd;   names(r_sd)   <- paste0(nm, "_sim_sd")
  r_cv   <- sim$template; values(r_cv)   <- sim$cv;   names(r_cv)   <- paste0(nm, "_sim_cv")

  writeRaster(r_mean, file.path(out_dir, paste0(nm, "_sim_mean_yield.tif")), overwrite = TRUE)
  writeRaster(r_sd,   file.path(out_dir, paste0(nm, "_sim_sd_yield.tif")),   overwrite = TRUE)
  writeRaster(r_cv,   file.path(out_dir, paste0(nm, "_sim_cv_yield.tif")),   overwrite = TRUE)
  write_csv(
    tibble(iter = seq_len(n_sim), global_sum = sim$global_sum),
    file.path(out_dir, paste0(nm, "_sim_global_sums_yield.csv"))
  )

  baseline_sum <- sum(values(r, na.rm = TRUE), na.rm = TRUE)
  sim_mean_sum <- sum(sim$mean, na.rm = TRUE)
cat(sprintf("  Baseline: %.2f | Sim mean: %.2f | bias ratio: %.4f\n",
    baseline_sum, sim_mean_sum, sim_mean_sum / baseline_sum))
}
 