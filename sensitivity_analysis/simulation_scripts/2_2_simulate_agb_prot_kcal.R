#author: Reeti Nykänen
# 2026

# Pre-simulate grazing protein and kcal with AGB uncertainty.
# Replicates scripts 5.0 and 5.1 exactly for the deterministic baseline,
# then applies per-pixel AGB CV uncertainty across n_sim iterations.
#
# fcr gets uncertainty (cv = 0.25) applied at the country level)


terraOptions(tempdir = here("Data", "Terra_temp"))
out_dir <- here("Codes", "sensitivity_analysis", "agb_sim_results")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# load data
# ---- AGB raster , same file used in 5.0 ---------------------------------
# Script 5.0 loads: r_agb_2020_in_hyde_gl_kg_ha
# This is AGB in HYDE grazing land areas, units: kg DM / ha
r_agb <-
  here("Data", "Input", "AGB", "5arcmin", "Simulated",
       "AGB2020_withIGPB6to10or16_in_hydeareas_kg_ha_5arcmin.tif") %>% 
  rast()
cat(sprintf("AGB raster: %s\n", sources(r_agb)))
cat(sprintf("  range: %.1f – %.1f kg DM/ha\n",
            minmax(r_agb)[1], minmax(r_agb)[2]))

# ---- AGB CV raster, from 3_AGB_simulation ------------------------------
# Script 3 saves the per-pixel CV of AGB estimates
r_agb_cv <- rast(here(
  "Data", "Input", "AGB", "5arcmin", "Simulated",
  "simulation_results_where_igbp6to10or16gl_every_year_2001_2020_5arcmin_AGBunit_kg_ha_n1000.tif"))

# Extract only cv layers (every even layer: 2,4,6,...,40)
cv_layer_indices <- seq(2, 40, by = 2)
r_agb_cv_allyears <- r_agb_cv[[cv_layer_indices]]

# Option A: use 2020 CV only (matches r_agb which is also 2020)
r_agb_cv_single <- r_agb_cv[["agb_cv_2020"]]

# Option B: mean CV across 2001-2020
#r_agb_cv_single <- mean(r_agb_cv_allyears, na.rm = TRUE)

# Resample to match r_agb extent
r_agb_cv_single <- resample(r_agb_cv_single, r_agb, method = "bilinear")

cat(sprintf("  CV single layer range: %.3f – %.3f  |  mean: %.3f\n",
            minmax(r_agb_cv_single)[1], minmax(r_agb_cv_single)[2],
            global(r_agb_cv_single, "mean", na.rm=TRUE)[[1]]))

# ---- FCR raster (script 5)
r_fcr <- rast(here("Data","Input","fromKajsa",
                    "FCR_totalFeedDivTotalProtoutput.tif"))
cat(sprintf("FCR raster: range %.1f – %.1f kg DM/kg protein\n",
            minmax(r_fcr)[1], minmax(r_fcr)[2]))

#dige
livestockProt_digestibility <- 94.33333
digest_mult <- livestockProt_digestibility / 100

# ---- FBS animal conversion factor,kcal per kg protein -----------------
# Script 5.1 uses: one_kg_prot_to_kcal from fbs_animals_wide_filled
foodBalanceSheets_semiraw <-
  here("Data","Input","faostat","foodBalanceSheets_E_All_Data_NOFLAG.csv") |>
  read.csv() |>
  dplyr::select(-Element.Code, -Unit, -c(Y2010:Y2019), -c(Y2021))

my_itemlist_fao_animals <- c("Meat", "Bovine Meat", "Mutton & Goat Meat")

fbs_animals_wide <- foodBalanceSheets_semiraw |>
  filter(Item %in% my_itemlist_fao_animals,
         Element %in% c("Food supply quantity (kg/capita/yr)",
                         "Food supply (kcal/capita/day)",
                         "Protein supply quantity (g/capita/day)")) |>
  pivot_wider(names_from = Element, values_from = Y2020) |>
  rename(supply.KgCapYr  = "Food supply quantity (kg/capita/yr)",
         supply.KcalCapD = "Food supply (kcal/capita/day)",
         prot.gCapD      = "Protein supply quantity (g/capita/day)") |>
  mutate(one_kg_prot_to_kcal = (supply.KcalCapD / prot.gCapD) * 1000) |>
  mutate(across(where(is.numeric), \(x) ifelse(is.nan(x)|is.infinite(x), NA, x)))

# Fill NAs with World average — same as f_fill_missing_nutritient_values_animals
f_fill_animals <- function(item) {
  world_val <- fbs_animals_wide |>
    filter(Item == item, Area == "World") |>
    pull(one_kg_prot_to_kcal)
  fbs_animals_wide |>
    filter(Item == item) |>
    mutate(one_kg_prot_to_kcal = ifelse(
      is.na(one_kg_prot_to_kcal) | one_kg_prot_to_kcal == 0,
      world_val, one_kg_prot_to_kcal))
}
fbs_animals_wide_filled <- lapply(my_itemlist_fao_animals, f_fill_animals) |>
  bind_rows()

# Build per-pixel kcal/kg-protein raster using same weighted average as 5.1
# Script 5.1 uses a simple mean across the 3 meat types per country
adm10_simple_faoadded <-
  here("Data","Intermediate_input","adm10_simple_faoadded.gpkg") |>
  st_read(quiet = TRUE)

template_rast_5arcmin <- rast(nrows=2160, ncols=4320, crs="EPSG:4326")

cntry_raster <- rasterize(vect(adm10_simple_faoadded),
                            template_rast_5arcmin, field="FAO_ID")

# one_kg_prot_to_kcal averaged across 3 meat types per country (script 5.1)
kcal_lkp <- fbs_animals_wide_filled |>
  group_by(Area.Code) |>
  summarise(one_kg_prot_to_kcal = mean(one_kg_prot_to_kcal, na.rm=TRUE),
            .groups = "drop")

world_kcal <- fbs_animals_wide_filled |>
  filter(Area == "World") |>
  pull(one_kg_prot_to_kcal) |>
  mean(na.rm=TRUE)

r_kcal_per_prot <- classify(
  cntry_raster,
  matrix(c(kcal_lkp$Area.Code, kcal_lkp$one_kg_prot_to_kcal), ncol=2),
  others = world_kcal
)
cat(sprintf("kcal/kg-protein raster: range %.0f – %.0f\n",
            minmax(r_kcal_per_prot)[1], minmax(r_kcal_per_prot)[2]))

# ----GL mask,pixels with grazing land (same mask as 5.0) --------------
r_gl_mask <- 
  here("Data", "Input", "HYDE", "HYDE3.3", "output", 
       "r_fraction_hyde_grazing_lands_masked_to_MODIS_IGBP_areas_0toNA.tif") |> 
  rast() 

# ----FCR uncertainty: CV = 0.25 (assumption for this simulation) --------------
fcr_cv <- 0.25

# get unique FAO_IDs for FCR country-level draws
# reuse cntry_raster which already has FAO_IDs
cntry_vals_fcr <- values(cntry_raster, na.rm = FALSE)[, 1]
unique_fao_fcr <- sort(unique(cntry_vals_fcr[!is.na(cntry_vals_fcr)]))

# precompute pixel index per country for fast assignment
fao_pixel_idx_fcr <- lapply(unique_fao_fcr, \(id) which(cntry_vals_fcr == id))
names(fao_pixel_idx_fcr) <- as.character(unique_fao_fcr)

# base FCR values (fixed, used as baseline)
fcr_base_vals <- values(r_fcr, na.rm = FALSE)[, 1]




# deterministic baseline:  exactly replicates 5.0 and 5.1
cat("\n=== COMPUTING DETERMINISTIC BASELINE ===\n")
# Script 5.0 formula:
#   r_protein_from_AGB_kg_ha = r_agb_kg_ha / r_fcr
#   units: (kg DM/ha) / (kg DM/kg protein) = kg protein/ha
r_prot_base_kg_ha <- r_agb / r_fcr
r_prot_base_kg_ha <- mask(r_prot_base_kg_ha, r_gl_mask)

# per-pixel protein total (kg → MT via cell area in ha)
cell_ha <- cellSize(r_prot_base_kg_ha, unit="ha")
r_prot_base_kg_perpix <- r_prot_base_kg_ha * cell_ha * r_fraction_gl_0toNA

# Script 5.1 formula:
#   r_kcal_from_AGB_MM_ha = r_protein_from_AGB_kg_ha * one_kg_prot_to_kcal / 1e6
#   units: kg/ha × kcal/kg / 1e6 = MM kcal/ha
r_kcal_base_MM_ha <- r_prot_base_kg_ha * r_kcal_per_prot / 1e6
r_kcal_base_MM_ha <- mask(r_kcal_base_MM_ha, r_gl_mask)

# per-pixel kcal total
r_kcal_base_MM_perpix <- r_kcal_base_MM_ha * cell_ha * r_fraction_gl_0toNA

baseline_prot_mmt  <- global(r_prot_base_kg_perpix,      "sum", na.rm=TRUE)[[1]] / 1e9
baseline_kcal_tril <- global(r_kcal_base_MM_perpix*1e6,  "sum", na.rm=TRUE)[[1]] / 1e12

# pixel vectors for loop
agb_base_vals   <- values(r_agb,           na.rm=FALSE)[,1]
fcr_vals        <- values(r_fcr,           na.rm=FALSE)[,1]
kcal_ratio_vals <- values(r_kcal_per_prot, na.rm=FALSE)[,1]
gl_frac_vals    <- values(r_fraction_gl_0toNA, na.rm=FALSE)[,1]
cell_ha_vals    <- values(cell_ha,         na.rm=FALSE)[,1]
agb_cv_vals <- values(r_agb_cv_single, na.rm=FALSE)[,1]
agb_cv_vals[is.na(agb_cv_vals)] <- 0   # ocean/no-GL pixels: no noise

n_pixels <- ncell(template_rast_5arcmin)
cat(sprintf("  n_pixels: %d | GL pixels with AGB data: %d\n",
            n_pixels, sum(!is.na(agb_base_vals) & !is.na(fcr_vals))))



# simulation
#    One draw per pixel per iteration from the AGB CV distribution.
#    Noise: exp(Normal(-cv²/2, cv)) → unbiased, centred on baseline AGB

#track min and max per pixel across all iterations, for later mapping of uncertainty range       (this was slow and useless)
# pix_prot_min <- rep(Inf,  n_pixels)
# pix_prot_max <- rep(-Inf, n_pixels)
# pix_kcal_min <- rep(Inf,  n_pixels)
# pix_kcal_max <- rep(-Inf, n_pixels)

n_sim <- 1000
cat(sprintf("\n=== runnning sim (n = %d) ===\n", n_sim))

sim_totals <- tibble(
  iter            = integer(n_sim),
  prot_total_mmt  = numeric(n_sim),
  kcal_total_tril = numeric(n_sim)
)

pix_prot_sum  <- rep(0, n_pixels); pix_prot_sum2 <- rep(0, n_pixels)
pix_kcal_sum  <- rep(0, n_pixels); pix_kcal_sum2 <- rep(0, n_pixels)

# set.seed(42)

for (i in seq_len(n_sim)) {
  if (i %% 100 == 0 || i == 1) cat("  iter", i, "\n")


  # 1. draw one FCR noise scalar per country
  fcr_country_noise <- exp(rnorm(
    n    = length(unique_fao_fcr),
    mean = +fcr_cv^2 / 2,
    sd   = fcr_cv
  ))

  fcr_noise_vec <- rep(1, n_pixels)  # default = no noise
  for (k in seq_along(unique_fao_fcr)) {
    fcr_noise_vec[fao_pixel_idx_fcr[[k]]] <- fcr_country_noise[k]
  }

  # 2. perturbed FCR = base FCR * country noise scalar
  fcr_noisy <- fcr_base_vals * fcr_noise_vec


  # Draw per-pixel noise from AGB CV — lognormal, unbiased
  noise <- exp(rnorm(n    = n_pixels,
                      mean = -agb_cv_vals^2 / 2,
                      sd   = agb_cv_vals))

  # Noisy AGB → protein → kcal (same formula as 5.0 / 5.1)
  agb_noisy      <- agb_base_vals * noise
  prot_noisy_kgha <- agb_noisy / fcr_noisy              # kg protein / ha
  kcal_noisy_MMha <- prot_noisy_kgha * kcal_ratio_vals / 1e6  # MM kcal / ha

  # Convert to per-pixel totals using cell area × GL fraction
  prot_noisy_perpix <- prot_noisy_kgha * cell_ha_vals * gl_frac_vals
  kcal_noisy_perpix <- kcal_noisy_MMha * cell_ha_vals * gl_frac_vals

  # Replace NAs with 0 for summation
  prot_noisy_perpix[is.na(prot_noisy_perpix)] <- 0
  kcal_noisy_perpix[is.na(kcal_noisy_perpix)] <- 0

  sim_totals[i, ] <- list(
    iter            = i,
    prot_total_mmt  = sum(prot_noisy_perpix) / 1e9,
    kcal_total_tril = sum(kcal_noisy_perpix) * 1e6 / 1e12
  )

  pix_prot_sum  <- pix_prot_sum  + prot_noisy_perpix
  pix_prot_sum2 <- pix_prot_sum2 + prot_noisy_perpix^2
  pix_kcal_sum  <- pix_kcal_sum  + kcal_noisy_perpix
  pix_kcal_sum2 <- pix_kcal_sum2 + kcal_noisy_perpix^2

  # # track min and max per pixel across all iterations, for later mapping of uncertainty range
  # pix_prot_min <- pmin(pix_prot_min, prot_noisy_perpix)
  # pix_prot_max <- pmax(pix_prot_max, prot_noisy_perpix)
  # pix_kcal_min <- pmin(pix_kcal_min, kcal_noisy_perpix)
  # pix_kcal_max <- pmax(pix_kcal_max, kcal_noisy_perpix) #all of these make this like 2x slower but its not too bad
}
cat("  complete.\n")


# stats
pix_prot_mean <- pix_prot_sum / n_sim
pix_prot_sd   <- sqrt(pmax((pix_prot_sum2/n_sim) - pix_prot_mean^2, 0))
pix_prot_cv   <- ifelse(pix_prot_mean > 0, pix_prot_sd/pix_prot_mean, NA)

pix_kcal_mean <- pix_kcal_sum / n_sim
pix_kcal_sd   <- sqrt(pmax((pix_kcal_sum2/n_sim) - pix_kcal_mean^2, 0))
pix_kcal_cv   <- ifelse(pix_kcal_mean > 0, pix_kcal_sd/pix_kcal_mean, NA)


# Convert protein outputs from raw protein to digestible protein.
# - kcal outputs remain unchanged because kcal is computed from raw protein.
# - protein CV remains unchanged because multiplying by a constant does not affect CV.
prot_digest_mult <- livestockProt_digestibility / 100
# global deterministic baseline protein
baseline_prot_mmt <- baseline_prot_mmt * prot_digest_mult
# simulation global totals: protein only
sim_totals <- sim_totals |>
  mutate(prot_total_mmt = prot_total_mmt * prot_digest_mult)
# per-pixel protein outputs: mean and SD only
pix_prot_mean <- pix_prot_mean * prot_digest_mult
pix_prot_sd   <- pix_prot_sd   * prot_digest_mult
# CV stays the same, but recomputing after scaling is also okay:
pix_prot_cv <- ifelse(pix_prot_mean > 0, pix_prot_sd / pix_prot_mean, NA)


make_rast <- function(vals, name) {
  r <- template_rast_5arcmin; r[] <- vals; names(r) <- name; r
}
r_prot_sim_mean <- make_rast(pix_prot_mean, "agb_prot_sim_mean_kg_perpix")
r_prot_sim_sd   <- make_rast(pix_prot_sd,   "agb_prot_sim_sd_kg_perpix")
r_prot_sim_cv   <- make_rast(pix_prot_cv,   "agb_prot_sim_cv_perpix")
r_kcal_sim_mean <- make_rast(pix_kcal_mean, "agb_kcal_sim_mean_MM_perpix")
r_kcal_sim_cv   <- make_rast(pix_kcal_cv,   "agb_kcal_sim_cv_perpix")

# kg/ha
pix_prot_mean_kgha <- pix_prot_mean / (cell_ha_vals * gl_frac_vals)
pix_kcal_mean_MMha <- pix_kcal_mean / (cell_ha_vals * gl_frac_vals)
r_prot_sim_mean_kgha <- make_rast(pix_prot_mean_kgha, "agb_prot_sim_mean_kg_ha")
r_kcal_sim_mean_MMha <- make_rast(pix_kcal_mean_MMha, "agb_kcal_sim_mean_MM_ha")

sim_prot_mean  <- mean(sim_totals$prot_total_mmt)
sim_prot_sd    <- sd(sim_totals$prot_total_mmt)
sim_kcal_mean  <- mean(sim_totals$kcal_total_tril)
sim_kcal_sd    <- sd(sim_totals$kcal_total_tril)

prot_cv_valid  <- pix_prot_cv[!is.na(pix_prot_cv) & pix_prot_cv > 0]
kcal_cv_valid  <- pix_kcal_cv[!is.na(pix_kcal_cv) & pix_kcal_cv > 0]


cat(sprintf("  n_sim=%d | noise: per-pixel exp(Normal(-cv²/2, cv))\n", n_sim))

cat(sprintf("  PROTEIN\n"))
cat(sprintf("    Baseline:   %.2f MMT\n", baseline_prot_mmt))
cat(sprintf("    Sim mean:   %.2f MMT  (bias ratio: %.4f)\n",
            sim_prot_mean, sim_prot_mean / baseline_prot_mmt))
cat(sprintf("    SD:         %.3f MMT\n", sim_prot_sd))
cat(sprintf("    90%% CI:    %.2f – %.2f MMT\n",
            quantile(sim_totals$prot_total_mmt, 0.05),
            quantile(sim_totals$prot_total_mmt, 0.95)))

cat(sprintf("    Per-pixel CV: mean=%.3f  median=%.3f  max=%.3f\n",
            mean(prot_cv_valid), median(prot_cv_valid), max(prot_cv_valid)))

cat(sprintf("  KCAL\n"))
cat(sprintf("    Baseline:   %.0f trillion\n", baseline_kcal_tril))
cat(sprintf("    Sim mean:   %.0f trillion  (bias ratio: %.4f)\n",
            sim_kcal_mean, sim_kcal_mean / baseline_kcal_tril))
cat(sprintf("    SD:         %.2f trillion\n", sim_kcal_sd))
cat(sprintf("    90%% CI:    %.0f – %.0f trillion\n",
            quantile(sim_totals$kcal_total_tril, 0.05),
            quantile(sim_totals$kcal_total_tril, 0.95)))


#save for later use 
writeRaster(r_prot_sim_mean_kgha,
            file.path(out_dir, "agb_prot_sim_mean_kg_ha.tif"),     overwrite=TRUE)
writeRaster(r_prot_sim_sd,
            file.path(out_dir, "agb_prot_sim_sd_kg_perpix.tif"),   overwrite=TRUE)
writeRaster(r_prot_sim_cv,
            file.path(out_dir, "agb_prot_sim_cv_perpix.tif"),      overwrite=TRUE)
writeRaster(r_kcal_sim_mean_MMha,
            file.path(out_dir, "agb_kcal_sim_mean_MM_ha.tif"),     overwrite=TRUE)
writeRaster(r_kcal_sim_cv,
            file.path(out_dir, "agb_kcal_sim_cv_perpix.tif"),      overwrite=TRUE)
write_csv(sim_totals, file.path(out_dir, "agb_sim_global_totals.csv"))



#next part is prep for sim code 2.3:

# BUILD AGB CV LOOKUP TABLES FOR ATT YIELD SIM
# national and continental level fallbacks

agb_cv_pixel_vals <- values(r_agb_cv_single, na.rm = FALSE)[, 1]

# build pixel-level df with country and continent
agb_cv_country_df <- tibble(
  fao_id    = cntry_vals_fcr,
  agb_cv    = agb_cv_pixel_vals
) |>
  filter(!is.na(fao_id), !is.na(agb_cv), agb_cv > 0) |>
  left_join(
    adm10_simple_faoadded |>
      st_drop_geometry() |>
      dplyr::select(FAO_ID, ADMIN, REGION_UN) |>
      distinct() |>
      rename(fao_id = FAO_ID, country = ADMIN, continent = REGION_UN),
    by = "fao_id"
  )

# national level — median AGB CV per country
agb_cv_national <- agb_cv_country_df |>
  group_by(fao_id, country, continent) |>
  summarise(
    agb_cv_national = median(agb_cv, na.rm = TRUE),
    n_pixels        = n(),
    .groups = "drop"
  ) |>
  filter(n_pixels >= 10)  # at least 10 GL pixels needed

cat(sprintf("AGB CV national: %d countries with data\n", nrow(agb_cv_national)))
cat(sprintf("  range: %.3f – %.3f  median: %.3f\n",
    min(agb_cv_national$agb_cv_national),
    max(agb_cv_national$agb_cv_national),
    median(agb_cv_national$agb_cv_national)))

# continental level fallback — median AGB CV per continent
agb_cv_continental <- agb_cv_country_df |>
  group_by(continent) |>
  summarise(
    agb_cv_continental = median(agb_cv, na.rm = TRUE),
    n_pixels           = n(),
    .groups = "drop"
  )

cat(sprintf("AGB CV continental fallbacks:\n"))
print(agb_cv_continental)

# global fallback
agb_cv_global_fallback <- median(agb_cv_pixel_vals[agb_cv_pixel_vals > 0], na.rm = TRUE)
cat(sprintf("AGB CV global fallback: %.3f\n", agb_cv_global_fallback))

# save both tables
write_csv(agb_cv_national,     file.path(out_dir, "agb_cv_national.csv"))
write_csv(agb_cv_continental,  file.path(out_dir, "agb_cv_continental.csv"))
write_csv(
  tibble(agb_cv_global = agb_cv_global_fallback),
  file.path(out_dir, "agb_cv_global_fallback.csv")
)





# check
p_prot_hist <- sim_totals |>
  ggplot(aes(x=prot_total_mmt)) +
  geom_histogram(bins=50, fill="#2166ac", colour="white", alpha=0.85) +
  geom_vline(xintercept=baseline_prot_mmt, colour="red",   linewidth=1, linetype="dashed") +
  geom_vline(xintercept=sim_prot_mean,     colour="black", linewidth=0.7) +
  labs(title="AGB protein — simulation distribution",
       subtitle=sprintf("n=%d | red=baseline (%.2f MMT) | black=mean (%.2f MMT)",
                        n_sim, baseline_prot_mmt, sim_prot_mean),
       x="Total AGB protein (MMT)", y="Iterations") +
  theme_bw(base_size=12)

p_kcal_hist <- sim_totals |>
  ggplot(aes(x=kcal_total_tril)) +
  geom_histogram(bins=50, fill="#d73027", colour="white", alpha=0.85) +
  geom_vline(xintercept=baseline_kcal_tril, colour="navy", linewidth=1, linetype="dashed") +
  geom_vline(xintercept=sim_kcal_mean,      colour="black", linewidth=0.7) +
  labs(title="AGB kcal — simulation distribution",
       subtitle=sprintf("n=%d | navy=baseline (%.0f trillion) | black=mean (%.0f trillion)",
                        n_sim, baseline_kcal_tril, sim_kcal_mean),
       x="Total AGB kcal (trillion)", y="Iterations") +
  theme_bw(base_size=12)

ggsave(file.path(out_dir,"plot_agb_prot_sim_hist.png"), p_prot_hist, width=9,height=5,dpi=200)
ggsave(file.path(out_dir,"plot_agb_kcal_sim_hist.png"), p_kcal_hist, width=9,height=5,dpi=200)

print(p_prot_hist); print(p_kcal_hist)
















# For the record:

cat("\n=================================================================\n")
cat("  AGB OUTPUT SIMULATION — SUMMARY\n")
cat("=================================================================\n")
cat(sprintf("  n_sim=%d | noise: per-pixel exp(Normal(-cv²/2, cv))\n", n_sim))
cat("-----------------------------------------------------------------\n")
cat(sprintf("  PROTEIN\n"))
cat(sprintf("    Baseline:   %.2f MMT\n", baseline_prot_mmt))
cat(sprintf("    Sim mean:   %.2f MMT  (bias ratio: %.4f)\n",
            sim_prot_mean, sim_prot_mean / baseline_prot_mmt))
cat(sprintf("    SD:         %.3f MMT\n", sim_prot_sd))
cat(sprintf("    90%% CI:    %.2f – %.2f MMT\n",
            quantile(sim_totals$prot_total_mmt, 0.05),
            quantile(sim_totals$prot_total_mmt, 0.95)))
cat(sprintf("    Global CV:  %.1f%%\n", 100*sim_prot_sd/sim_prot_mean))
cat(sprintf("    Per-pixel CV: mean=%.3f  median=%.3f  max=%.3f\n",
            mean(prot_cv_valid), median(prot_cv_valid), max(prot_cv_valid)))
cat("-----------------------------------------------------------------\n")
cat(sprintf("  KCAL\n"))
cat(sprintf("    Baseline:   %.0f trillion\n", baseline_kcal_tril))
cat(sprintf("    Sim mean:   %.0f trillion  (bias ratio: %.4f)\n",
            sim_kcal_mean, sim_kcal_mean / baseline_kcal_tril))
cat(sprintf("    SD:         %.2f trillion\n", sim_kcal_sd))
cat(sprintf("    90%% CI:    %.0f – %.0f trillion\n",
            quantile(sim_totals$kcal_total_tril, 0.05),
            quantile(sim_totals$kcal_total_tril, 0.95)))
cat(sprintf("    Global CV:  %.1f%%\n", 100*sim_kcal_sd/sim_kcal_mean))
cat("=================================================================\n\n")


#=================================================================
#  AGB OUTPUT SIMULATION — SUMMARY
#=================================================================
#  n_sim=1000 | noise: per-pixel exp(Normal(-cv²/2, cv))
#-----------------------------------------------------------------
#  PROTEIN
#    Baseline:   9.74 MMT
#    Sim mean:   9.73 MMT  (bias ratio: 0.9989)
#    SD:         0.637 MMT
#    90% CI:    8.75 – 10.82 MMT
#-----------------------------------------------------------------
#  KCAL
#    Baseline:   110 trillion
#    Sim mean:   110 trillion  (bias ratio: 0.9990)
#    SD:         7.14 trillion
#    90% CI:    99 – 122 trillion
#=================================================================


#new: (non digestible)

# =================================================================
#   AGB OUTPUT SIMULATION — SUMMARY
# =================================================================
#   n_sim=1000 | noise: per-pixel exp(Normal(-cv²/2, cv))
# -----------------------------------------------------------------
#   PROTEIN
#     Baseline:   10.20 MMT
#     Sim mean:   10.18 MMT  (bias ratio: 0.9979)
#     SD:         0.669 MMT
#     90% CI:    9.16 – 11.33 MMT
# -----------------------------------------------------------------
#   KCAL
#     Baseline:   115 trillion
#     Sim mean:   115 trillion  (bias ratio: 0.9979)
#     SD:         7.47 trillion
#     90% CI:    104 – 128 trillion
# =================================================================


#new: (digestible)

# =================================================================
#   AGB OUTPUT SIMULATION — SUMMARY
# =================================================================
#   n_sim=1000 | noise: per-pixel exp(Normal(-cv²/2, cv))
# -----------------------------------------------------------------
#   PROTEIN
#     Baseline:   9.62 MMT
#     Sim mean:   9.60 MMT  (bias ratio: 0.9979)
#     SD:         0.632 MMT
#     90% CI:    8.64 – 10.69 MMT
# -----------------------------------------------------------------
#   KCAL
#     Baseline:   115 trillion
#     Sim mean:   115 trillion  (bias ratio: 0.9979)
#     SD:         7.47 trillion
#     90% CI:    104 – 128 trillion
# =================================================================