# author: Reeti Nykänen
# 2026


# reads pre-sim outputs
# runs script 11 in a loop
# gives confidence intervals to final boost percentages

# 1.
# run "packages etc" and " get intermediate" first then this (also the pre-sims ofc)
terraOptions(tempdir = here("Data", "Terra_temp"))
gc()

# 2. load data ---------------------------------------------------------------

# 2a) outputs from simulate_agb_outputs.R
agb_dir <- here("Codes", "sensitivity_analysis", "agb_sim_results")
#r_agb_prot_sim_mean_kgha <- rast(file.path(agb_dir, "agb_prot_sim_mean_kg_ha.tif"))
#r_agb_prot_sim_sd_perpix  <- rast(file.path(agb_dir, "agb_prot_sim_sd_kg_perpix.tif"))
#r_agb_prot_sim_cv_perpix  <- rast(file.path(agb_dir, "agb_prot_sim_cv_perpix.tif"))
#r_agb_kcal_sim_mean_MMha  <- rast(file.path(agb_dir, "agb_kcal_sim_mean_MM_ha.tif"))
#r_agb_kcal_sim_cv_perpix  <- rast(file.path(agb_dir, "agb_kcal_sim_cv_perpix.tif"))
agb_sim_totals            <- read_csv(file.path(agb_dir, "agb_sim_global_totals.csv"),
                                       show_col_types = FALSE)

# 2b) outputs from simulate_crop_output.R
crop_dir <- here("Codes", "sensitivity_analysis", "MC_outputs")
#r_crop_prot_sim_mean <- rast(file.path(crop_dir, "yield_crop_prot_sim_mean_mt_perpix.tif"))
#r_crop_prot_sim_sd   <- rast(file.path(crop_dir, "yield_crop_prot_sim_sd_mt_perpix.tif"))
#r_crop_prot_sim_mean <- r_crop_prot_sim_mean * 1000  # mt → kg
#r_crop_prot_sim_sd   <- r_crop_prot_sim_sd   * 1000  # mt → kg
#r_crop_prot_sim_cv   <- rast(file.path(crop_dir, "yield_crop_prot_sim_cv_perpix.tif"))
#r_crop_kcal_sim_mean <- rast(file.path(crop_dir, "yield_crop_kcal_sim_mean_MM_perpix.tif"))
#r_crop_kcal_sim_cv   <- rast(file.path(crop_dir, "yield_crop_kcal_sim_cv_perpix.tif"))
#r_crop_kcal_sim_sd   <- r_crop_kcal_sim_mean * r_crop_kcal_sim_cv  # sd = mean × cv
crop_sim_totals      <- read_csv(file.path(crop_dir, "yield_crop_sim_global_totals.csv"),
                                  show_col_types = FALSE)

# 2c) outputs from simulate_att_yield_output.R
att_dir <- here("Codes", "sensitivity_analysis", "MC_outputs")
att_names <- c(
  "v5_agb_prot_existing_plus_new_kg_ha",
  "v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas",
  "v5_crop_prot_existing_plus_new_kg_ha",
  "v5_crop_kcal_existing_plus_new_MM_ha"
)

# load global sums only (mean/sd tifs not needed in loop)
att_global_sums <- lapply(att_names, \(nm)
  read_csv(file.path(att_dir,
    paste0(nm, "_sim_global_sums_yield.csv")),
    show_col_types = FALSE)$global_sum) |>
  setNames(att_names)

# load original v5 rasters once (used for multiplier application)
r_v5_agb_prot_kg_ha    <- rast(here("Data","Intermediate_input","r_v5_agb_prot_existing_plus_new_areas_kg_ha.tif"))
r_v5_agb_kcal_MM_ha    <- rast(here("Data","Intermediate_input","r_v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas.tif"))
r_v5_crop_prot_kg_ha   <- rast(here("Data","Intermediate_input","r_v5_crop_prot_existing_plus_new_areas_kg_ha_Rnew.tif"))
r_v5_crop_kcal_MM_ha   <- rast(here("Data","Intermediate_input","r_v5_crop_kcal_existing_plus_new_areas_MM_ha_Rnew.tif"))


# 3. fixed inputs — load once before loop ---------------------------------------------

# SI threshold mask — fixed, never changes
SI_gte_33 <- ifel(SI_5arcmin >= 33, 1, NA)

# Conservation / reality check mask — fixed
r_areas_where_conversion_not_realistic_combined_5arcmin <- rast(here(
  "Data", "Intermediate_input",
  "areas_where_conversion_not_realistic_glclareas_5arcmin.tif"))

reality_check_mask <- mask(
  r_fraction_gl_cl_total_0toNA,
  r_areas_where_conversion_not_realistic_combined_5arcmin,
  inverse = TRUE)
reality_check_mask <- ifel(reality_check_mask > 0, 1, NA)

# Cell size raster — fixed (expensive to recompute, compute once)
r_cellsize_ha <- cellSize(template_rast_5arcmin, unit = "ha")

# pre-compute baseline global sums for scalar ratio calculation (once, outside loop)
# pre-compute mean of pre-sim draws (done once before loop)
mean_agb_prot_draws <- mean(agb_sim_totals$prot_total_mmt)
mean_agb_kcal_draws <- mean(agb_sim_totals$kcal_total_tril)
mean_crop_prot_draws <- mean(crop_sim_totals$prot_total_mmt)
mean_crop_kcal_draws <- mean(crop_sim_totals$kcal_total_tril)
mean_att_crop_prot   <- mean(att_global_sums[["v5_crop_prot_existing_plus_new_kg_ha"]])
mean_att_crop_kcal   <- mean(att_global_sums[["v5_crop_kcal_existing_plus_new_MM_ha"]])
mean_att_agb_prot    <- mean(att_global_sums[["v5_agb_prot_existing_plus_new_kg_ha"]])
mean_att_agb_kcal    <- mean(att_global_sums[["v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas"]])

r_protein_combined_kg_perpix_base <- rast(here("Data","Intermediate_input",
  "r_protein_combined_kg_perpix.tif"))
r_energy_combined_MM_perpix_base  <- rast(here("Data","Intermediate_input",
  "r_energy_combined_MM_perpix.tif"))


# ----- GHG intensity inputs (fixed) -----
dir_crop  <- here("ghg","data_in_ghgComparison","cropland_emissions")
dir_graz  <- here("ghg","data_in_ghgComparison","grazing_livestock","processed")
path_crop_intensity <- file.path(dir_crop, "cropland_intensity_total_kg_CO2e_per_kg_protein.tif")
path_graz_intensity <- file.path(dir_graz, "ghg_intensity_co2eq_per_kg_protein.tif")
crop_intensity <- rast(path_crop_intensity)
graz_intensity <- rast(path_graz_intensity)
#align once to your template (same grid as template_rast_5arcmin)
if (!compareGeom(template_rast_5arcmin, crop_intensity, stopOnError = FALSE)) {
  crop_intensity <- resample(crop_intensity, template_rast_5arcmin, method = "bilinear")
}
if (!compareGeom(template_rast_5arcmin, graz_intensity, stopOnError = FALSE)) {
  graz_intensity <- resample(graz_intensity, template_rast_5arcmin, method = "bilinear")
}
#keep only grazing domain (any GL) for the GHG decision
mask_GL_any <- classify(r_fraction_gl_0toNA, cbind(0, NA))
# Binary GHG mask: 1 where cropland intensity < grazing intensity (i.e., crop better for GHG)
ghg_ok <- ifel(crop_intensity < graz_intensity, 1L, NA)
ghg_ok <- mask(ghg_ok, mask_GL_any)  # domain = GL only (optional but consistent)
names(ghg_ok) <- "ghg_ok"




# use rainfed for new areas:
ii <- function(...) here("Data", "Intermediate_input", ...)

# crop fraction (baseline SPAM _A, unchanged)
r_fraction_cl <- rast(ii("r_fraction_cl_with_27_spamcrops.tif"))
r_fraction_cl[r_fraction_cl > 1] <- 1
r_fraction_cl_0toNA <- classify(r_fraction_cl, cbind(0, NA))
r_fraction_cl_NAto0 <- classify(r_fraction_cl, cbind(NA, 0))

# grazing land fraction
r_fraction_gl <- rast(here("Data", "Input", "HYDE", "HYDE3.3", "output",
  "r_fraction_hyde_grazing_lands_masked_to_MODIS_IGBP_areas_0toNA.tif"))
r_fraction_gl[r_fraction_gl > 1] <- 1
r_fraction_gl_0toNA <- classify(r_fraction_gl, cbind(0, NA))
r_fraction_gl_NAto0 <- classify(r_fraction_gl, cbind(NA, 0))

r_fraction_gl_cl_total <- r_fraction_gl_NAto0 + r_fraction_cl_NAto0
r_fraction_gl_cl_total[r_fraction_gl_cl_total > 1] <- 1
r_fraction_gl_cl_total_0toNA <- classify(r_fraction_gl_cl_total, cbind(0, NA))

# suitability
SI_5arcmin <- rast(here("Data", "Input", "Zabel Suitability", "output",
  "SI_5arcmin_overall_suitability_subset1to17_2010-2039_rcp8p5_rainfed.tif"))

r_nutrient_yield_change_between_existing_to_AlltoGL_recoded_sum_gte21 <-
  rast(ii("r_nutrient_yield_change_between_existing_to_AlltoGL_recoded_sum_gte21.tif"))
r_nutrient_yield_change_between_existing_to_AlltoCL_recoded_sum_gte21 <-
  rast(ii("r_nutrient_yield_change_between_existing_to_AlltoCL_recoded_sum_gte21.tif"))









# Monte Carlo simulation -------------------------------------------------------------

# samples from pre-sim outputs, but we use a global scalar because the spatial version blew up the percentages
# this is justified since headline results are global sums anyway (spatial pattern is still preserved)
# the differences in patterns would cancel out anyway
# each scalar is the outcome of a spatial simulation, valid for global sum results
# need to just note that these iterations do not fully preserve heterogeneity, but end result is a global sum (which is therefore not affected)

n_iter <- 1000
results <- vector("list", n_iter)

#this loop first has a short sample drawing part, then it is just the script 11
for (i in seq_len(n_iter)) {

  j_crop <- sample(1:1000, 1)
  j_att  <- sample(1:1000, 1)

  # scalar multipliers — ratio vs mean of pre-sim draws, guaranteed ~1.0
  m_crop_prot <- crop_sim_totals$prot_total_mmt[j_crop] / mean_crop_prot_draws
  m_crop_kcal <- crop_sim_totals$kcal_total_tril[j_crop] / mean_crop_kcal_draws
  m_att_crop_prot <- att_global_sums[["v5_crop_prot_existing_plus_new_kg_ha"]][j_att] / mean_att_crop_prot
  m_att_crop_kcal <- att_global_sums[["v5_crop_kcal_existing_plus_new_MM_ha"]][j_att] / mean_att_crop_kcal
  m_att_agb_prot  <- att_global_sums[["v5_agb_prot_existing_plus_new_kg_ha"]][j_att] / mean_att_agb_prot
  m_att_agb_kcal  <- att_global_sums[["v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas"]][j_att] / mean_att_agb_kcal

  # apply to original rasters
  r_agb_prot_existing_plus_new_areas_kg_ha              <- r_v5_agb_prot_kg_ha  * m_att_agb_prot
  r_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas <- r_v5_agb_kcal_MM_ha * m_att_agb_kcal
  r_crop_prot_existing_plus_new_areas_kg_ha             <- r_v5_crop_prot_kg_ha * m_att_crop_prot
  r_crop_kcal_existing_plus_new_areas_MM_ha             <- r_v5_crop_kcal_MM_ha * m_att_crop_kcal

  # independent draw for AGB baseline
  j_agb <- sample(1:1000, 1)
  m_agb_base_prot <- agb_sim_totals$prot_total_mmt[j_agb]  / mean_agb_prot_draws
  m_agb_base_kcal <- agb_sim_totals$kcal_total_tril[j_agb] / mean_agb_kcal_draws

  # weighted scalar:
  m_combined_prot <- 0.974 * m_crop_prot + 0.026 * m_agb_base_prot
  m_combined_kcal <- 0.978 * m_crop_kcal + 0.022 * m_agb_base_kcal

  r_protein_combined_kg_perpix <- r_protein_combined_kg_perpix_base * m_combined_prot
  r_energy_combined_MM_perpix  <- r_energy_combined_MM_perpix_base  * m_combined_kcal

  cat(sprintf("iter %3d | scalars: crop=%.3f att=%.3f agb=%.3f | baseline prot: %.1f MMT\n",
      i,
      m_crop_prot,
      m_att_crop_prot,
      m_agb_base_prot,
      global(r_protein_combined_kg_perpix, "sum", na.rm=TRUE)[[1]] / 1e9))



  

  # --- script 11 here exactly as-is --- (plots/prints etc removed)
 
  no_pot <- 2 # 100% increase
  med_pot <- 5 # 500% increase
  high_pot <- 10 # very high is above this one
  # per ha sadot nykyisillä ja uusilla alueilla
  # Huom! --> tää ei oikea koska ei salli uutta grazing landia!
  # global(r_optimized_grazing_protein_kg_perpix_positive$prot_kgpix_SI99, "sum", na.rm = T)/1e9 # 9.7 --> ei oikea koska proskua ei voi tulla tässä lisää
  # -------------------------------------------------------------------- All to GL
    # satopotentiaali per ha tiedetään. Oletetaan nyt, että kaikella maatalousmaalla voidaan tuottaa AGB perusteista protskua
    # --> uusi sato = maatalousmaa * AGB protskua per ha
    # --> vanhoilla gl alueilla uusi sato lisääntyy samassa suhteessa kuin agrland määrä. Uusilla arvioitu GAEZ perusteella
  r_agb_prot_when_alltoGL_kg_perpix <-
    r_agb_prot_existing_plus_new_areas_kg_ha *
    r_cellsize_ha *
    r_fraction_gl_cl_total_0toNA
  # -------------------------------------------------------------------- All to CL
  r_crop_prot_when_alltoCL_kg_perpix <-
    r_crop_prot_existing_plus_new_areas_kg_ha *
    r_cellsize_ha *
    r_fraction_gl_cl_total_0toNA
  # ! Note that only 70 MMT comes outside existing cl areas!!
  ################################################################## KCAL
    # All to GL
  r_agb_kcal_when_alltoGL_MM_perpix <-
    r_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas *
    r_cellsize_ha *
    r_fraction_gl_cl_total_0toNA
    # All to CL
  r_crop_kcal_when_alltoCL_MM_perpix <-
    r_crop_kcal_existing_plus_new_areas_MM_ha *
    r_cellsize_ha *
    r_fraction_gl_cl_total_0toNA
  # Protein
  protein_change_AlltoCL <-
    classify(r_crop_prot_when_alltoCL_kg_perpix, cbind(NA,0)) /
    r_protein_combined_kg_perpix
  # KCAL
  kcal_change_AlltoCL <-
    classify(r_crop_kcal_when_alltoCL_MM_perpix, cbind(NA,0))/ 
    r_energy_combined_MM_perpix
  # protein
  protein_change_AlltoGL <- 
    classify(r_agb_prot_when_alltoGL_kg_perpix, cbind(NA,0))  /
    r_protein_combined_kg_perpix
  #summary(protein_change_AlltoGL)
  # energy
  kcal_change_AlltoGL <-
    classify(r_agb_kcal_when_alltoGL_MM_perpix, cbind(NA,0)) / 
    r_energy_combined_MM_perpix
  # All to CL
  # possibility to change the classes
  # Recode
  rcl_AlltoCL_protein_recoding <-
    c(-Inf, no_pot, -555, # no
      no_pot, med_pot, 1, # mod
      med_pot, high_pot, 777, # high
      high_pot, Inf, 10000) %>% # very high
    matrix(., ncol=3, byrow = T)
  protein_change_AlltoCL_recoded <-
    classify(protein_change_AlltoCL, 
            rcl_AlltoCL_protein_recoding, 
            right = FALSE, 
            # FALSE: 2 is not included in the first class [-Inf, 2[
            include.lowest = TRUE) 
            # TRUE: 2 is included in the sec class [2, 5[
  # For kcal it is enough if production increases at all (more 1.0*present yield)
  rcl_AlltoCL_kcal_recoding <-
    c(-Inf, 1, -555, # not increasing
      1, Inf, 10000) %>% # increasing
    matrix(., ncol=3, byrow = T)
  kcal_change_AlltoCL_recoded <-
    classify(kcal_change_AlltoCL, 
            rcl_AlltoCL_kcal_recoding, 
            right = FALSE, 
            include.lowest = TRUE)
  # ---------------------------------------------------------------- Combine recoded rasters to see where both protein and kcal increases
  protein_and_kcal_AlltoCL_recoded <-
    protein_change_AlltoCL_recoded +
    kcal_change_AlltoCL_recoded # maybe classify not necessary
  # ifel(protein_and_kcal_AlltoCL_recoded != 0, 
  #      NA, 
  #      protein_and_kcal_AlltoCL_recoded) |> plot() # what are these? Some AlltoCL areas where there was no values? --> occur when used classify
                # -1110
                #  -554
                #   222
                #  9445
                # 10001
                # 10777
                # 20000
  rcl_recode_protein_and_kcal <- matrix(c(
    -1110, -555, # -555 + (-555) --> no pot  & no inc = no potential
      -554, -555, # -555 + 1 --> no inc & mod pot = no potential
    222, -555, # 777 + (-555) --> high pot & no inc = no potential
    9445, -555, # 10000 + (-555) --> very high pot & no inc = no potential
    10001, 1, # 10000 + 1 --> inc & mod pot = mod pot
    10777, 777, # 10000 + 777 --> inc & high pot = high pot
    20000, 10000), # 10000 + 10000 --> inc & very high pot = very high pot
    ncol = 2, byrow = TRUE)
  protein_and_kcal_AlltoCL_recoded_fixed <-
    classify(protein_and_kcal_AlltoCL_recoded, 
            rcl_recode_protein_and_kcal)
  rcl_AlltoGL_recoding <-
    matrix(
    c(-Inf, no_pot, 5, # no pot
      no_pot, med_pot, 7, # mod
      med_pot, high_pot, 11, # high
      high_pot, Inf, 13), # very high 
    ncol=3, byrow = T)
  # Interpretation:
  # AlltoGL ei tuota merkittävästi lisää protskua juuri missään. Miksi?
  # V: koska nykyinen grazing potential on jo laskettu AGB perusteella, eikä AGB sato pikselissä useinkaan kaksinkertaistu vaikka kaikki viljapellot muunnettaisiin laidunmaaksi.
  protein_change_AlltoGL_recoded <-
    classify(protein_change_AlltoGL, 
            rcl_AlltoGL_recoding, 
            right = FALSE, 
            include.lowest = TRUE)
  kcal_change_AlltoGL_recoded <-
    classify(kcal_change_AlltoGL, 
            rcl_AlltoCL_kcal_recoding, # same with CL
            right = FALSE, 
            include.lowest = TRUE)
  # Combine
  protein_and_kcal_AlltoGL_recoded <-
    protein_change_AlltoGL_recoded +
    kcal_change_AlltoGL_recoded
  # recode again - use different rcl than for crops
  # choose worst option here:
  rcl_recode_protein_and_kcal_GL <- matrix(c(
    -550, 5, # -555 + 5 --> no inc  & no pot = no pot
    -548, 5, # -555 + 7 --> no inc & mod pot = no pot
    -544, 5, # -555 + 11 --> no inc & high pot = no pot
    10005, 5, # 10000 + 5 --> inc & no pot = no pot
    10007, 7, # 10000 + 7 --> inc & mod pot = mod pot
    10011, 11, # 10000 + 11 --> inc & high pot = high pot
    10013, 13), # 10000 + 13 --> inc & very high pot = very high pot
    ncol = 2, byrow = TRUE)
  protein_and_kcal_AlltoGL_recoded_fixed <-
    classify(protein_and_kcal_AlltoGL_recoded, 
            rcl_recode_protein_and_kcal_GL)
  protein_and_kcal_AlltoCL_recoded_fixed_21nutrients_not_decreasing <-
    mask(protein_and_kcal_AlltoCL_recoded_fixed, 
        r_nutrient_yield_change_between_existing_to_AlltoCL_recoded_sum_gte21)
  # All to GL (NUTRIENTS)
  protein_and_kcal_AlltoGL_recoded_fixed_21nutrients_not_decreasing <-
    mask(protein_and_kcal_AlltoGL_recoded_fixed, 
        r_nutrient_yield_change_between_existing_to_AlltoGL_recoded_sum_gte21)
  # Combine (note 21/27 mask)
  AlltoCL_AlltoGL_combined_nutrients_considered <-
    classify(
      protein_and_kcal_AlltoCL_recoded_fixed_21nutrients_not_decreasing,
            cbind(NA, 0)) +
    classify(
      protein_and_kcal_AlltoGL_recoded_fixed_21nutrients_not_decreasing,
      cbind(NA, 0))
  AlltoCL_AlltoGL_combined_nutrients_considered <-
    mask(AlltoCL_AlltoGL_combined_nutrients_considered,
        r_fraction_gl_cl_total_0toNA)
  # Get unique combinations
  raster1_values <-
    protein_and_kcal_AlltoCL_recoded_fixed_21nutrients_not_decreasing |> 
    unique() |> pull()
  raster2_values <-
    protein_and_kcal_AlltoGL_recoded_fixed_21nutrients_not_decreasing |> 
    unique() |> pull()
  raster1_values <- c(raster1_values, 0) # added 0
  raster2_values <- c(raster2_values, 0) # 
  rcl_recode_combined <- matrix(c(
    -555, -555, # -555+0, no pot AlltoCL = no pot 
    -550, -555,  # -555+5, no pot AlltoCL & no pot AlltoGL = no pot
    1, 1, # 1+0, mod pot AlltoCL = mod pot AlltoCL
    5, -555, # 5+0, no pot AlltoGL = no pot 
    6, 1,  # 1+5, mod pot AlltoCL & no pot AlltoGL = mod pot AlltoCL
    7, 7, # 7+0, mod pot AlltoGL = mod pot AlltoGL
    11, 11, # 11+0, high AlltoGL = high AlltoGL
    13, 13, # 13+0, very high AlltoGL = very high AlltoGL
    777, 777, # 777+0, high AlltoCL = high AlltoCL
    782, 777, # 777+5, high AlltoCL & no pot AlltoGL = high AlltoCL
    10000, 10000, # 10000+0, very high AlltoCL = very high AlltoCL
    10005, 10000, # 10000+5, very high AlltoCL & no pot AlltoGL = very high AlltoCL
    0, -555), # Potentially no pot AlltoCL & no pot AlltoGL = no pot
    ncol = 2,
    byrow = TRUE)
  # classify
  AlltoCL_AlltoGL_combined_nutrients_considered_recode <- 
    classify(AlltoCL_AlltoGL_combined_nutrients_considered, 
            rcl_recode_combined) 
  # Interpretation: Values 13 must be derived from GL raster, other values from CL raster
  # how many AlltoGL pixels?  
  #UNRECODE (NOT SURE IF THIS IS NECESSARY)
  # CL - ifel not mandatory
  r_crop_prot_when_alltoCL_kg_perpix_class1 <- # 1= mod pot
    mask(r_crop_prot_when_alltoCL_kg_perpix,
        ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == 1, 
              1, NA),
        updatevalue= 0)
  r_crop_prot_when_alltoCL_kg_perpix_class777 <- # 777 = high
    mask(r_crop_prot_when_alltoCL_kg_perpix,
        ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == 777, 
              1, NA),
        updatevalue= 0)
  r_crop_prot_when_alltoCL_kg_perpix_class10000 <- # 10000 = very high
    mask(r_crop_prot_when_alltoCL_kg_perpix,
        ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == 10000, 
              1, NA),
        updatevalue= 0)
  # GL
  r_agb_prot_when_alltoGL_kg_perpix_class7 <- # 7 = mod pot
    mask(r_agb_prot_when_alltoGL_kg_perpix,
        ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == 7, 
              1, NA),
        updatevalue= 0)
  r_agb_prot_when_alltoGL_kg_perpix_class11 <- # 11 = high
    mask(r_agb_prot_when_alltoGL_kg_perpix,
        ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == 11, 
              1, NA),
        updatevalue= 0)
  r_agb_prot_when_alltoGL_kg_perpix_class13 <- # 13 = very high
    mask(r_agb_prot_when_alltoGL_kg_perpix,
        ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == 13, 
              1, NA),
        updatevalue= 0)
  r_new_protein_production_kg_perpix <-
    r_crop_prot_when_alltoCL_kg_perpix_class1 +
    r_crop_prot_when_alltoCL_kg_perpix_class777 +
    r_crop_prot_when_alltoCL_kg_perpix_class10000 +
    r_agb_prot_when_alltoGL_kg_perpix_class7 +
    r_agb_prot_when_alltoGL_kg_perpix_class11 +
    r_agb_prot_when_alltoGL_kg_perpix_class13
  # - 555 areas (no potential for shift) --> use original combined yields here
  r_origprot_for_nopot_regions_kg_perpix <- 
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode == -555, 
        r_protein_combined_kg_perpix, 
        NA)  
  # Only 4 and 8 observations in classes 7 and 11 --> all the classes 7, 11 and 13 are from AlltoGL raster --> protein from there
  # 334 out of 385 MMT of total combined protein on all agrland --> 87% (only 51 MMT less than the total of 385)
  # Create final protein production raster by summing the values
  # this is only the new protein after shift, protein from no potential regions (-555 regions) not here
  # !! Important: this is higher than our previous estimate becaouse we don't allow increased protein production in regions where the increase would be less than 200% compared to the present situation
  # !! Thus, this analysis shows regions for the most promising shifts in protein production
  # Test using r_comparison_protein, where most efficient producer already selected
  # first, raster for masking
  # SAME RESULT AS ABOVE!! : outside -555 areas the new protein production could be 449
  # The new protein from -555 areas would be higher than original protein production but we are not interested in those regions. Instead we just say there is no potential for additional protein production in those regions
  # Proteini: existing + new
  r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix <- 
    classify(r_origprot_for_nopot_regions_kg_perpix, cbind(NA,0)) + 
    r_new_protein_production_kg_perpix
  r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix <-
    mask(r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix,
        r_fraction_gl_cl_total_0toNA)
  # 833 =  499 + 334  (new + original combined)
  # 833/385 = 2.16 times more protein without 'reality check'
  #THEN SUITABILITY
  AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33 <-
    mask(AlltoCL_AlltoGL_combined_nutrients_considered_recode,
        SI_gte_33)
  # mask those categories outside SIgte33
  r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix_SI33 <-
    mask(r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix,
        SI_gte_33)
  # priority conservation areas
  # after using this mask, we focus outside conservation priority regions
  # What areas we have outside these regions?
  # Mask new+existing protein production outside conservation areas
  # Existing refers to -555 areas where the 'optimized' protein production is the original combined protein production
  r_orig_plus_new_prot_SIgte33_realitycheck_kg_perpix <-
    mask(r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix_SI33,
        reality_check_mask)
  # 285.9638 MMT
  # Outside those regions, original prot was:
  # additional mask:
  # original protein, SIgte33, outside conservation areas AND not in -555 areas
  # originally 14.92 MMT protein in these areas where we found there is potential
  # test with recoded classes (works) --> Another way to do the same thing
  # select other areas but not -555
  # Protein production originally in these regions
  # Interpretation:
  #96.99315	- 14.92007 # 82 MMT new protein (how many Mha area?)
  # Nutrients & conservation priority regions
  AlltoCL_AlltoGL_combined_nutrients_conserv_areas <-
    mask(AlltoCL_AlltoGL_combined_nutrients_considered_recode,
        reality_check_mask)
  # Nutrients & SI33 mask & conservation priority regions
  AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas <-
    mask(AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33,
        reality_check_mask)
  # Other than -555 areas - without reality check
  r_new_protein_production_kg_perpix_0toNA <-
    classify(r_new_protein_production_kg_perpix, cbind(0, NA))
  # Interpretation:
  # If NOT considering conservation areas, the total area that could be converted to protein production is 1.407 billion hectares
  ######################################################## SIgte33 & outside cons regions
  # Interpretation:
  # If considering SIgte33 areas and conservation areas, the total area that could be converted to protein production is 359 million hectares
  # ----> how much is this in relation to the total gl area of 3151.204?
  # 358.5606		/ 3151.204 # 11% of all grazing lands, thus 89% of all grazing lands are not likely to benefit significantly from the conversion
  # -------------------------------------------------------- All agricultural land
  protein_AlltoCL <-
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode %in% c(1, 777, 10000),
        r_crop_prot_when_alltoCL_kg_perpix,
        r_protein_combined_kg_perpix)
  #global(protein_AlltoCL, "sum", na.rm=T)/1e9 # 834.5177
  # 833.5177	/ 385.1329 # shift ratio 2.16x 
  #--> production would be 2.16x higher if all agrland would be converted to cl
  # energy CL
  energy_AlltoCL <- 
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode %in% c(1, 777, 10000),
        r_crop_kcal_when_alltoCL_MM_perpix,
        r_energy_combined_MM_perpix)
  #global(energy_AlltoCL*1e6, "sum", na.rm=T)/1e12 # 17404.89
  # 17404.89 / 10575.44 # 1.6x
  # Protein in AlltoGL
  protein_AlltoGL <-
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode %in% c(7, 11, 13),
        r_agb_prot_when_alltoGL_kg_perpix,
        r_protein_combined_kg_perpix)
  #global(protein_AlltoGL, "sum", na.rm=T)/1e9 # 385.1329
  # 385.1329	/ 385.1329 
  # Energy in AlltoGL
  energy_AlltoGL <- 
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode %in% c(7, 11, 13),
        r_agb_kcal_when_alltoGL_MM_perpix,
        r_energy_combined_MM_perpix)
  #global(energy_AlltoGL*1e6, "sum", na.rm=T)/1e12 # 10575.44
  # 10575.44	/ 10575.44
# Scenario 1: no constraints at all (no nutrients, no SI, no cons)
# REPLACE in loop — no constraints scenario:
# protein
r_comparison_protein_iter <-
  ifel(classify(r_crop_prot_when_alltoCL_kg_perpix, cbind(NA,0)) >
         classify(r_agb_prot_when_alltoGL_kg_perpix, cbind(NA,0)),
       r_crop_prot_when_alltoCL_kg_perpix,
       r_agb_prot_when_alltoGL_kg_perpix)

# energy
r_comparison_energy_iter <-
  ifel(classify(r_crop_kcal_when_alltoCL_MM_perpix, cbind(NA,0)) >
         classify(r_agb_kcal_when_alltoGL_MM_perpix, cbind(NA,0)),
       r_crop_kcal_when_alltoCL_MM_perpix,
       r_agb_kcal_when_alltoGL_MM_perpix)

df_fig4_table_noconstraints <- data.frame(
  protein_baseline = pull(global(r_protein_combined_kg_perpix, "sum", na.rm=T)/1e9),
  energy_baseline  = pull(global(r_energy_combined_MM_perpix*1e6, "sum", na.rm=T)/1e12),
  protein_noconstr = pull(global(r_comparison_protein_iter, "sum", na.rm=T)/1e9),
  energy_noconstr  = pull(global(r_comparison_energy_iter*1e6, "sum", na.rm=T)/1e12)
) |> mutate(
  shift_protein = protein_noconstr / protein_baseline,
  shift_energy  = energy_noconstr  / energy_baseline
) |> round(digits = 3)
  df_fig4_table_nomask <- data.frame(
    protein_baseline = 
      pull(global(r_protein_combined_kg_perpix, "sum", na.rm=T)/1e9),
    energy_baseline = 
      pull(global(r_energy_combined_MM_perpix*1e6, "sum", na.rm=T)/1e12),
    protein_AlltoCL = 
      pull(global(protein_AlltoCL, "sum", na.rm=T)/1e9),
    energy_AlltoCL = 
      pull(global(energy_AlltoCL*1e6, "sum", na.rm=T)/1e12),
    protein_AlltoGL = 
      pull(global(protein_AlltoGL, "sum", na.rm=T)/1e9),
    energy_AlltoGL = 
      pull(global(energy_AlltoGL*1e6, "sum", na.rm=T)/1e12)
    ) |> 
    # add additions and shifts (no GL shifts, they are 1)
    mutate(
      extra_protein = protein_AlltoCL - protein_baseline,
      extra_energy = energy_AlltoCL - energy_baseline,
      # optimized_protein = protein_baseline + extra_protein,
      # optimized_energy = energy_baseline + extra_energy,
      shift_protein = protein_AlltoCL/protein_baseline,
      shift_energy = energy_AlltoCL/energy_baseline) |> 
    round(digits=5)
  #View(df_fig4_table_nomask)
  # -------------------------------------------------------- Combined SIgte33 mask
  # baseline protein in these regions --> maybe not needed as we alsways want to compare to the baseline!
  protein_baseline_SIgte33 <-
    mask(r_protein_combined_kg_perpix,
        SI_gte_33)
  #global(protein_baseline_SIgte33, "sum", na.rm=T)/1e9 # 318.6059
  # baseline energy
  energy_baseline_SIgte33 <-
    mask(r_energy_combined_MM_perpix,
        SI_gte_33)
  #global(energy_baseline_SIgte33*1e6, "sum", na.rm=T)/1e12 # 8979.369
  # AlltoCL
  # protein
  protein_AlltoCL_SIgte33 <-
    # if some potential in AlltoCL raster that is masked to "potential" regs
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33 %in% 
          c(1, 777, 10000), 
        # use optimized AlltoCL raster for grid cells containing those values
        r_crop_prot_when_alltoCL_kg_perpix,
        # Otherwise (i.e., if no potential), use baseline raster
        # that is masked to SIgte33 regions
        mask(r_protein_combined_kg_perpix,
              SI_gte_33))
  #global(protein_AlltoCL_SIgte33, "sum", na.rm=T)/1e9 # 507.779
  # 507.779 /  318.6059 # production +1.59x if AlltoCL in these SIgte33 regs
  # energy
  energy_AlltoCL_SIgte33 <-
    ifel(AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33 %in% 
          c(1, 777, 10000), 
        r_crop_kcal_when_alltoCL_MM_perpix,
        mask(r_energy_combined_MM_perpix,
              SI_gte_33))
  #global(energy_AlltoCL_SIgte33*1e6, "sum", na.rm=T)/1e12 # 13339.01 trillion kcal
  # 13339.01 /  8979.369 # production +1.49x if AlltoCL in these SIgte33 regs
  df_fig4_table_SIgte33 <- data.frame(
    protein_baseline = 
      pull(global(r_protein_combined_kg_perpix, "sum", na.rm=T)/1e9),
    energy_baseline = 
      pull(global(r_energy_combined_MM_perpix*1e6, "sum", na.rm=T)/1e12),
    protein_baseline_SIgte33 = 
      pull(global(protein_baseline_SIgte33, "sum", na.rm=T)/1e9),
    energy_baseline_SIgte33 =
      pull(global(energy_baseline_SIgte33*1e6, "sum", na.rm=T)/1e12),
    protein_AlltoCL_SIgte33 =
      pull(global(protein_AlltoCL_SIgte33, "sum", na.rm=T)/1e9), # existing + new
    energy_AlltoCL_SIgte33 =
      pull(global(energy_AlltoCL_SIgte33*1e6, "sum", na.rm=T)/1e12)) |> 
    # additions and shifts in these regions  
    mutate(
      extra_protein_SIgte33 = protein_AlltoCL_SIgte33 - protein_baseline_SIgte33,
      extra_energy_SIgte33 = energy_AlltoCL_SIgte33 - energy_baseline_SIgte33,
      shift_protein_SIgte33 = 
        (protein_baseline + extra_protein_SIgte33) / protein_baseline,
      shift_energy_SIgte33 =
        (energy_baseline + extra_energy_SIgte33) / energy_baseline) |> 
    round(digits = 3)
  # -------------------------------------------------------- nutr, SI, cons
  # Further mask outside cons areas
  # Original protein and energy
  protein_baseline_SIgte33_outside_cons_areas <- 
    mask(r_protein_combined_kg_perpix,
        SI_gte_33) |> 
    mask(reality_check_mask)
  #global(protein_baseline_SIgte33_outside_cons_areas, "sum", na.rm=T)/1e9 #  203.8907
  # originally, there is 204 MMT protein in these areas
  # plot(ifel(protein_baseline_SIgte33_outside_cons_areas > 0, 1, NA),
  #      main = "Areas where shifts are viable")
  energy_baseline_SIgte33_outside_cons_areas <- # nutrients maintained!
      mask(r_energy_combined_MM_perpix,
          SI_gte_33) |>
      mask(reality_check_mask)         
  #global(energy_baseline_SIgte33_outside_cons_areas*1e6, "sum", na.rm=T)/1e12 #  5961.572 trillion kcals originally in these regions
  # AlltoCL protein and energy outside conservation areas
  # protein
  protein_AlltoCL_SIgte33_outside_consareas <-
    # if mod, high or very high potential classes in AlltoCL scenario,
    # this is the same as "new" protein values
    ifel(AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas %in% 
          c(1, 777, 10000),
        # use AlltoCL protein values
        r_crop_prot_when_alltoCL_kg_perpix,
        # otherwise, use 'no pot' protein values that are outside SI33&cons areas
        # AND nutr balance is maintained
        # i.e., this is original protein on regions where conversion is not realistic
        mask(r_protein_combined_kg_perpix, 
              protein_baseline_SIgte33_outside_cons_areas) 
        ) # use original protein values that are masked to SIgte33 areas outside cons areas and to areas where nutrient balance is maintained
  #global(protein_AlltoCL_SIgte33_outside_consareas, "sum", na.rm=T)/1e9 # 285.9638 
  # 285.9638		/   203.8907 # shift ratio 1.4
  # energy
  energy_AlltoCL_SIgte33_outside_consareas <-
    ifel(AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas %in% 
          c(1, 777, 10000),
        r_crop_kcal_when_alltoCL_MM_perpix,
        mask(r_energy_combined_MM_perpix,
              energy_baseline_SIgte33_outside_cons_areas))
  #global(energy_AlltoCL_SIgte33_outside_consareas*1e6, "sum", na.rm=T)/1e12 # 7957
  # 7956.772	/ 5961.572 # 1.33
  df_fig4_table_SIgte33_realitycheck <- data.frame(
    protein_baseline = 
      pull(global(r_protein_combined_kg_perpix, "sum", na.rm=T)/1e9),
    energy_baseline =
      pull(global(r_energy_combined_MM_perpix*1e6, "sum", na.rm=T)/1e12),
    protein_baseline_SIgte33_outside_cons_areas = 
      pull(global(protein_baseline_SIgte33_outside_cons_areas, "sum", na.rm=T)/1e9),
    energy_baseline_SIgte33_outside_cons_areas =
      pull(global(energy_baseline_SIgte33_outside_cons_areas*1e6, "sum",
                  na.rm=T)/1e12),
    protein_AlltoCL_SIgte33_outside_consareas =
      pull(global(protein_AlltoCL_SIgte33_outside_consareas, "sum", na.rm=T)/1e9),
    energy_AlltoCL_SIgte33_outside_consareas =
      pull(global(energy_AlltoCL_SIgte33_outside_consareas*1e6, "sum",na.rm=T)/1e12)) |> 
    mutate(
      extra_protein_SIgte33_outside_consareas =
        protein_AlltoCL_SIgte33_outside_consareas -
        protein_baseline_SIgte33_outside_cons_areas,
      extra_energy_SIgte33_outside_consareas =
        energy_AlltoCL_SIgte33_outside_consareas - 
        energy_baseline_SIgte33_outside_cons_areas,
      shift_protein_SIgte33_outside_consareas = 
        (protein_baseline + extra_protein_SIgte33_outside_consareas) /
        protein_baseline,
      shift_energy_SIgte33_outside_consareas =
        (energy_baseline + extra_energy_SIgte33_outside_consareas) / 
        energy_baseline) |> 
    round(digits = 3)

  # ----- Extra GHG constraint applied on top of nutrients + SI33 + cons -----
  # Correct accounting:
  #   global baseline + (AllToCL production in selected pixels - baseline production in same selected pixels)
  # where selected pixels = AllToCL classes under nutrients + SI33 + cons + GHG-ok.

  # 1) Final selected conversion pixels:
  #    AllToCL classes after nutrients + SI33 + conservation, intersected with GHG-ok.
  mask_AlltoCL_SI33_cons <- ifel(
    AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas %in% c(1, 777, 10000),
    1,
    NA
  )

  mask_AlltoCL_SI33_cons_GHG <- mask(mask_AlltoCL_SI33_cons, ghg_ok)
  names(mask_AlltoCL_SI33_cons_GHG) <- "mask_AlltoCL_SI33_cons_GHG"

  # 2) Baseline production ONLY in the same selected pixels
  protein_baseline_SI33_cons_GHG_selected <- mask(
    r_protein_combined_kg_perpix,
    mask_AlltoCL_SI33_cons_GHG
  )

  energy_baseline_SI33_cons_GHG_selected <- mask(
    r_energy_combined_MM_perpix,
    mask_AlltoCL_SI33_cons_GHG
  )

  # 3) New AllToCL production ONLY in the same selected pixels
  protein_AlltoCL_SI33_cons_GHG_selected <- mask(
    r_crop_prot_when_alltoCL_kg_perpix,
    mask_AlltoCL_SI33_cons_GHG
  )

  energy_AlltoCL_SI33_cons_GHG_selected <- mask(
    r_crop_kcal_when_alltoCL_MM_perpix,
    mask_AlltoCL_SI33_cons_GHG
  )

  # 4) Summaries:
  #    Add only the delta from the selected pixels to the global baseline.
  df_fig4_table_SIgte33_realitycheck_GHG <- data.frame(
    protein_baseline = pull(global(r_protein_combined_kg_perpix, "sum", na.rm = TRUE) / 1e9),
    energy_baseline  = pull(global(r_energy_combined_MM_perpix * 1e6, "sum", na.rm = TRUE) / 1e12),

    protein_baseline_SI33_cons_GHG_selected =
      pull(global(protein_baseline_SI33_cons_GHG_selected, "sum", na.rm = TRUE) / 1e9),
    energy_baseline_SI33_cons_GHG_selected =
      pull(global(energy_baseline_SI33_cons_GHG_selected * 1e6, "sum", na.rm = TRUE) / 1e12),

    protein_AlltoCL_SI33_cons_GHG_selected =
      pull(global(protein_AlltoCL_SI33_cons_GHG_selected, "sum", na.rm = TRUE) / 1e9),
    energy_AlltoCL_SI33_cons_GHG_selected =
      pull(global(energy_AlltoCL_SI33_cons_GHG_selected * 1e6, "sum", na.rm = TRUE) / 1e12)
  ) |>
    mutate(
      extra_protein_SI33_cons_GHG =
        protein_AlltoCL_SI33_cons_GHG_selected -
        protein_baseline_SI33_cons_GHG_selected,

      extra_energy_SI33_cons_GHG =
        energy_AlltoCL_SI33_cons_GHG_selected -
        energy_baseline_SI33_cons_GHG_selected,

      protein_new_global_SI33_cons_GHG =
        protein_baseline + extra_protein_SI33_cons_GHG,

      energy_new_global_SI33_cons_GHG =
        energy_baseline + extra_energy_SI33_cons_GHG,

      shift_protein_SI33_conserv_areas_GHG =
        protein_new_global_SI33_cons_GHG / protein_baseline,

      shift_energy_SI33_conserv_areas_GHG =
        energy_new_global_SI33_cons_GHG / energy_baseline
    ) |>
    round(digits = 3)

  # Store into the same object your results list already reads
  df_fig4_table_SIgte33_realitycheck$shift_protein_SI33_conserv_areas_GHG <-
    df_fig4_table_SIgte33_realitycheck_GHG$shift_protein_SI33_conserv_areas_GHG

  df_fig4_table_SIgte33_realitycheck$shift_energy_SI33_conserv_areas_GHG <-
    df_fig4_table_SIgte33_realitycheck_GHG$shift_energy_SI33_conserv_areas_GHG




# end of code 11

  
  
  # --- collect results --- (add new mask results to this list)
  results[[i]] <- list(
    iter                     = i,
    shift_protein_noconstr   = df_fig4_table_noconstraints$shift_protein,
    shift_energy_noconstr    = df_fig4_table_noconstraints$shift_energy,
    shift_protein_nutr       = df_fig4_table_nomask$shift_protein,
    shift_energy_nutr        = df_fig4_table_nomask$shift_energy,
    shift_protein_SI33       = df_fig4_table_SIgte33$shift_protein_SIgte33,
    shift_energy_SI33        = df_fig4_table_SIgte33$shift_energy_SIgte33,
    shift_protein_SI33_cons  = df_fig4_table_SIgte33_realitycheck$shift_protein_SIgte33_outside_consareas,
    shift_energy_SI33_cons   = df_fig4_table_SIgte33_realitycheck$shift_energy_SIgte33_outside_consareas,
    shift_protein_SI33_cons_GHG = df_fig4_table_SIgte33_realitycheck$shift_protein_SI33_conserv_areas_GHG,
    shift_energy_SI33_cons_GHG  = df_fig4_table_SIgte33_realitycheck$shift_energy_SI33_conserv_areas_GHG
 )
  
  
  
  #memory help
    # clean up ALL intermediate rasters at end of each iteration
  suppressWarnings(rm(list = intersect(ls(), c(
    "r_agb_prot_when_alltoGL_kg_perpix", "j_agb", "r_crop_prot_when_alltoCL_kg_perpix",
    "r_agb_kcal_when_alltoGL_MM_perpix", "r_crop_kcal_when_alltoCL_MM_perpix",
    "protein_change_AlltoCL", "kcal_change_AlltoCL",
    "protein_change_AlltoGL", "kcal_change_AlltoGL",
    "protein_change_AlltoCL_recoded", "kcal_change_AlltoCL_recoded",
    "protein_change_AlltoGL_recoded", "kcal_change_AlltoGL_recoded",
    "protein_and_kcal_AlltoCL_recoded", "protein_and_kcal_AlltoCL_recoded_fixed",
    "protein_and_kcal_AlltoGL_recoded", "protein_and_kcal_AlltoGL_recoded_fixed",
    "protein_and_kcal_AlltoCL_recoded_fixed_21nutrients_not_decreasing",
    "protein_and_kcal_AlltoGL_recoded_fixed_21nutrients_not_decreasing",
    "AlltoCL_AlltoGL_combined_nutrients_considered",
    "AlltoCL_AlltoGL_combined_nutrients_considered_recode",
    "AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33",
    "AlltoCL_AlltoGL_combined_nutrients_conserv_areas",
    "AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas",
    "r_crop_prot_when_alltoCL_kg_perpix_class1",
    "r_crop_prot_when_alltoCL_kg_perpix_class777",
    "r_crop_prot_when_alltoCL_kg_perpix_class10000",
    "r_agb_prot_when_alltoGL_kg_perpix_class7",
    "r_agb_prot_when_alltoGL_kg_perpix_class11",
    "r_agb_prot_when_alltoGL_kg_perpix_class13",
    "r_new_protein_production_kg_perpix",
    "r_origprot_for_nopot_regions_kg_perpix",
    "r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix",
    "r_origprot_for_nopot_regions_new_prot_for_others_kg_perpix_SI33",
    "r_orig_plus_new_prot_SIgte33_realitycheck_kg_perpix",
    "protein_AlltoCL", "energy_AlltoCL", "protein_AlltoGL", "energy_AlltoGL",
    "protein_AlltoCL_noconstraints", "energy_AlltoCL_noconstraints",
    "protein_baseline_SIgte33", "energy_baseline_SIgte33",
    "protein_AlltoCL_SIgte33", "energy_AlltoCL_SIgte33",
    "protein_baseline_SIgte33_outside_cons_areas",
    "energy_baseline_SIgte33_outside_cons_areas",
    "protein_AlltoCL_SIgte33_outside_consareas",
    "energy_AlltoCL_SIgte33_outside_consareas",
    "r_protein_combined_kg_perpix", "r_energy_combined_MM_perpix",
    "r_agb_prot_existing_plus_new_areas_kg_ha",
    "r_crop_prot_existing_plus_new_areas_kg_ha",
    "r_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas",
    "r_crop_kcal_existing_plus_new_areas_MM_ha",
    "r_protein_combined_kg_perpix", "r_energy_combined_MM_perpix",
    "r_comparison_protein_iter", "r_comparison_energy_iter"
    # "AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas_GHG",
    # "protein_baseline_SI33_cons_GHG",
    # "energy_baseline_SI33_cons_GHG",
    # "protein_AlltoCL_SI33_conserv_areas_GHG",
    # "energy_AlltoCL_SI33_conserv_areas_GHG"
  ))))
  tmpFiles(remove = TRUE)  # clear terra temp files
  gc()
}

# --- summarise ---
results_df <- bind_rows(results)

summarise_boost_median <- function(x, label) {
  cat(sprintf("%-55s median = %+.1f%%  [90%% CI: %+.1f%% – %+.1f%%]\n",
    label,
    (median(x, na.rm = TRUE) - 1) * 100,
    (quantile(x, 0.05, na.rm = TRUE) - 1) * 100,
    (quantile(x, 0.95, na.rm = TRUE) - 1) * 100))
}



cat("\n=== Monte Carlo results (n =", n_iter, ") ===\n")
summarise_boost_median(results_df$shift_protein_noconstr,  "Protein – no constraints:")
summarise_boost_median(results_df$shift_energy_noconstr,   "Energy  – no constraints:")
summarise_boost_median(results_df$shift_protein_nutr,      "Protein – nutrients only:")
summarise_boost_median(results_df$shift_energy_nutr,       "Energy  – nutrients only:")
summarise_boost_median(results_df$shift_protein_SI33,      "Protein – nutrients + SI33:")
summarise_boost_median(results_df$shift_energy_SI33,       "Energy  – nutrients + SI33:")
summarise_boost_median(results_df$shift_protein_SI33_cons, "Protein – nutrients + SI33 + cons:")
summarise_boost_median(results_df$shift_energy_SI33_cons,  "Energy  – nutrients + SI33 + cons:")
summarise_boost_median(results_df$shift_protein_SI33_cons_GHG, "Protein – nutrients + SI33 + cons + GHG:")
summarise_boost_median(results_df$shift_energy_SI33_cons_GHG,  "Energy  – nutrients + SI33 + cons + GHG:")


# (for mean print)
summarise_boost_mean <- function(x, label) {
  cat(sprintf("%-55s mean = %+.1f%%  [90%% CI: %+.1f%% – %+.1f%%]\n",
    label,
    (mean(x, na.rm = TRUE) - 1) * 100,
    (quantile(x, 0.05, na.rm = TRUE) - 1) * 100,
    (quantile(x, 0.95, na.rm = TRUE) - 1) * 100))
}
  
#do the same output print as above but instead of median, we do mean (and the 90%CI)
cat("\n=== Monte Carlo results (n =", n_iter, ") – using mean instead of median ===\n")
summarise_boost_mean(results_df$shift_protein_noconstr,  "Protein – no constraints:")
summarise_boost_mean(results_df$shift_energy_noconstr,   "Energy  – no constraints:")
summarise_boost_mean(results_df$shift_protein_nutr,      "Protein – nutrients only:")
summarise_boost_mean(results_df$shift_energy_nutr,       "Energy  – nutrients only:")
summarise_boost_mean(results_df$shift_protein_SI33,      "Protein – nutrients + SI33:")
summarise_boost_mean(results_df$shift_energy_SI33,       "Energy  – nutrients + SI33:")
summarise_boost_mean(results_df$shift_protein_SI33_cons, "Protein –  nutrients + SI33 + cons:")
summarise_boost_mean(results_df$shift_energy_SI33_cons,  "Energy – nutrients + SI33 + cons:")
summarise_boost_mean(results_df$shift_protein_SI33_cons_GHG, "Protein – nutrients + SI33 + cons + GHG:")
summarise_boost_mean(results_df$shift_energy_SI33_cons_GHG,  "Energy  – nutrients + SI33 + cons + GHG:")















# === Monte Carlo results (n = 1000 ) ===
# > summarise_boost_median(results_df$shift_protein_noconstr,  "Protein – no constraints:")
# Protein – no constraints:                             median = +109.3%  [90% CI: +73.7% – +149.4%]
# > summarise_boost_median(results_df$shift_energy_noconstr,   "Energy  – no constraints:")
# Energy  – no constraints:                             median = +105.6%  [90% CI: +69.4% – +142.2%]
# > summarise_boost_median(results_df$shift_protein_nutr,      "Protein – nutrients only:")
# Protein – nutrients only:                             median = +88.0%  [90% CI: +66.1% – +117.6%]
# > summarise_boost_median(results_df$shift_energy_nutr,       "Energy  – nutrients only:")
# Energy  – nutrients only:                             median = +87.1%  [90% CI: +66.2% – +108.2%]
# > summarise_boost_median(results_df$shift_protein_SI33,      "Protein – nutrients + SI33:")
# Protein – nutrients + SI33:                           median = +52.2%  [90% CI: +38.4% – +71.9%]
# > summarise_boost_median(results_df$shift_energy_SI33,       "Energy  – nutrients + SI33:")
# Energy  – nutrients + SI33:                           median = +50.5%  [90% CI: +37.4% – +64.0%]
# > summarise_boost_median(results_df$shift_protein_SI33_cons, "Protein – nutrients + SI33 + cons:")
# Protein – nutrients + SI33 + cons:                    median = +20.7%  [90% CI: +15.1% – +28.5%]
# > summarise_boost_median(results_df$shift_energy_SI33_cons,  "Energy  – nutrients + SI33 + cons:")
# Energy  – nutrients + SI33 + cons:                    median = +21.6%  [90% CI: +15.8% – +27.6%]
# > summarise_boost_median(results_df$shift_protein_SI33_cons_GHG, "Protein – nutrients + SI33 + cons + GHG:")
# Protein – nutrients + SI33 + cons + GHG:              median = +19.6%  [90% CI: +14.4% – +27.0%]
# > summarise_boost_median(results_df$shift_energy_SI33_cons_GHG,  "Energy  – nutrients + SI33 + cons + GHG:")
# Energy  – nutrients + SI33 + cons + GHG:              median = +20.3%  [90% CI: +14.9% – +25.8%]



# === Monte Carlo results (n = 1000 ) – using mean instead of median ===
# > summarise_boost_mean(results_df$shift_protein_noconstr,  "Protein – no constraints:")
# Protein – no constraints:                             mean = +110.3%  [90% CI: +73.7% – +149.4%]
# > summarise_boost_mean(results_df$shift_energy_noconstr,   "Energy  – no constraints:")
# Energy  – no constraints:                             mean = +106.0%  [90% CI: +69.4% – +142.2%]
# > summarise_boost_mean(results_df$shift_protein_nutr,      "Protein – nutrients only:")
# Protein – nutrients only:                             mean = +89.6%  [90% CI: +66.1% – +117.6%]
# > summarise_boost_mean(results_df$shift_energy_nutr,       "Energy  – nutrients only:")
# Energy  – nutrients only:                             mean = +87.4%  [90% CI: +66.2% – +108.2%]
# > summarise_boost_mean(results_df$shift_protein_SI33,      "Protein – nutrients + SI33:")
# Protein – nutrients + SI33:                           mean = +53.4%  [90% CI: +38.4% – +71.9%]
# > summarise_boost_mean(results_df$shift_energy_SI33,       "Energy  – nutrients + SI33:")
# Energy  – nutrients + SI33:                           mean = +50.8%  [90% CI: +37.4% – +64.0%]
# > summarise_boost_mean(results_df$shift_protein_SI33_cons, "Protein –  nutrients + SI33 + cons:")
# Protein –  nutrients + SI33 + cons:                   mean = +21.1%  [90% CI: +15.1% – +28.5%]
# > summarise_boost_mean(results_df$shift_energy_SI33_cons,  "Energy – nutrients + SI33 + cons:")
# Energy – nutrients + SI33 + cons:                     mean = +21.7%  [90% CI: +15.8% – +27.6%]
# > summarise_boost_mean(results_df$shift_protein_SI33_cons_GHG, "Protein – nutrients + SI33 + cons + GHG:")
# Protein – nutrients + SI33 + cons + GHG:              mean = +20.1%  [90% CI: +14.4% – +27.0%]
# > summarise_boost_mean(results_df$shift_energy_SI33_cons_GHG,  "Energy  – nutrients + SI33 + cons + GHG:")
# Energy  – nutrients + SI33 + cons + GHG:              mean = +20.4%  [90% CI: +14.9% – +25.8%]