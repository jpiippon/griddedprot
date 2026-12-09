

# Get intermediate data

# palettes
pal_npp <- scico(n = 5,begin = 0.6, end = 1, palette = "corkO")
pal_agb <- scico(n = 6, palette = "bamako", direction = -1)
pal_protein_lajolla <- scico(n = 6, palette = "lajolla", begin = 0.15, end = 1, direction = -1) # previously ended 0.85
pal_share_nuuk <- scico(n = 7, palette = "nuuk",  direction = -1) 
pal_fcr <- scico(n = 6, palette = "tokyo", direction = -1)
pal_lur <- scico(n =4, palette = "imola", direction = -1) 
pal_cv <-  scico(n = 6, palette = "nuuk", direction = -1)

# test
pal_protein_test <- 
  c("#66c2a5", "#a6d854", "#fee08b", "#fdae61", "#f46d43", "#d53e4f")


gc()

# ---------------------------------------------------------------- crops
# Crop production areas
r_physical_areas_ha_perpix <-
  here("Data", "Intermediate_input","r_physical_areas_ha_perpix.tif") |> 
  rast() # 27 different crops

r_physical_areas_crops_sum_ha_perpix <-
  here("Data", "Intermediate_input","r_physical_areas_crops_sum_ha_perpix.tif") %>% 
  rast()


# Crop total yields
r_global_production_crops_sum_kg_ha <-
  here("Data", "Intermediate_input","r_global_production_crops_sum_kg_ha.tif") %>% 
  rast()

# Crop protein 
r_prot_allcrops_sum_mt_perpix <- here("Data", "Intermediate_input","protein_production_27crops_sum_mt_perpix.tif") %>%
  rast() 

r_prot_allcrops_sum_kg_ha <- here("Data", "Intermediate_input","protein_production_27crops_sum_kg_ha.tif") %>%
  rast()


# ---------------------------------------------------------------- livestock
# Livestock protein 
r_protein_from_AGB_kg_perpix <- here("Data", "Intermediate_input","r_protein_from_AGB_kg_perpix.tif") %>% rast() 

r_protein_from_AGB_kg_ha <- here("Data", "Intermediate_input","r_protein_from_AGB_kg_ha.tif") %>% rast() 



# ------------------------------------------------------------------- fractions
# Fraction of crops in a cell
r_fraction_cl <-
  here("Data", "Intermediate_input","r_fraction_cl_with_27_spamcrops.tif") %>% 
  rast()
r_fraction_cl[r_fraction_cl >1] <- 1
r_fraction_cl_0toNA <- classify(r_fraction_cl, cbind(0,NA))
r_fraction_cl_NAto0 <- classify(r_fraction_cl, cbind(NA,0))


r_fraction_gl <- 
  here("Data", "Input", "HYDE", "HYDE3.3", "output", # NO Corn Belt
       "r_fraction_hyde_grazing_lands_masked_to_MODIS_IGBP_areas_0toNA.tif") %>%   #### changed  was HYDE area only
  rast()

  # these should be in the actual 5 and 6 scripts
r_fraction_gl[r_fraction_gl >1] <- 1
r_fraction_gl_0toNA <- classify(r_fraction_gl, cbind(0,NA))
r_fraction_gl_NAto0 <- classify(r_fraction_gl, cbind(NA,0))

r_fraction_gl_cl_total <- r_fraction_gl_NAto0 + r_fraction_cl_NAto0 # cannot be over 1!
r_fraction_gl_cl_total[r_fraction_gl_cl_total>1] <- 1
r_fraction_gl_cl_total_NAto0 <- classify(r_fraction_gl_cl_total, cbind(NA,0)) # totally same as above!
r_fraction_gl_cl_total_0toNA <- classify(r_fraction_gl_cl_total, cbind(0,NA))


# additional masks
r_cl_outside_gl <- 
  mask(r_fraction_cl_0toNA, r_fraction_gl_0toNA, inverse = T)

r_gl_outside_cl <- 
  mask(r_fraction_gl_0toNA, r_fraction_cl_0toNA, inverse = T)



# --------------------------------------------------------- Suitability indices
SI_5arcmin <- 
  here("Data", "Input", "Zabel Suitability", "output",
       "SI_5arcmin_overall_suitability_subset1to17_2010-2039_rcp8p5_rainfed.tif") |> 
  rast()

# Create a vector of threshold values from 0 to 99
threshold_values <- 0:99


# ----------------------------------------------------------- 7 comparisons / combined protein
r_protein_combined_kg_ha <- here("Data", "Intermediate_input", "r_protein_combined_kg_ha.tif") %>%
  rast()

r_protein_combined_kg_perpix <- 
  here("Data", "Intermediate_input", "r_protein_combined_kg_perpix.tif") %>% 
  rast()

r_share_of_total_protein_livestock <- here("Data", "Intermediate_input", "r_share_of_total_protein_livestock.tif") %>%
  rast()


# ------------------------------------------ # yields outside current prod areas

r_avg_protein_from_GAEZ_grasses_kg_ha_on_cl_outside_gl <- # v5 version
  here("Data", "Intermediate_input", "avg_protein_from_GAEZ_v5_and_LPJ_grasses_kg_ha_on_cl_outside_gl.tif") %>% 
  rast()


r_agb_prot_existing_plus_new_areas_kg_ha <- # v5 version
  here("Data", "Intermediate_input", "r_v5_agb_prot_existing_plus_new_areas_kg_ha.tif") %>% 
  rast()

r_gaez_estimate_attn_total_protein_yield_relevant_areas_kg_ha <-
  here("Data", "Intermediate_input", # CROPS! v5 version
       "r_gaez_v5_estimate_attn_total_protein_yield_relevant_areas_kg_ha_Rnew.tif") |> 
  rast()

r_gaez_estimate_attn_total_protein_yield_relevant_areas_kg_perpix <-
  here("Data", "Intermediate_input", # CROPS! v5 version
       "r_gaez_v5_estimate_attn_total_protein_yield_relevant_areas_kg_perpix_Rnew.tif") |> 
  rast()

r_crop_prot_existing_plus_new_areas_kg_ha <- # v5 version
  here("Data", "Intermediate_input", 
       "r_v5_crop_prot_existing_plus_new_areas_kg_ha_Rnew.tif") %>% 
  rast()

r_crop_prot_existing_plus_new_areas_kg_perpix <- # v5 version
  here("Data", "Intermediate_input",
       "r_v5_crop_prot_existing_plus_new_areas_kg_perpix_Rnew.tif") |> 
  rast()


# ------------------------------------------------------------------- LUR
r_LUR_protein <- 
  here("Data", "Intermediate_input","v5_LUR_protein_Rnew.tif") %>%
  rast()

r_LUR_energy <- 
  here("Data", "Intermediate_input","v5_LUR_energy_Rnew.tif") %>%
  rast()



pal_lur <- scico(n =4, palette = "imola", direction = -1) 
# 
pal_lur_inc_grey <- c("#A0A0A0", pal_lur) # add grey to -999 values
# 




################################################################# KCAL
r_kcal_from_AGB_MM_perpix_mean <- 
  here("Data", "Intermediate_input",
       "r_kcal_from_AGB_MM_perpix_mean.tif") |> 
  rast()

r_kcal_allcrops_sum_MM_perpix <-
  here("Data", "Intermediate_input",
       "kcal_production_of27crops_sum_MMkcal_perpix.tif") |>
  rast()

r_energy_combined_MM_perpix <-
  here("Data", "Intermediate_input",
       "r_energy_combined_MM_perpix.tif") |>
  rast()

r_crop_kcal_existing_plus_new_areas_MM_perpix <- # v5 version
  here("Data", "Intermediate_input",
       "r_v5_crop_kcal_existing_plus_new_areas_MM_perpix_Rnew.tif") |> 
  rast()

# per ha
r_kcal_allcrops_sum_MM_ha <- # CROPS
  here("Data", "Intermediate_input",
       "kcal_production_of27crops_sum_MMkcal_ha.tif") |>
  rast()

r_kcal_from_AGB_MM_ha <- # AGB
  here("Data", "Intermediate_input","r_kcal_from_AGB_MM_ha.tif") |> 
  rast()



r_crop_kcal_existing_plus_new_areas_MM_ha <- # v5 version
  here("Data", "Intermediate_input",
       "r_v5_crop_kcal_existing_plus_new_areas_MM_ha_Rnew.tif") |> 
  rast()

r_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas <- # v5 version
  here("Data", "Intermediate_input",
       "r_v5_kcal_from_AGB_MM_perha_gaez_mean_existing_plus_newareas.tif") |> 
  rast()

# combined energy kcal
r_share_of_total_energy_livestock <-
  here("Data", "Intermediate_input",
       "r_share_of_total_energy_livestock.tif") |>
  rast()

r_energy_combined_MM_ha <-
  here("Data", "Intermediate_input",
       "r_energy_combined_MM_ha.tif") |>
  rast()


# --------------------------------------- Nutrients 
r_nutrients_g_perpix_combined <- 
  here("Data", "Intermediate_input", 
       "r_nutrients_g_perpix_combined.tif") |> 
  rast()

r_nutrient_yield_change_between_existing_to_AlltoGL_recoded_sum_gte21 <-
  here("Data", "Intermediate_input",
       "r_nutrient_yield_change_between_existing_to_AlltoGL_recoded_sum_gte21.tif") |> rast()

r_nutrient_yield_change_between_existing_to_AlltoCL_recoded_sum_gte21 <-
  here("Data", "Intermediate_input",
       "r_nutrient_yield_change_between_existing_to_AlltoCL_recoded_sum_gte21.tif") |> rast()



# ---------------------------------------- shifts  (v5 versions)
protein_and_kcal_AlltoCL_recoded_fixed <- 
  here("Data", "Intermediate_input", "v5_protein_and_kcal_AlltoCL_recoded_fixed_Rnew.tif") |> 
  rast()

protein_and_kcal_AlltoGL_recoded_fixed <-
  here("Data", "Intermediate_input", "v5_protein_and_kcal_AlltoGL_recoded_fixed_Rnew.tif") |> 
  rast()

AlltoCL_AlltoGL_combined_nutrients_considered_recode <- # v5 version
  here("Data", "Intermediate_input", "v5_AlltoCL_AlltoGL_combined_nutrients_considered_recode_Rnew.tif") |> 
  rast()

AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33 <- # v5 version
  here("Data", "Intermediate_input",
       "v5_AlltoCL_AlltoGL_combined_nutrients_considered_recode_SI33_Rnew.tif") |> 
  rast()

AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas <- # v5 version
  here("Data", "Intermediate_input",
       "v5_AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas_Rnew.tif") |> 
  rast()

AlltoCL_AlltoGL_combined_nutrients_S133_conserv_areas_GHG <- here("Data", "Intermediate_input", "v5_AlltoCL_AlltoGL_combined_nutrients_SI33_conserv_areas_GHG_Rnew.tif") |> #made it from raster given by matti
  rast()

# Priority conservation areas
r_areas_where_conversion_not_realistic_combined_5arcmin <-
  rast(here("Data", "Intermediate_input",
            "areas_where_conversion_not_realistic_glclareas_5arcmin.tif"))


#digestibility factors  (percentages computed in script 9)
livestockProt_digestibility <- 94.33333
plant_digestibility <- 84.45


 