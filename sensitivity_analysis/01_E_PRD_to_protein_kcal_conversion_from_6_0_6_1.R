# ------------------------------------------------------------------------------
# 2026-04-22 MY
# Script: 01_E_PRD_to_protein_kcal_conversion_from_6_0_6_1.R
#
# Description:
# This script generates two sets of rasters for each crop in the SPAM/FAOSTAT mapping:
#   1. Crop protein fraction rasters: Each cell contains the country- and crop-specific
#      protein fraction, derived from FAOSTAT Food Balance Sheets. If a country has missing
#      data for a crop, the world average protein fraction for that crop is used as a fallback.
#   2. Kcal factor rasters: Each cell contains the number of kilocalories in 1 kg of protein
#      for that crop and country, again using FAOSTAT data with world average fallback.
#
# The output is a set of rasters (one per crop) for both protein fraction and kcal factor,
# suitable for converting crop production to protein and protein to energy (kcal).
# ------------------------------------------------------------------------------

# --- Load required packages ---
library(dplyr)
library(tidyr)
library(terra)

# --- Set output directory for rasters and CSV ---
mytempdir <- "/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/02_crop_protein_fraction_rasters"
if (!dir.exists(mytempdir)) dir.create(mytempdir, recursive = TRUE)
mytempdir2 <- "/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/02_crop_kcal_factor_rasters"
if (!dir.exists(mytempdir2)) dir.create(mytempdir2, recursive = TRUE)

# --- Load country code raster ---
# Each cell value is a FAO Area.Code
cntry_raster <- rast("/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/clone_article_griddedprot/Data/myIntermediate2/cntry_raster.tif")

# --- Load and process FAOSTAT Food Balance Sheets data ---
foodBalanceSheets_semiraw <- read.csv("/Users/myliheik/Documents/projektit/2025-Water-Food-Futures/Piipponen/article_griddedprot/Data/Input/faostat/FoodBalanceSheets_E_All_Data_NOFLAG.csv") %>%
  dplyr::select(-Element.Code, -Unit, -c(Y2010:Y2019), -c(Y2021))

my_itemlist_fao <- c(
  "Wheat and products", "Rice and products","Maize and products",
  "Barley and products", "Millet and products", "Sorghum and products",
  "Cereals, Other", "Potatoes and products", "Sweet potatoes",
  "Yams", "Cassava and products", "Roots, Other",  
  "Beans", "Peas", "Pulses, Other and products",
  "Soyabeans","Groundnuts", "Coconuts - Incl Copra",
  "Bananas", "Plantains", "Fruits, other", "Vegetables"
)
my_elementlist_fao <- c(
  "Production","Food supply quantity (kg/capita/yr)",
  "Food supply (kcal/capita/day)", "Protein supply quantity (g/capita/day)"
)

# Filter and reshape data to wide format
fbs_crops <- foodBalanceSheets_semiraw %>%
  filter(Item %in% my_itemlist_fao, Element %in% my_elementlist_fao)
fbs_crops_wide <- fbs_crops %>%
  pivot_wider(names_from = Element, values_from = Y2020) %>%
  rename(prod_1000mt = "Production",
         supply.KgCapYr = "Food supply quantity (kg/capita/yr)",
         supply.KcalCapD = "Food supply (kcal/capita/day)",
         prot.gCapD = "Protein supply quantity (g/capita/day)") %>%
  mutate(spamname = case_when(
    Item == "Wheat and products" ~ "WHEA",
    Item == "Rice and products"  ~ "RICE",
    Item == "Barley and products" ~ "BARL",
    Item == "Maize and products" ~ "MAIZ",
    Item == "Millet and products"  ~ "PMIL",
    Item == "Sorghum and products"  ~ "SORG",
    Item == "Cereals, Other"   ~ "OCER",
    Item == "Potatoes and products" ~ "POTA",
    Item == "Sweet potatoes"  ~ "SWPO",
    Item == "Yams"  ~ "YAMS",
    Item == "Cassava and products"   ~ "CASS",
    Item == "Roots, Other"  ~ "ORTS",
    Item == "Beans"  ~ "BEAN",
    Item == "Pulses, Other and products"  ~ "CHIC",
    Item == "Soyabeans"  ~ "SOYB",
    Item == "Groundnuts"   ~ "GROU",
    Item == "Coconuts - Incl Copra"  ~ "CNUT",
    Item == "Bananas"  ~ "BANA",
    Item == "Plantains"  ~ "PLNT",
    Item == "Fruits, other"  ~ "TROF",
    Item == "Vegetables"  ~ "VEGE"
  ))

# Add additional rows for crops that map to multiple spamnames
additional_rows <- list(
  fbs_crops_wide %>% filter(Item == "Millet and products") %>% mutate(spamname = "MILL"),
  fbs_crops_wide %>% filter(Item == "Pulses, Other and products") %>% mutate(spamname = "COWP"),
  fbs_crops_wide %>% filter(Item == "Pulses, Other and products") %>% mutate(spamname = "PIGE"),
  fbs_crops_wide %>% filter(Item == "Pulses, Other and products") %>% mutate(spamname = "OPUL"),
  fbs_crops_wide %>% filter(Item == "Pulses, Other and products") %>% mutate(spamname = "LENT"),
  fbs_crops_wide %>% filter(Item == "Fruits, other") %>% mutate(spamname = "TEMF")
)
fbs_crops_wide <- fbs_crops_wide %>% bind_rows(additional_rows)

# Calculate protein fraction for each crop-country
fbs_crops_wide <- fbs_crops_wide %>%
  mutate(
    protein_fraction = (prot.gCapD * 365 / 1000) / supply.KgCapYr,
    kcalPerKg = (supply.KcalCapD * 365) / supply.KgCapYr,
    one_kg_prot_to_kcal = (supply.KcalCapD / prot.gCapD) * 1000
  ) |>
  mutate_all(function(x) ifelse(is.nan(x) | is.infinite(x), NA, x))

# --- Fill missing nutrient values for each crop using world average ---
mylist_spamnames <- c(
  "WHEA", "RICE", "BARL", "MAIZ", "PMIL",
  "MILL","SORG",  "OCER", "CASS", "POTA",
  "SWPO", "YAMS", "ORTS", "BEAN", "CHIC",
  "COWP", "PIGE", "OPUL", "LENT", "SOYB",
  "GROU", "CNUT", "BANA", "PLNT", "TROF", 
  "TEMF", "VEGE"
)

f_fill_missing_nutritient_values_crops <- function(cropname_mapspam) {
  # Pull world averages for this crop
  protein_fraction_spamcrop <- fbs_crops_wide %>%
    filter(spamname == cropname_mapspam, Area == "World") %>%
    pull(protein_fraction)
  KcalPerKg_spamcrop <- fbs_crops_wide %>%
    filter(spamname == cropname_mapspam, Area == "World") %>%
    pull(kcalPerKg)
  one_kg_prot_to_kcal_spamcrop <- fbs_crops_wide %>%
    filter(spamname == cropname_mapspam, Area == "World") %>%
    pull(one_kg_prot_to_kcal)

  # Fill missing values with world averages
  fbs_crops_wide_filled <- fbs_crops_wide %>%
    filter(spamname == cropname_mapspam) %>%
    mutate(
      protein_fraction = ifelse(is.na(protein_fraction) | protein_fraction == 0,
                               protein_fraction_spamcrop, protein_fraction),
      kcalPerKg = ifelse(is.na(kcalPerKg) | kcalPerKg == 0,
                         KcalPerKg_spamcrop, kcalPerKg),
      one_kg_prot_to_kcal = ifelse(is.na(one_kg_prot_to_kcal) | one_kg_prot_to_kcal == 0,
                                   one_kg_prot_to_kcal_spamcrop, one_kg_prot_to_kcal)
    )
  return(fbs_crops_wide_filled)
}
fbs_crops_wide_filled_list <- lapply(mylist_spamnames, f_fill_missing_nutritient_values_crops)
fbs_crops_wide_filled <- bind_rows(fbs_crops_wide_filled_list)

# --- Generate and save protein fraction rasters for each crop ---
fallback_protein_fraction <- c()  # Store fallback values for CSV

for (cropname_mapspam in mylist_spamnames) {
  # Get mapping of FAO Area.Code to protein fraction for this crop
  faoid_and_prot_frac <- fbs_crops_wide_filled %>%
    filter(spamname == cropname_mapspam) %>%
    dplyr::select(Area.Code, protein_fraction)
  
  # Test: skip if no data for this crop
  if (nrow(faoid_and_prot_frac) == 0) {
    warning(paste("No protein fraction data for crop:", cropname_mapspam))
    next
  }
  
  rcl_mat_countries_to_prot_frac <- matrix(
    c(faoid_and_prot_frac$Area.Code, faoid_and_prot_frac$protein_fraction),
    ncol = 2
  )
  
  # Get world average protein fraction for fallback
  fbs_avg_proteinfract_of_a_crop <- fbs_crops_wide_filled %>%
    filter(spamname == cropname_mapspam, Area == "World") %>%
    pull(protein_fraction)
  
  # Test: skip if no world average available
  if (length(fbs_avg_proteinfract_of_a_crop) == 0 || is.na(fbs_avg_proteinfract_of_a_crop)) {
    warning(paste("No world average protein fraction for crop:", cropname_mapspam))
    next
  }
  
  # Create raster of protein fraction per country, fallback to world average
  r_fraction_prot <- cntry_raster %>%
    classify(rcl_mat_countries_to_prot_frac, others = fbs_avg_proteinfract_of_a_crop)
  names(r_fraction_prot) <- paste0(cropname_mapspam, "_protfrac")
  
  # Save protein fraction raster to file
  tiffilename <- paste0(mytempdir, "/", cropname_mapspam, "_protfrac.tif")
  writeRaster(r_fraction_prot, tiffilename, overwrite = TRUE)
  
 ## the formula for converting from production to protein:
 #r_prot <- r_production_crop * r_fraction_prot
 #names(r_prot) <- paste0(cropname_mapspam, "_prot")



# ---- Produce kcal factor rasters for each crop ----
# For each crop, create a raster where each cell contains the number of kcal in 1 kg of protein,
# based on country- and crop-specific values from fbs_crops_wide_filled.
# If a country is missing data for a crop, the world average for that crop is used as a fallback.

  # 1. Extract mapping of FAO Area.Code to one_kg_prot_to_kcal for this crop
  faoid_and_kcalPerKg <- fbs_crops_wide_filled %>%
    filter(spamname == cropname_mapspam) %>%
    dplyr::select(Area.Code, one_kg_prot_to_kcal) # kcal in 1 kg protein

  # 2. Create a reclassification matrix: [country code, kcal value]
  rcl_mat_countries_to_one_kg_prot_to_kcal <- matrix(
    c(faoid_and_kcalPerKg$Area.Code, faoid_and_kcalPerKg$one_kg_prot_to_kcal),
    ncol = 2
  )

  # 3. Get world average one_kg_prot_to_kcal for this crop (used as fallback)
  fbs_avg_one_kg_prot_to_kcal_of_a_crop <- fbs_crops_wide_filled %>%
    filter(spamname == cropname_mapspam, Area == "World") %>%
    pull(one_kg_prot_to_kcal)

  # 4. Classify the country raster: assign each cell the correct kcal value,
  #    fallback to world average if country-crop pair is missing
  r_one_kg_prot_to_kcal <- cntry_raster %>%
    classify(rcl_mat_countries_to_one_kg_prot_to_kcal,
             others = fbs_avg_one_kg_prot_to_kcal_of_a_crop)
  names(r_one_kg_prot_to_kcal) <- paste0(cropname_mapspam, "_one_kg_prot_to_kcal")

  # 5. Save the resulting raster to file
  tiffilename_kcal <- file.path(mytempdir2, paste0(cropname_mapspam, "_one_kg_prot_to_kcal.tif"))
  writeRaster(r_one_kg_prot_to_kcal, tiffilename_kcal, overwrite = TRUE)
}

# the formula for converting from protein production to kcal production is:
#  r_kcal_MM_perpix <-
#    # divide as production unit = mt and our desired unit = million
#    (r_production_crop_protein_mt_perpix * 1000)/1e6 * r_one_kg_prot_to_kcal
#  
#  names(r_kcal_MM_perpix) <- paste0(cropname_mapspam, "_MMkcal")