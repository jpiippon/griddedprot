# author: reeti
# 2026

# Table: protein and kcal per ha by subregion, crops and grazing separately
# Regions from Kummu et al. (2010) — 12 subregions (Ice excluded)
#
# Per-ha values: sum(production per pixel) / sum(area per pixel) within each region

# Crop protein: MT/pixel → convert to kg
r_prot_crop_perpix    <- here("Data","Intermediate_input",
                              "protein_production_27crops_sum_mt_perpix.tif") |> rast()
r_prot_crop_kg_perpix <- r_prot_crop_perpix * 1000  # MT -> kg

# Crop kcal: MMkcal/pixel
r_kcal_crop_perpix <- here("Data","Intermediate_input",
                           "kcal_production_of27crops_sum_MMkcal_perpix.tif") |> rast()

# Grazing protein: kg/pixel
r_prot_agb_perpix <- here("Data","Intermediate_input",
                          "r_protein_from_AGB_kg_perpix.tif") |> rast()

# Grazing kcal: MMkcal/pixel
r_kcal_agb_perpix <- here("Data","Intermediate_input",
                          "r_kcal_from_AGB_MM_perpix_mean.tif") |> rast()


# Area rasters

# Cropland area
r_physical_areas_crops_sum_ha_perpix <- here("Data","Intermediate_input",
                                             "r_physical_areas_crops_sum_ha_perpix.tif") |>
  rast()

r_fraction_cl <- r_physical_areas_crops_sum_ha_perpix /
  cellSize(r_physical_areas_crops_sum_ha_perpix, unit = "ha")
names(r_fraction_cl) <- "fraction_crops"
r_fraction_cl[r_fraction_cl > 1] <- 1
r_fraction_cl_NAto0 <- classify(r_fraction_cl, cbind(NA, 0))

r_crop_area_ha_perpix <- r_fraction_cl_NAto0 *
  cellSize(r_physical_areas_crops_sum_ha_perpix, unit = "ha")


# Grazing land area
r_fraction_gl <- here("Data","Input","HYDE","HYDE3.3","output",
                      "r_fraction_hyde_grazing_lands_masked_to_MODIS_IGBP_areas_0toNA.tif") |>
  rast()
r_fraction_gl[r_fraction_gl > 1] <- 1
r_fraction_gl_NAto0 <- classify(r_fraction_gl, cbind(NA, 0))

r_gl_area_ha_perpix <- r_fraction_gl_NAto0 *
  cellSize(r_fraction_gl, unit = "ha")


# Region polygons
reg_vect <- here("Data","Input","Polygons","reg_mollw.gpkg") |>
  st_read(quiet = TRUE) |>
  st_transform(crs = "EPSG:4326") |>
  mutate(subregion = c("Australia and Oceania","Central America","East Asia",
                       "Eastern Europe and Central Asia","Ice","South Asia",
                       "South America","Middle East","Sub-Saharan Africa",
                       "North Africa","North America","Southeast Asia",
                       "Western Europe")) |>
  filter(subregion != "Ice") |>
  vect()

region_names <- reg_vect$subregion


#sums
z <- function(r) zonal(r, reg_vect, fun = "sum", na.rm = TRUE)[[1]]

z_prot_crop    <- z(r_prot_crop_kg_perpix)
z_kcal_crop    <- z(r_kcal_crop_perpix)
z_crop_area_ha <- z(r_crop_area_ha_perpix)

z_prot_agb   <- z(r_prot_agb_perpix)
z_kcal_agb   <- z(r_kcal_agb_perpix)
z_gl_area_ha <- z(r_gl_area_ha_perpix)


# table ──────
# MMkcal/pixel * 1e6 = kcal/pixel; divide by area (ha) for kcal/ha
tbl <- tibble(
  region             = region_names,
  grazing_prot_kg_ha = z_prot_agb  / z_gl_area_ha,
  grazing_kcal_ha    = (z_kcal_agb  * 1e6) / z_gl_area_ha,
  crop_prot_kg_ha    = z_prot_crop / z_crop_area_ha,
  crop_kcal_ha       = (z_kcal_crop * 1e6) / z_crop_area_ha
)

# Global total row
tbl <- bind_rows(tbl,
  tibble(
    region             = "GLOBAL TOTAL",
    grazing_prot_kg_ha = sum(z_prot_agb)  / sum(z_gl_area_ha),
    grazing_kcal_ha    = (sum(z_kcal_agb)  * 1e6) / sum(z_gl_area_ha),
    crop_prot_kg_ha    = sum(z_prot_crop) / sum(z_crop_area_ha),
    crop_kcal_ha       = (sum(z_kcal_crop) * 1e6) / sum(z_crop_area_ha)
  )
)



out_dir <- here("Supplementary_materials","prot_kcal_continent_tables")
dir.create(out_dir, showWarnings = FALSE)

write_csv(tbl, file.path(out_dir, "tbl_prot_kcal_by_region.csv"))

