#this can be used in csc (roihu) to compute cropmix if needed

library(terra)
library(sf)
library(dplyr)

in_dir   <- "" # upload the three needed input files here
base_dir <- ""
out_dir  <- file.path(base_dir, "output")
tmp_dir  <- file.path(base_dir, "terra_tmp")
for (d in c(out_dir, tmp_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
terraOptions(tempdir = tmp_dir, memmax = 24, memfrac = 0.5, progress = 0)

wopt32 <- list(datatype = "FLT4S", gdal = c("COMPRESS=LZW", "BIGTIFF=YES"))
wopt8  <- list(datatype = "INT1U", gdal = c("COMPRESS=LZW", "BIGTIFF=YES"))
tick <- function(msg) cat(format(Sys.time(), "%H:%M:%S"), msg, "\n", flush = TRUE)

# write to a temporary name and rename when complete, so a killed job never leaves a half-written file
atomic <- function(path, writer) {
  if (file.exists(path)) return(invisible(path))
  part <- sub("\\.tif$", "_part.tif", path)
  if (file.exists(part)) file.remove(part)
  writer(part)
  file.rename(part, path)
  invisible(path)
}

template_rast_1arcmin <- rast(nrows = 10800, ncols = 21600, crs = "EPSG:4326")

# ------------------------------------------------------------ inputs
r_physical_areas_R_ha_perpix <-
  rast(file.path(in_dir, "r_physical_areas_R_ha_perpix_Rnew.tif"))
r_physical_areas_crops_sum_R_ha_perpix <-
  rast(file.path(in_dir, "r_physical_areas_crops_sum_R_ha_perpix_Rnew.tif"))

# fraction of each crop in the 5 arcmin cell
r_fraction_cl_by_species <-
  r_physical_areas_R_ha_perpix / r_physical_areas_crops_sum_R_ha_perpix
crops <- names(r_physical_areas_R_ha_perpix)
share_names <- paste0("share_", crops)

gadm_path <- file.path(in_dir, "gadm_410-levels.gpkg")

# ------------------------------------------------------------ crop mix per admin unit (only run when needed)
make_df <- function(level) {
  tick(paste("extract adm", level))
  g <- st_read(gadm_path, layer = paste0("ADM_", level), quiet = TRUE) |>
    mutate(rowNbr = row_number())
  if (level == 1) g <- g |> dplyr::select(rowNbr, COUNTRY, GID_1, NAME_1, geom)
  if (level == 2) g <- g |> dplyr::select(rowNbr, COUNTRY, GID_1, NAME_1, GID_2, NAME_2, geom)

  df <- terra::extract(r_fraction_cl_by_species, g, fun = mean, na.rm = TRUE) |>
    mutate(across(WHEA:VEGE, ~replace(., is.nan(.), NA)))
  # NA -> 0 only for admin0, as in the original
  if (level == 0) df <- df |> mutate(across(WHEA:VEGE, ~replace(., is.na(.), 0)))

  out <- left_join(g, df, by = c("rowNbr" = "ID"))
  rm(g, df); gc()
  out
}

get_df <- function(level) {
  if (level == 2) {
    rds2 <- file.path(out_dir, "df_crop_mix_adm2_Rnew.rds")
    if (file.exists(rds2)) return(readRDS(rds2))
    d <- make_df(2)
    saveRDS(d, rds2)
    return(d)
  }
  make_df(level)
}

# ------------------------------------------------------------ rasterize (1 arcmin), one layer at a time
rasterize_layers <- function(level) {
  d <- file.path(out_dir, paste0("adm", level, "_layers"))
  dir.create(d, showWarnings = FALSE)
  files <- file.path(d, paste0("share_", crops, ".tif"))
  if (!all(file.exists(files))) {
    v <- vect(get_df(level))
    for (i in seq_along(crops)) {
      atomic(files[i], function(p) {
        tick(paste("rasterize adm", level, crops[i]))
        terra::rasterize(v, template_rast_1arcmin, field = crops[i],
                         filename = p, overwrite = TRUE, wopt = wopt32)
      })
      gc()
    }
    rm(v); gc()
  }
  r <- rast(files)
  names(r) <- share_names
  r
}

# same result as ifel(total > 1, r / total, r) with total = sum(layers, na.rm = TRUE), but chunked
limit_to_one <- function(r, path) {
  atomic(path, function(p) {
    app(r, function(x) x / pmax(rowSums(x, na.rm = TRUE), 1),
        filename = p, overwrite = TRUE, wopt = wopt32)
  })
  out <- rast(path)
  names(out) <- names(r)
  out
}

tick("start")
r0_1 <- limit_to_one(rasterize_layers(0), file.path(out_dir, "r_crop_share_adm0_1arcmin_Rnew.tif"))
r1_1 <- limit_to_one(rasterize_layers(1), file.path(out_dir, "r_crop_share_adm1_1arcmin_Rnew.tif"))
r2_1 <- limit_to_one(rasterize_layers(2), file.path(out_dir, "r_crop_share_adm2_1arcmin_Rnew.tif"))
gc()

# ------------------------------------------------------------ to 5 arcmin (modal), one layer at a time
agg <- function(r, level) {
  final <- file.path(out_dir, paste0("r_crop_share_of_agland_adm", level, "_5arcmin_Rnew.tif"))
  d <- file.path(out_dir, paste0("adm", level, "_5arcmin_layers"))
  dir.create(d, showWarnings = FALSE)
  files <- file.path(d, paste0("share_", crops, ".tif"))
  for (i in seq_along(crops)) {
    atomic(files[i], function(p) {
      tick(paste("aggregate adm", level, crops[i]))
      aggregate(r[[i]], fact = 5, fun = "modal", na.rm = TRUE,
                filename = p, overwrite = TRUE, wopt = wopt32)
    })
    gc()
  }
  out <- rast(files)
  names(out) <- share_names
  atomic(final, function(p) writeRaster(out, p, overwrite = TRUE, wopt = wopt32))
  out
}

tick("aggregate")
r0_5 <- agg(r0_1, 0)
r1_5 <- agg(r1_1, 1)
r2_5 <- agg(r2_1, 2)

# ------------------------------------------------------------ fill adm2 from adm1, then adm0 (same logic as the original)
tick("fill")
fill_dir <- file.path(out_dir, "fill_layers"); dir.create(fill_dir, showWarnings = FALSE)

allNA_to_file <- function(r, path) {
  atomic(path, function(p) {
    a <- allNA(r)
    writeRaster(a, p, overwrite = TRUE, datatype = "INT1U", gdal = c("COMPRESS=LZW"))
  })
  rast(path)
}

r2_allNA <- allNA_to_file(r2_5, file.path(fill_dir, "adm2_allNA.tif"))

fill_layers <- function(base, filler, allna, tag) {
  files <- file.path(fill_dir, paste0(tag, "_", crops, ".tif"))
  for (i in seq_along(crops)) {
    atomic(files[i], function(p) {
      layer <- cover(mask(base[[i]], allna), filler[[i]])
      names(layer) <- share_names[i]
      writeRaster(layer, p, overwrite = TRUE, wopt = wopt32)
    })
    gc()
  }
  out <- rast(files)
  names(out) <- share_names
  out
}

r2_f1 <- fill_layers(r2_5, r1_5, r2_allNA, "from_adm1")
r2_f1_allNA <- allNA_to_file(r2_f1, file.path(fill_dir, "adm2_filled_from_adm1_allNA.tif"))
r_filled <- fill_layers(r2_f1, r0_5, r2_f1_allNA, "from_adm0")

final_path <- file.path(out_dir, "r_SPAMcrops_share_of_agland_adm2_filled_5arcmin_Rnew.tif")
r_crop_share_of_agland <- limit_to_one(r_filled, final_path)

# ------------------------------------------------------------ diagnostics
share_sum <- app(r_crop_share_of_agland, sum, na.rm = TRUE)
print(names(r_crop_share_of_agland))
print(summary(share_sum))
print(global(share_sum, "mean", na.rm = TRUE))
print(global(share_sum, "range", na.rm = TRUE))
tick("done")