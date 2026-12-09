# Distribution for proper use factors
library(truncnorm)



#NEW CLIMATE BASED PUF DISTRIBUTIONS
#-first is aridity classes (commented out for now)
#-then puf parameters are assigned

#FIRST MAKE ARIDITY CLASSES             

# ─── 40_aridity_class.R ─────────────────────────────────────────────────────
# Create a UNEP aridity class raster at 5 arc-minute resolution from the Zomer
# et al. (2022) annual aridity index (AI = P/ET0, 1970–2000 climatology).
#
# Source: https://figshare.com/ndownloader/files/56300327  (ai_v31_yr.tif)
# Raw resolution: 30 arc-seconds (0.00833 deg).
# Target resolution: 5 arc-minutes (0.08333 deg), EPSG:4326.
#
# Steps:
#   1. Download and extract the AI GeoTIFF from a Figshare archive
#   2. Aggregate from 30" to 5' (factor = 10, mean)
#   3. Resample to align with the project's 5' reference grid
#   4. Classify by UNEP aridity thresholds (values are AI × 10000)
#   5. Attach category labels, validate, report areas
#   6. Save as compact INT1U raster
# ────────────────────────────────────────────────────────────────────────────

# figshare_url <-  # source reference
# tif_file_raw <- #not a path for this project

# # Reference raster for resampling (any 5' project raster)
# # r_ref <- rast( # add you own

# cat(
#   "Reference raster: ",
#   nrow(r_ref),
#   " x ",
#   ncol(r_ref),
#   " cells, resolution = ",
#   res(r_ref)[1],
#   " deg\n"
# )

# #load
# cat("  Figshare source: ", figshare_url, "\n", sep = "")
# cat("  Local file: ", tif_file_raw, "\n", sep = "")
# if (!file.exists(tif_file_raw)) {
#   stop(
#     paste0(
#       "AI raster not found at local path.\n",
#       "Please place ai_v31_yr.tif at:\n  ",
#       tif_file_raw,
#       "\n",
#       "Download source: ",
#       figshare_url
#     )
#   )
# }

# ai_raw <- rast(tif_file_raw)
# cat("  Dimensions: ", nrow(ai_raw), " x ", ncol(ai_raw), " (",
#     ncell(ai_raw), " cells)\n")
# cat("  Resolution: ", res(ai_raw)[1], " deg\n")
# cat("  CRS:       ", crs(ai_raw), "\n")
# cat("  Extent:    ", as.vector(ext(ai_raw)), "\n")

# # Handle no-data — raw values are integer AI × 10000, NA likely encoded as
# # a large negative value or 65535
# ai_raw <- ifel(ai_raw < 0 | ai_raw > 1000, NA, ai_raw)

# cat("  Value range (scaled, AI × 10000): ",
#     global(ai_raw, "min", na.rm = TRUE)[1, 1], " – ",
#     global(ai_raw, "max", na.rm = TRUE)[1, 1], "\n")

# # 5 arc-min / 30 arc-sec = 10
# ai_agg <- aggregate(ai_raw, fact = 10, fun = "mean", na.rm = TRUE)
# cat("  After aggregate: ", nrow(ai_agg), " x ", ncol(ai_agg), " cells\n")
# cat("  Resolution:      ", res(ai_agg)[1], " deg\n")

# # Resample to exact reference grid
# ai_5min <- resample(ai_agg, r_ref, method = "bilinear")
# cat("  After resample:  ", nrow(ai_5min), " x ", ncol(ai_5min), " cells\n")
# cat("  Matches ref:     ", compareGeom(ai_5min, r_ref), "\n")


# #convert and calssify
# ai_true <- ai_5min / 10000   # scaled integer → true AI
# rcl <- matrix(c(
#   -Inf,  0.05, 1,   # hyper-arid
#    0.05, 0.20, 2,   # arid
#    0.20, 0.50, 3,   # semi-arid
#    0.50, 0.65, 4,   # dry subhumid
#    0.65,  Inf, 5    # humid
# ), ncol = 3, byrow = TRUE)

# ai_class <- classify(ai_true, rcl, include.lowest = TRUE)
# ai_class <- as.int(ai_class)


# #validate, print, save
# levels(ai_class) <- data.frame(
#   value = 1:5,
#   label = c("Hyper-arid", "Arid", "Semi-arid", "Dry subhumid", "Humid")
# )
# freq_table <- freq(ai_class)
# cat("  Frequency table:\n")
# print(freq_table)

# areas <- expanse(ai_class, unit = "ha", byValue = TRUE)
# areas$area_Mha <- areas$area / 1e6
# cat("\n  Area per class:\n")
# print(areas[, c("value", "area_Mha")])
# cat("  Total area: ", sum(areas$area_Mha), " Mha\n")

# out_file <- file.path(dir_out, "unep_aridity_class_5arcmin.tif")
# writeRaster(ai_class, out_file,
#             datatype = "INT1U", NAflag = 255,
#             overwrite = TRUE)
#_--------------------------------------------------------------------------------_











#read file back
ai_class <- here("Data", "Input", "puf_plus_aridity", "unep_aridity_class_5arcmin.tif") %>% 
  rast()
ai_class
plot(ai_class)
ai_class_vals <- values(ai_class, na.rm=FALSE)[,1]  # pixel-level class assignments


#THEN ASSIGN PUF RANGES TO EACH

#check histograms
PUF1 <- rtruncnorm(n, 
                  a = min(0.10),
                  b = max(0.25),
                  mean = mean(0.20),
                  sd = 0.03)
hist(PUF1)
PUF2 <- rtruncnorm(n, 
                  a = min(0.25),
                  b = max(0.40),
                  mean = mean(0.32),
                  sd = 0.04)
hist(PUF2)
PUF3 <- rtruncnorm(n, 
                  a = min(0.20),  
                  b = max(0.45),
                  mean = mean(0.35),
                  sd = 0.07)
hist(PUF3)
PUF4 <- rtruncnorm(n, 
                  a = min(0.35),  
                  b = max(0.50),
                  mean = mean(0.42),
                  sd = 0.04)
hist(PUF4)
PUF5 <- rtruncnorm(n, 
                  a = min(0.45),  
                  b = max(0.60),
                  mean = mean(0.50),
                  sd = 0.04)
hist(PUF5)




# PUF distributions per aridity class (1=hyper-arid → 5=humid)
puf_params <- list(
  `1` = list(a=0.10, b=0.25, mean=0.20, sd=0.03),
  `2` = list(a=0.25, b=0.40, mean=0.32, sd=0.04),
  `3` = list(a=0.20, b=0.45, mean=0.35, sd=0.07),
  `4` = list(a=0.35, b=0.50, mean=0.42, sd=0.04),
  `5` = list(a=0.45, b=0.60, mean=0.50, sd=0.04)
)

draw_puf_raster <- function(n_draw = 1) {
  # draw one scalar per class
  puf_by_class <- sapply(1:5, function(cl) {
    p <- puf_params[[as.character(cl)]]
    rtruncnorm(n_draw, a=p$a, b=p$b, mean=p$mean, sd=p$sd)
  })
  # expand to full pixel vector
  puf_vec <- rep(NA_real_, length(ai_class_vals))
  for (cl in 1:5) {
    puf_vec[!is.na(ai_class_vals) & ai_class_vals == cl] <- puf_by_class[cl]
  }
  puf_vec
}


























# these are not used as is anymore, but might be useful to keep here
# Define values
vals_min <- c(0.25, 0.30, 0.20, 0.25, 0.125, 0.20, 0.47, 0.12, 0.20)
vals_max <- c(0.60, 0.45, 0.80, 0.60, 0.25, 0.50, 0.66, 0.50, 0.70)
vals_average <- c(0.3182, 0.375, 0.4768, 0.4333, 0.3198, 0.3786, 0.5733, 0.2711, 0.475)

# Calculate standard deviation
all_vals <- c(vals_min, vals_max, vals_average)
vals_sd <- sd(all_vals)


# Generate random values using the truncated normal distribution
PUF_dist <- rtruncnorm(1000, 
                       a = min(vals_min), # 0.12
                       b = max(vals_max), # 0.80
                       mean = mean(vals_average),
                       sd = vals_sd)

# Calculate the median of generated values
(PUF_median <- median(PUF_dist)) # 42%
(PUF_mean <- mean(PUF_dist)) # 42%
(PUF_cv <- sd(PUF_dist) / PUF_mean * 100) # 37%
# Coefficient of Variation (CV) measures the relative variability of a dataset.
#In this case, a CV of 36% for PUF_dist indicates that the spread of values around the mean (42%) 
# is about 36% of the mean value. A higher CV suggests greater variability and potential uncertainty in the distribution.

# Check the distribution of generated values
hist(PUF_dist, 
     main="Truncated Normal Distribution for PUF", 
     xlab="Value", 
     col="skyblue", 
     border="black")



# References for derived PUF values:
# Amiri, F., Shariff, A.R.B.M., Tabatabaie, T., 2012. Monitoring Land Suitability for Mixed Livestock Grazing Using Geographic Information System (GIS). Application of Geographic Information Systems. https://doi.org/10.5772/47939
# De Leeuw, P.N., Tothill, J.C., 1990. The concept of rangeland carrying capacity in sub-Saharan Africa: Myth or reality. Overseas Development Institute, Pastoral Development Network London.
# Harris, P.S., 2000. Grassland resource assessment for pastoral systems. FAO plant production and protection paper.
# Holechek, J.L., 1988. An approach for setting the stocking rate. Rangelands Archives 10, 10–14.
# Meehan, M.A., Sedivec, K.K., Printz, J.L., Brummer, F.A., 2018. Determining carrying capacity and stocking rates for range and pasture in North Dakota. NDSU Extension, North Dakota State University.
# Meshesha, D.T., Moahmmed, M., Yosuf, D., 2019. Estimating carrying capacity and stocking rates of rangelands in Harshin District, Eastern Somali Region, Ethiopia. Ecology and Evolution 9, 13309–13319.
# Qin, P., Sun, B., Li, Z., Gao, Z., Li, Y., Yan, Z., Gao, T., 2021. Estimation of Grassland Carrying Capacity by Applying High Spatiotemporal Remote Sensing Techniques in Zhenglan Banner, Inner Mongolia, China. Sustainability 13, 3123. https://doi.org/10.3390/su13063123
# Valentine, K.A., 1947. Distance from Water as a Factor in Grazing Capacity of Rangeland. JOURNAL OF FORESTRY 6.
# Vallentine, J.F., 2016. Grazing Management. Academic Press.
