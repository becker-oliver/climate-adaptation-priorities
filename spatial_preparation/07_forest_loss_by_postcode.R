# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Aggregate forest canopy loss by postcode
#
#
# Data: DLR, Forest Canopy Cover Loss (FCCL), Germany, monthly at 10 m.
# Dataset DOI: https://doi.org/10.15489/ef9wwc5sff75
# Download FCCL_DE_P1M.tif from https://download.geoservice.dlr.de/FCCL/files/
# and place it in forest_canopy_loss_dlr/. Loss is counted from January 2020
# through November 2024 relative to the 2018 Thünen forest mask in the product.
# Forest mask: Langner et al. (2022), https://doi.org/10.3220/DATA20221205151218
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(terra)
library(sf)
library(exactextractr)

base <- "01_data/risk_exposure"
out <- file.path(base, "new_exposures_20260922")
# Reuse the postcode list from the archived forest table to match its coverage.
ids <- read.csv("../data/indicators/plz_forest_loss.csv", colClasses = "character")$plz
plz <- st_read("../data/plz-5stellig.geojson")
plz$plz <- sprintf("%05d", as.integer(plz$plz))
plz <- plz[plz$plz %in% ids, ]
plz <- st_transform(plz, 3035)

# Count the forest and loss pixels inside each 100 m cell.
forest_file <- file.path(out, "forest_loss_and_cover_fraction_100m.tif")
if (!file.exists(forest_file)) {
  if (!dir.exists(out)) dir.create(out, recursive = TRUE)
  source <- rast(file.path(base, "forest_canopy_loss_dlr", "FCCL_DE_P1M.tif"))
  # Codes 0–98 identify 2018 forest. Codes 29–87 mark loss in the study period.
  baseline <- classify(source, cbind(0:98, 1), others = 0,
    filename = tempfile(fileext = ".tif"), datatype = "INT1U", gdal = "COMPRESS=DEFLATE"
  )
  loss <- classify(source, cbind(29:87, 1), others = 0,
    filename = tempfile(fileext = ".tif"), datatype = "INT1U", gdal = "COMPRESS=DEFLATE"
  )
  forest <- aggregate(c(baseline, loss), fact = 10, fun = "sum", na.rm = TRUE) / 100
  forest <- subst(forest, NA, 0)  # Empty cells contain no forest or loss pixels.
  writeRaster(forest, forest_file, datatype = "FLT4S", gdal = "COMPRESS=DEFLATE")
}

# Add up the 2018 forest area and the area lost from 2020 through November 2024
# in each postcode.
forest <- rast(forest_file)
names(forest) <- c("baseline", "loss")
forest_by_postcode <- exact_extract(forest, plz, function(values, coverage) {
  baseline_area <- sum(values$baseline * coverage, na.rm = TRUE) * 10000
  loss_area <- sum(values$loss * coverage, na.rm = TRUE) * 10000

  data.frame(
    forest_absent = as.integer(baseline_area == 0),
    forest_loss_share_forest = if (baseline_area > 0) loss_area / baseline_area else NA_real_
  )
})

write.csv(
  data.frame(plz = plz$plz, forest_by_postcode),
  "../data/indicators/plz_forest_loss.csv", row.names = FALSE, na = ""
)
