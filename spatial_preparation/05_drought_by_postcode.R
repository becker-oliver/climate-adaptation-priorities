# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Extract UFZ drought intensity by postal code
#
# Oliver Becker (oliver@pksb.de)
# Jun 18 2026
#
# Computes postal code level drought exposure from annual UFZ drought
# intensity rasters for the total soil column during April to October.
#
# For each postcode, average the annual drought intensity over 2020–2024.
#
# Drought intensity combines drought duration and the deviation below the
# 20th percentile of the Soil Moisture Index. Higher values indicate stronger
# and longer drought conditions.
#
# Data source:
# UFZ German Drought Monitor.
# Historical drought intensity, total soil column, April to October.
#
# Spatial resolution: approximately 1.2 km
# Projection: WGS 84, EPSG:4326
# Unit: dimensionless drought intensity from 0 to 0.2
#
# Attribution:
# UFZ Drought Monitor / Helmholtz Centre for Environmental Research
#
#
# Dataset DOI: https://doi.org/10.48758/UFZ.12534
# NetCDF: https://files.ufz.de/~drought/droughtintensity_SM_Lall_apr-oct.nc
# The script downloads the file if it is absent from drought_ufz/.
# Use the original 1950–2025 release to reproduce the study.
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #




# Load packages
library(sf)
library(terra)
library(exactextractr)
library(dplyr)
library(readr)


# Settings --------------------------------------------------------------------

# Change only this line to select the analysis period

analysis_years <- 2020:2024

available_years <- 1950:2025

analysis_period <- if (
  length(analysis_years) == 1
) {
  as.character(analysis_years)
} else {
  paste0(min(analysis_years), "_", max(analysis_years))
}

mean_var <- paste0("drought_intensity_mean_", analysis_period, "_ufz")


# Paths -----------------------------------------------------------------------

drought_dir <- file.path("01_data", "risk_exposure", "drought_ufz")

drought_file <- file.path(drought_dir, "droughtintensity_SM_Lall_apr-oct_1950-2025.nc")

plz_file <- "../data/plz-5stellig.geojson"

out_file <- file.path("../data/indicators", paste0("plz_drought_exposure_ufz_", analysis_period, ".csv"))


# Download the UFZ raster when a local copy is unavailable.
if (!file.exists(drought_file)) {
  if (!dir.exists(drought_dir)) dir.create(drought_dir, recursive = TRUE)
  download <- tempfile(tmpdir = drought_dir)
  url <- "https://files.ufz.de/~drought/droughtintensity_SM_Lall_apr-oct.nc"
  stopifnot(download.file(url, download, mode = "wb") == 0, file.rename(download, drought_file))
}

# Read data -------------------------------------------------------------------

drought <- rast(drought_file)

plz <- st_read(plz_file)


# Check that the downloaded file covers the expected period.
if (nlyr(drought) != length(available_years)) {
  stop("Number of raster layers does not match the expected years 1950 to 2025.")
}


# Select annual drought layers ------------------------------------------------

names(drought) <- paste0("drought_intensity_", available_years)

drought <- drought[[paste0("drought_intensity_", analysis_years)]]

crs(drought) <- "EPSG:4326"



# Prepare postal code polygons ------------------------------------------------

plz_drought <- st_transform(plz, crs(drought))


# Calculate the average drought intensity within each postcode for each year.

drought_plz_annual <- exact_extract(
  drought,
  plz_drought,
  "mean"
)

drought_plz_annual <- as.data.frame(drought_plz_annual)

names(drought_plz_annual) <- paste0(
  "drought_intensity_",
  analysis_years
)


# Build exposure dataset ------------------------------------------------------

drought_plz <- plz |>
  st_drop_geometry() |>
  dplyr::select(plz)

# Average the five yearly values for each postcode.
drought_plz[[mean_var]] <- rowMeans(
  drought_plz_annual,
  na.rm = TRUE
)



# Save ------------------------------------------------------------------------

write_csv(
  drought_plz,
  out_file
)
