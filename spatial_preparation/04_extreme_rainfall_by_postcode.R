# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Extract postal code level heavy rainfall exposure
#
# Oliver Becker (oliver@pksb.de)
# Jun 16 2026
#
# This script aggregates KOSTRA-DWD-2020 design precipitation values to German
# postal code areas for a 60-minute event with a 100-year return period.
#
#
# Data: Deutscher Wetterdienst (DWD), KOSTRA-DWD-2020.
# Dataset DOI: https://doi.org/10.5676/DWD/KOSTRA-DWD-2020
# Input archive: GIS_KOSTRA-DWD-2020_D00060.zip. The script downloads it from
# DWD Open Data if the source files are not already in heavy_rain_dwd/.
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #




# Load packages
library(sf)
library(dplyr)
library(readr)


# Paths -----------------------------------------------------------------------

dir_kostra <- file.path("01_data", "risk_exposure", "heavy_rain_dwd")

file_plz <- "../data/plz-5stellig.geojson"
file_out <- "../data/indicators/plz_heavy_rain_exposure_dwd.csv"


# Download and unpack the 60-minute KOSTRA dataset if needed.
archive_name <- "GIS_KOSTRA-DWD-2020_D00060.zip"
archive <- file.path(dir_kostra, archive_name)
shapefile_dir <- file.path(dir_kostra, tools::file_path_sans_ext(archive_name))
if (!dir.exists(dir_kostra)) dir.create(dir_kostra, recursive = TRUE)
if (!dir.exists(shapefile_dir)) {
  if (!file.exists(archive)) {
    url <- paste0(
      "https://opendata.dwd.de/climate_environment/CDC/grids_germany/",
      "return_periods/precipitation/KOSTRA/KOSTRA_DWD_2020/gis/", archive_name
    )
    download <- tempfile(tmpdir = dir_kostra)
    stopifnot(download.file(url, download, mode = "wb") == 0, file.rename(download, archive))
  }
  unzip(archive, exdir = shapefile_dir)
}

# Data ------------------------------------------------------------------------

plz <- st_read(file_plz) %>%
  mutate(plz = as.character(plz))


# Average rainfall in each postcode, weighting cells by the area they cover inside it.
shapefile <- list.files(
  shapefile_dir,
  pattern = "\\.shp$", full.names = TRUE, recursive = TRUE
)
if (length(shapefile) != 1) {
  stop("Expected one KOSTRA shapefile for the 60-minute duration.")
}

kostra <- st_read(shapefile) %>%
  select(value = HN_100A_, geometry) %>%
  st_make_valid()

plz_kostra <- st_transform(plz, st_crs(kostra)) %>%
  st_make_valid()

rainfall <- st_intersection(plz_kostra %>% select(plz), kostra) %>%
  mutate(area = as.numeric(st_area(.))) %>%
  st_drop_geometry() %>%
  group_by(plz) %>%
  summarise(kostra_hn_60min_rp100 = weighted.mean(value, area, na.rm = TRUE), .groups = "drop")

write_csv(rainfall, file_out)
