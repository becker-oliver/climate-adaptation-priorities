# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Aggregate hot-day frequency and urbanization by postcode
#
#
# Data: DWD HOSTRADA v1.0 hourly mean air temperature at 1 km.
# Download the 59 monthly NetCDFs for January 2020 through November 2024
# and place them in heat_hostrada/. Each filename spans a full UTC month.
# Download directory: https://opendata.dwd.de/climate_environment/CDC/grids_germany/hourly/hostrada/air_temperature_mean/
# Methods: Krähenmann et al. (2018), https://doi.org/10.1007/s00704-016-2003-7
#
# To list the exact HOSTRADA download URLs in R:
#   months <- seq(as.Date("2020-01-01"), as.Date("2024-12-01"), by = "month")
#   files <- sprintf("tas_1hr_HOSTRADA-v1-0_BE_gn_%s00-%s23.nc",
#     format(head(months, -1), "%Y%m%d"), format(tail(months, -1) - 1, "%Y%m%d"))
#   writeLines(paste0("https://opendata.dwd.de/climate_environment/CDC/grids_germany/hourly/hostrada/air_temperature_mean/", files))
#
# Urbanization: Eurostat, DEGURBA level 2 grid (2021).
# Extract DGUR_LEVEL2_GRD_1KM_2021.tif from the ZIP into degurba/.
# https://ec.europa.eu/eurostat/documents/7116161/15125332/DGURBA_LEVEL2_GRD_2021.zip/c52c2502-5055-2136-1fb7-8c635329959c
# Script 01 supplies the Zensus 2011 population weights.
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(terra)
library(sf)
library(exactextractr)
library(ncdf4)

base <- "01_data/risk_exposure"
out <- file.path(base, "new_exposures_20260922")
# Reuse the postcode list from the archived heat table to match its coverage.
ids <- read.csv("../data/indicators/plz_heat_exposure.csv", colClasses = "character")$plz
plz <- st_read("../data/plz-5stellig.geojson")
plz$plz <- sprintf("%05d", as.integer(plz$plz))
plz <- plz[plz$plz %in% ids, ]
plz <- st_transform(plz, 3035)

# Count hot days from the hourly temperatures, one day at a time.
heat_file <- file.path(out, "heat_hotdays_2020_2024_to_nov_1km.tif")
if (!file.exists(heat_file)) {
  if (!dir.exists(out)) dir.create(out, recursive = TRUE)
  months <- seq(as.Date("2020-01-01"), as.Date("2024-12-01"), by = "month")
  monthly_files <- file.path(base, "heat_hostrada", sprintf(
    "tas_1hr_HOSTRADA-v1-0_BE_gn_%s00-%s23.nc",
    format(head(months, -1), "%Y%m%d"),
    format(tail(months, -1) - 1, "%Y%m%d")
  ))
  grid <- rast(monthly_files[1])[[1]]
  hot_days <- integer(ncell(grid))

  for (month in seq_along(monthly_files)) {
    temperatures <- nc_open(monthly_files[month])
    missing_value <- ncatt_get(temperatures, "tas", "_FillValue")$value
    scale <- ncatt_get(temperatures, "tas", "scale_factor")$value
    offset <- ncatt_get(temperatures, "tas", "add_offset")$value
    hot_threshold <- (30 - offset) / scale

    for (day in seq_len(as.integer(months[month + 1] - months[month]))) {
      hourly <- ncvar_get(
        temperatures, "tas", start = c(1, 1, (day - 1) * 24 + 1),
        count = c(-1, -1, 24), raw_datavals = TRUE
      )
      dim(hourly) <- c(ncell(grid), 24)
      hot <- rowSums(hourly >= hot_threshold) > 0
      # A cell needs all 24 hours for every day in the study period.
      hot[rowSums(hourly == missing_value) > 0] <- NA
      hot_days <- hot_days + hot
    }
    nc_close(temperatures)
  }

  # NetCDF lists rows south to north. The raster starts in the north.
  hot_days <- matrix(hot_days, nrow = ncol(grid))[, nrow(grid):1]
  heat <- setValues(grid, as.vector(hot_days) / 5)
  writeRaster(heat, heat_file, datatype = "FLT4S")
}

# Align temperature and urbanization to the 100 m population grid.
population <- rast(file.path(base, "population_100m", "zensus_population_100m.tif"))
heat <- rast(heat_file)[[1]]
urbanization <- rast(file.path(base, "degurba", "DGUR_LEVEL2_GRD_1KM_2021.tif"))
heat_on_grid <- file.path(out, "heat_on_population_grid_100m.tif")
urbanization_on_grid <- file.path(out, "degurba_on_population_grid_100m.tif")
if (!file.exists(heat_on_grid)) {
  project(heat, population, method = "near", filename = heat_on_grid,
    wopt = list(gdal = "COMPRESS=DEFLATE")
  )
}
if (!file.exists(urbanization_on_grid)) {
  project(urbanization, population, method = "near", filename = urbanization_on_grid,
    wopt = list(gdal = "COMPRESS=DEFLATE")
  )
}
grids <- c(population, rast(heat_on_grid), rast(urbanization_on_grid))
names(grids) <- c("population", "heat", "degurba")

# Give more weight to cells with more residents.
# Count only the part of each cell inside the postcode.
heat_by_postcode <- exact_extract(grids, plz, function(values, coverage) {
  weights <- ifelse(is.na(values$population), 0, values$population) * coverage
  total_population <- sum(weights)
  valid_heat <- is.finite(values$heat)
  urban <- values$degurba %in% c(130, 223, 222, 221)
  valid_deg <- urban | values$degurba %in% c(313, 312, 311)
  heat_population <- sum(weights[valid_heat])
  deg_population <- sum(weights[valid_deg])

  data.frame(
    heat_population_coverage =
      if (total_population > 0) heat_population / total_population else NA_real_,
    heat_hotdays_population_weighted =
      if (heat_population > 0) sum(weights[valid_heat] * values$heat[valid_heat]) / heat_population else NA_real_,
    urban_population_share =
      if (deg_population > 0) sum(weights[valid_deg & urban]) / deg_population else NA_real_
  )
})

write.csv(
  data.frame(plz = plz$plz, heat_by_postcode),
  "../data/indicators/plz_heat_exposure.csv", row.names = FALSE, na = ""
)
