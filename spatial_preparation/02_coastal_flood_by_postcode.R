# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Extract ECFAS coastal flood exposure by postal code
#
# Maximum modeled flood depth within 300 m of populated cells, by postcode.
#
# Oliver Becker (oliver@pksb.de)
# Jul 16 2026
#
#
# Data: Le Gal et al. (2022), ECFAS Pan-EU Flood Catalogue v1.3 (D5.4).
# Zenodo archive: https://doi.org/10.5281/zenodo.7488978
# Methods: Le Gal et al. (2023), https://doi.org/10.5194/nhess-23-3585-2023
# Place the original RAR in coastal_flood_ecfas/. The script extracts the
# sector boundaries and the German flood maps. It also uses the Zensus 2011
# population raster produced by script 01.
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #


# Load packages
library(terra)
library(sf)
library(fs)
library(dplyr)
library(readr)
library(exactextractr)
library(ncdf4)
library(stringr)


# Paths -------------------------------------------------------------------

project_dir <- "."

ecfas_dir <- path(
  project_dir,
  "01_data/risk_exposure/coastal_flood_ecfas"
)

german_data_dir <- path(
  ecfas_dir,
  "german_sectors"
)

plz_file <- "../data/plz-5stellig.geojson"

population_file <- path(
  project_dir,
  "01_data/risk_exposure/population_100m",
  "zensus_population_100m.tif"
)


out_csv <- "../data/indicators/plz_coastal_flood_exposure_ecfas_extended.csv"


coastal_raster_file <- path(ecfas_dir, "coastal_flood_max_depth_ecfas_germany.tif")

# Settings ----------------------------------------------------------------

target_crs <- "EPSG:3035"

target_resolution <- 100

coastal_flood_threshold_m <- 0.01


# Helper functions --------------------------------------------------------

normalize_plz <- function(x) {
  
  x <- trimws(as.character(x))
  x <- gsub("[^0-9]", "", x)
  
  x[nchar(x) == 0] <- NA_character_
  
  ifelse(
    is.na(x),
    NA_character_,
    sprintf("%05d", as.integer(x))
  )
}


extract_max_depth <- function(
    depth_raster,
    polygons
) {
  
  extracted_values <- exact_extract(
    depth_raster,
    polygons,
    fun = "max"
  )
  
  extracted_values[
    is.na(extracted_values)
  ] <- 0
  
  as.numeric(extracted_values)
}


# Read and prepare postal-code boundaries ---------------------------------


plz <- st_read(
  plz_file
)

plz <- plz %>%
  mutate(
    plz = normalize_plz(plz)
  ) %>%
  filter(
    !is.na(plz)
  ) %>%
  select(
    plz
  ) %>%
  group_by(
    plz
  ) %>%
  summarise(
    do_union = TRUE,
    .groups = "drop"
  )

plz <- st_make_valid(
  plz
)

plz_3035 <- st_transform(
  plz,
  target_crs
)


# Read population raster --------------------------------------------------


population <- rast(
  population_file
)

if (!grepl("3035", crs(population))) {
  stop(
    "The population raster is not in EPSG:3035."
  )
}

names(population) <- "population"


# Use the original aligned coastal depth raster if available.
if (file_exists(coastal_raster_file)) {
  coastal_flood_max <- rast(coastal_raster_file)
} else {
  # Extract the German flood maps when the ECFAS source archive is available.
  archive_file <- file.path(
    ecfas_dir,
    "ECFAS project, D5.4 - ECFAS_PanEU_Flood_Catalogue v1.3.rar"
  )

  sectors_path <- "coastal_sectors_shape/ecfas_coastal_sectors"
  sectors_file <- path(german_data_dir, paste0(sectors_path, ".shp"))

  if (file.exists(archive_file)) {
    dir_create(german_data_dir)
    status <- system2("unar", c(
      "-D", "-f", "-o", shQuote(german_data_dir), shQuote(archive_file),
      shQuote(paste0(sectors_path, c(".shp", ".shx", ".dbf", ".prj", ".cpg")))
    ))
    if (status != 0L) {
      stop("Could not extract the ECFAS sector boundaries.")
    }

    sectors <- st_read(
      sectors_file
    )

    plz <- st_read(
      plz_file
    )


    # Combine postcode areas into one shape to find the coastal sectors that overlap Germany.

    germany <- plz |>
      st_transform(st_crs(sectors)) |>
      st_union()


    # Identify German coastal sectors ---------------------------------------------

    german_sectors <- sectors[
      lengths(st_intersects(sectors, germany)) > 0,
    ]

    german_sector_ids <- sort(
      german_sectors$CS_ID
    )


    # Build archive paths ----------------------------------------------------------

    archive_paths <- unlist(
      lapply(
        german_sector_ids,
        function(sector_id) {

          region_id <- substr(
            sector_id,
            1,
            4
          )

          file.path(
            "ecfas_flood_catalogue_v01", region_id,
            paste0("Scenarios_", sector_id, "_maps.nc")
          )
        }
      )
    )


    # Extract German NetCDF files -------------------------------------------------

    status <- system2(
      "unar", c("-D", "-f", "-o", shQuote(german_data_dir), shQuote(archive_file), shQuote(archive_paths))
    )
    if (status != 0L) {
      stop("Could not extract the German ECFAS flood maps.")
    }
  }
  # Identify German coastal-flood files -------------------------------------

  map_files <- dir_ls(
    german_data_dir,
    recurse = TRUE,
    type = "file",
    regexp = "_maps\\.nc$"
  )

  map_files <- sort(
    map_files
  )

  if (length(map_files) == 0) {
    stop(
      "No ECFAS map files ending in '_maps.nc' were found in:\n",
      german_data_dir
    )
  }


  # Identify flood-depth variables ------------------------------------------

  first_nc <- nc_open(
    map_files[1]
  )

  variable_names <- names(
    first_nc$var
  )

  nc_close(
    first_nc
  )

  depth_variables <- variable_names[
    str_detect(
      str_to_lower(variable_names),
      "depth|flood|water|hmax|h_max"
    ) &
      !str_detect(
        str_to_lower(variable_names),
        "velocity|speed"
      )
  ]

  if (length(depth_variables) != 15) {
    stop(
      "Expected 15 ECFAS flood-depth variables, but found ",
      length(depth_variables),
      ".\n",
      paste(depth_variables, collapse = "\n")
    )
  }


  # Calculate maximum depth for each coastal sector -------------------------


  sector_max_depth <- vector(
    mode = "list",
    length = length(map_files)
  )

  for (i in seq_along(map_files)) {


    flood_depth <- rast(
      map_files[i],
      subds = depth_variables
    )

    flood_depth_max <- app(
      flood_depth,
      function(x) {

        if (all(is.na(x))) {
          NA_real_
        } else {
          max(
            x,
            na.rm = TRUE
          )
        }
      }
    )

    sector_max_depth[[i]] <- project(
      flood_depth_max,
      target_crs,
      res = target_resolution,
      method = "bilinear"
    )
  }


  # Combine coastal sectors -------------------------------------------------


  coastal_flood_max <- do.call(
    mosaic,
    c(
      sector_max_depth,
      fun = "max"
    )
  )

  rm(
    sector_max_depth
  )

  gc()


  # Put flood depths and population counts on the same 100 m grid.


  coastal_flood_max <- resample(
    coastal_flood_max,
    population,
    method = "bilinear"
  )

  coastal_flood_max[
    is.na(coastal_flood_max)
  ] <- 0

  names(coastal_flood_max) <-
    "coastal_flood_max_depth_ecfas"
}
if (
  !compareGeom(
    coastal_flood_max,
    population,
    stopOnError = FALSE
  )
) {
  stop(
    "Coastal-flood and population rasters are not aligned."
  )
}


# Keep flood depths above 1 cm within 300 m of populated cells.
distance_to_populated <- terra::distance(ifel(population > 0, 1, NA))
near_population <- ifel(
  coastal_flood_max > coastal_flood_threshold_m & distance_to_populated <= 300,
  coastal_flood_max,
  NA
)

coastal_flood_plz <- data.frame(
  plz = plz_3035$plz,
  coastal_flood_max_depth_near_population_300m_ecfas =
    extract_max_depth(near_population, plz_3035)
)

write_csv(coastal_flood_plz, out_csv, na = "")
