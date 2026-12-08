# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
# Aggregate BfG HQ100 river flood exposure to postal-code level
#
# Maximum modeled HQ100 depth within 300 m of populated cells, by postcode.
#
# Oliver Becker (oliver@pksb.de)
# Jul 16 2026
#
#
# Data: Bundesanstalt für Gewässerkunde (BfG), state-level HQ100 flood depths.
# Provider portal: https://geoportal.bafg.de/
# Source archives: Ueberflutungstiefen_DE<state>.zip. The README gives the
# state codes and extraction paths. Script 01 supplies the population grid.
# If available, the original national HQ100 raster can be used directly.
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #


# Load packages
library(terra)
library(sf)
library(fs)
library(dplyr)
library(exactextractr)


# Paths -------------------------------------------------------------------

project_dir <- "."

plz_file <- "../data/plz-5stellig.geojson"

flood_file <- path(
  project_dir,
  "01_data/risk_exposure/flood_hq100_100m",
  "bfg_hq100_germany_100m.tif"
)

population_file <- path(
  project_dir,
  "01_data/risk_exposure/population_100m",
  "zensus_population_100m.tif"
)

# Build the national flood raster from state FileGDBs if it is absent.
if (!file_exists(flood_file)) {
  flood_root <- paste0(
    "01_data/risk_exposure/",
    "flood_official_unzipped"
  )

  population_tif <- paste0(
    "01_data/risk_exposure/",
    "population_100m/zensus_population_100m.tif"
  )

  output_dir_flood <- paste0(
    "01_data/risk_exposure/",
    "flood_hq100_100m"
  )

  temp_dir <- path(
    output_dir_flood,
    "temp_reprojected"
  )

  dir_create(output_dir_flood)
  dir_create(temp_dir)

  # Classic flood-area classes.
  #
  # 11–15: standard five-level classification
  # 16–17: older combined classes used in parts of Saxony
  classic_classes <- c(11, 12, 13, 14, 15, 16, 17)


  # ------------------------------------------------------------
  # 2. GDAL programs
  # ------------------------------------------------------------

  gdal_rasterize <- "gdal_rasterize"
  ogr2ogr <- "ogr2ogr"
  ogrinfo <- "ogrinfo"


  # ------------------------------------------------------------
  # 3. Population master grid
  # ------------------------------------------------------------

  pop <- rast(population_tif)
  e   <- ext(pop)


  # ------------------------------------------------------------
  # 4. Find all state folders
  # ------------------------------------------------------------

  state_dirs <- dir_ls(
    flood_root,
    type = "directory",
    recurse = FALSE,
    regexp = "Ueberflutungstiefen_DE[A-Z]{2}$"
  )

  state_codes <- sub(
    "^Ueberflutungstiefen_",
    "",
    path_file(state_dirs)
  )

  state_table <- data.frame(
    state_code = state_codes,
    state_dir  = as.character(state_dirs)
  )

  state_table <- state_table[
    order(state_table$state_code),
  ]


  # ------------------------------------------------------------
  # 5. Helper: list layers in a FileGDB
  # ------------------------------------------------------------

  get_gdb_layers <- function(gdb_path) {

    result <- processx::run(
      command = ogrinfo,
      args = c(
        "-ro",
        "-so",
        gdb_path
      )
    )

    lines <- strsplit(
      result$stdout,
      "\n",
      fixed = TRUE
    )[[1]]

    layer_lines <- grep(
      "^Layer:",
      lines,
      value = TRUE
    )

    sub(
      "^Layer:\\s*([^ ]+).*$",
      "\\1",
      layer_lines
    )
  }


  # ------------------------------------------------------------
  # 6. Helper: detect T_CLASS case-insensitively
  # ------------------------------------------------------------

  get_class_info <- function(
      gdb_path,
      layer_name
  ) {

    result <- processx::run(
      command = ogrinfo,
      args = c(
        "-ro",
        "-so",
        "-al",
        gdb_path,
        layer_name
      )
    )

    lines <- strsplit(
      result$stdout,
      "\n",
      fixed = TRUE
    )[[1]]

    field_lines <- grep(
      "^[A-Za-z_][A-Za-z0-9_]*:",
      lines,
      value = TRUE
    )

    field_names <- sub(
      ":.*$",
      "",
      field_lines
    )

    match_index <- which(
      tolower(field_names) == "t_class"
    )

    if (length(match_index) == 0) {

      return(
        list(
          name = NA_character_,
          type = NA_character_
        )
      )
    }

    selected_line <- field_lines[
      match_index[1]
    ]

    field_type <- sub(
      "^[^:]+:\\s*([^ ]+).*$",
      "\\1",
      selected_line
    )

    list(
      name = field_names[match_index[1]],
      type = field_type
    )
  }


  # ------------------------------------------------------------
  # 7. Helper: check whether raster contains data
  # ------------------------------------------------------------

  raster_has_data <- function(r) {

    f <- freq(r)

    if (is.null(f) || nrow(f) == 0) {
      return(FALSE)
    }

    !(nrow(f) == 1 && is.na(f$value[1]))
  }


  # ------------------------------------------------------------
  # 8. Rasterize one state
  # ------------------------------------------------------------

  rasterize_state <- function(
      state_code,
      state_dir
  ) {


    gdb_path <- path(
      state_dir,
      paste0(
        "Ueberflutungstiefen_",
        state_code,
        ".gdb"
      )
    )


    # ----------------------------------------------------------
    # Select the flood-depth layer for a 100-year river flood.
    # ----------------------------------------------------------

    layers <- get_gdb_layers(gdb_path)

    medium_layers <- layers[
      grepl(
        "_RW_M$",
        layers,
        ignore.case = TRUE
      )
    ]

    if (length(medium_layers) == 0) {

      stop(
        "No medium RW layer found for ",
        state_code,
        ". Available layers: ",
        paste(layers, collapse = ", ")
      )
    }

    if (length(medium_layers) > 1) {

      stop(
        "More than one medium RW layer found for ",
        state_code,
        ": ",
        paste(medium_layers, collapse = ", ")
      )
    }

    layer_name <- medium_layers[1]


    # ----------------------------------------------------------
    # Detect class field
    # ----------------------------------------------------------

    class_info <- get_class_info(
      gdb_path,
      layer_name
    )

    class_field <- class_info$name
    class_type  <- class_info$type

    if (is.na(class_field)) {

      stop(
        "No T_CLASS field found in ",
        state_code,
        " / ",
        layer_name
      )
    }


    # ----------------------------------------------------------
    # Output and temporary paths
    # ----------------------------------------------------------

    output_tif <- path(
      output_dir_flood,
      paste0(
        "bfg_hq100_",
        tolower(state_code),
        "_100m.tif"
      )
    )

    temp_gpkg <- path(
      temp_dir,
      paste0(
        "bfg_hq100_",
        tolower(state_code),
        "_epsg3035.gpkg"
      )
    )


    # ----------------------------------------------------------
    # Check an existing raster
    # ----------------------------------------------------------

    if (file_exists(output_tif)) {

      existing <- rast(output_tif)

      existing_aligned <- compareGeom(
        pop,
        existing,
        stopOnError = FALSE
      )

      existing_has_data <- raster_has_data(
        existing
      )

      if (existing_aligned && existing_has_data) {


        return(invisible(NULL))
      }


    }


    # ----------------------------------------------------------
    # Remove old temporary/output files
    # ----------------------------------------------------------

    if (file_exists(output_tif)) {
      file_delete(output_tif)
    }

    if (file_exists(temp_gpkg)) {
      file_delete(temp_gpkg)
    }


    # ----------------------------------------------------------
    # Standardize class field and reproject to EPSG:3035
    # ----------------------------------------------------------

    class_sql <- paste(
      classic_classes,
      collapse = ","
    )

    sql <- paste0(
      'SELECT *, ',
      'CAST("', class_field, '" AS INTEGER) AS flood_class ',
      'FROM "', layer_name, '" ',
      'WHERE CAST("', class_field, '" AS INTEGER) ',
      'IN (', class_sql, ')'
    )


    processx::run(
      command = ogr2ogr,
      args = c(
        "-f", "GPKG",

        "-t_srs", "EPSG:3035",
        "-dim", "XY",

        "-nln", "flood",
        "-nlt", "PROMOTE_TO_MULTI",

        "-dialect", "SQLITE",
        "-sql", sql,

        "-gt", "65536",
        "-progress",

        temp_gpkg,
        gdb_path
      )
    )


    # ----------------------------------------------------------
    # Rasterize standardized EPSG:3035 polygons
    # ----------------------------------------------------------

    rasterize_args <- c(
      "-of", "GTiff",
      "-ot", "Byte",

      "-a", "flood_class",

      "-a_srs", "EPSG:3035",

      "-te",
      format(xmin(e), scientific = FALSE),
      format(ymin(e), scientific = FALSE),
      format(xmax(e), scientific = FALSE),
      format(ymax(e), scientific = FALSE),

      "-tr", "100", "100",

      "-init", "0",
      "-a_nodata", "0",

      "-co", "TILED=YES",
      "-co", "BLOCKXSIZE=512",
      "-co", "BLOCKYSIZE=512",
      "-co", "COMPRESS=ZSTD",
      "-co", "SPARSE_OK=YES",
      "-co", "BIGTIFF=IF_SAFER",
      "-co", "NUM_THREADS=ALL_CPUS",

      temp_gpkg,
      output_tif,
      "-l", "flood"
    )


    processx::run(
      command = gdal_rasterize,
      args = rasterize_args
    )


    # ----------------------------------------------------------
    # Validate output
    # ----------------------------------------------------------

    flood <- rast(output_tif)

    aligned <- compareGeom(
      pop,
      flood,
      stopOnError = FALSE
    )

    if (!aligned) {

      stop(
        "Output raster is not aligned for ",
        state_code
      )
    }

    has_data <- raster_has_data(flood)

    if (!has_data) {

      stop(
        "Output raster is empty for ",
        state_code
      )
    }


    # ----------------------------------------------------------
    # Delete temporary vector file
    # ----------------------------------------------------------

    if (file_exists(temp_gpkg)) {
      file_delete(temp_gpkg)
    }


  }


  # ------------------------------------------------------------
  # 9. Process all states
  # ------------------------------------------------------------

  for (i in seq_len(nrow(state_table))) {
    rasterize_state(
      state_code = state_table$state_code[i],
      state_dir = state_table$state_dir[i]
    )
  }

  # ------------------------------------------------------------
  # 10. Create national VRT mosaic and GeoTIFF
  # ------------------------------------------------------------

  gdalbuildvrt <- "gdalbuildvrt"
  gdal_translate <- "gdal_translate"

  state_tifs <- dir_ls(
    output_dir_flood,
    regexp = "bfg_hq100_de[a-z]{2}_100m\\.tif$"
  )

  if (length(state_tifs) != 16) {
    stop(
      "Expected 16 state rasters, but found ",
      length(state_tifs),
      "."
    )
  }

  national_vrt <- path(
    output_dir_flood,
    "bfg_hq100_germany_100m.vrt"
  )

  national_tif <- path(
    output_dir_flood,
    "bfg_hq100_germany_100m.tif"
  )

  if (file_exists(national_vrt)) {
    file_delete(national_vrt)
  }

  if (file_exists(national_tif)) {
    file_delete(national_tif)
  }


  processx::run(
    command = gdalbuildvrt,
    args = c(
      "-srcnodata", "0",
      "-vrtnodata", "0",
      national_vrt,
      state_tifs
    )
  )


  processx::run(
    command = gdal_translate,
    args = c(
      "-of", "GTiff",
      "-ot", "Byte",

      "-co", "TILED=YES",
      "-co", "BLOCKXSIZE=512",
      "-co", "BLOCKYSIZE=512",
      "-co", "COMPRESS=ZSTD",
      "-co", "SPARSE_OK=YES",
      "-co", "BIGTIFF=IF_SAFER",
      "-co", "NUM_THREADS=ALL_CPUS",

      national_vrt,
      national_tif
    )
  )

}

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
  
  result <- exact_extract(
    depth_raster,
    polygons,
    fun = "max"
  )
  
  result[
    is.na(result)
  ] <- 0
  
  as.numeric(result)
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

plz <- st_make_valid(plz)
plz <- st_transform(plz, 3035)

# Read and prepare rasters -------------------------------------------------


flood <- rast(
  flood_file
)

population <- rast(
  population_file
)

if (
  !compareGeom(
    flood,
    population,
    stopOnError = FALSE
  )
) {
  stop(
    "Flood and population rasters are not aligned."
  )
}


# Assign one depth in metres to each flood-depth class.

# Classes 11–15:
# 11 = 0–0.5 m
# 12 = >0.5–1 m
# 13 = >1–2 m
# 14 = >2–4 m
# 15 = >4 m
#
# Saxony legacy classes:
# 16 = >0.5–2 m
# 17 = >2 m

depth_lookup <- data.frame(
  flood_class = c(
    11, 12, 13, 14, 15, 16, 17
  ),
  depth_m_approx = c(
    0.25,
    0.75,
    1.50,
    3.00,
    5.00,
    1.25,
    3.00
  )
)

depth_m <- terra::subst(
  flood,
  from = depth_lookup$flood_class,
  to = depth_lookup$depth_m_approx
)

names(depth_m) <- "depth_m"
names(population) <- "population"


# Keep HQ100 flood depths within 300 m of populated cells.
distance_to_populated <- terra::distance(ifel(population > 0, 1, NA))
near_population <- ifel(
  distance_to_populated <= 300 & !is.na(depth_m),
  depth_m,
  NA
)

plz_exposure <- data.frame(
  plz = plz$plz,
  flood_hq100_max_depth_near_population_300m = extract_max_depth(near_population, plz)
)

write.csv(
  plz_exposure,
  "../data/indicators/bfg_hq100_exposure_by_plz.csv",
  row.names = FALSE,
  na = ""
)
