# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Building the postcode-level exposure table
#
# Join the seven exposure indicator tables by postcode.
# Script 02 links the resulting table to the survey responses.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)
library(sf)

# 1. List the postcodes
# # # # # # # # # # #

# Read the postcodes from the boundary file and keep leading zeros
boundaries <- st_read(boundary_file)
indicators <- data.frame(plz = sprintf("%05d", as.integer(boundaries$plz)))

# 2. Assemble the exposure indicators
# # # # # # # # # # # # # # # # # # #

# Read PLZ as text so leading zeros are preserved
postcode_type <- cols(plz = col_character())

coastal_flood <- read_csv(
  file.path(indicator_dir, "plz_coastal_flood_exposure_ecfas_extended.csv"),
  col_types = postcode_type
)
river_flood <- read_csv(
  file.path(indicator_dir, "bfg_hq100_exposure_by_plz.csv"),
  col_types = postcode_type
)
drought <- read_csv(
  file.path(indicator_dir, "plz_drought_exposure_ufz_2020_2024.csv"),
  col_types = postcode_type
)
heavy_rain <- read_csv(
  file.path(indicator_dir, "plz_heavy_rain_exposure_dwd.csv"),
  col_types = postcode_type
)
forest <- read_csv(
  file.path(indicator_dir, "plz_forest_loss.csv"),
  col_types = postcode_type
)
heat <- read_csv(
  file.path(indicator_dir, "plz_heat_exposure.csv"),
  col_types = postcode_type
)
biodiversity <- read_csv(
  file.path(indicator_dir, "plz_globio_biodiversity_2020.csv"),
  col_types = postcode_type
)

# Set forest loss to zero in postcodes without forest.
forest$forest_loss_share_forest[which(forest$forest_absent == 1)] <- 0

# Join the indicator tables by postcode
indicators <- indicators |>
  left_join(coastal_flood, by = "plz") |>
  left_join(river_flood, by = "plz") |>
  left_join(drought, by = "plz") |>
  left_join(heavy_rain, by = "plz") |>
  left_join(forest, by = "plz") |>
  left_join(heat, by = "plz") |>
  left_join(biodiversity, by = "plz")

# 3. Save the postcode exposure table
# # # # # # # # # # # # # # # # # # #

write_csv(indicators, file.path(intermediate_dir, "postcode_indicators.csv"))
