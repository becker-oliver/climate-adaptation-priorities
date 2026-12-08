# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Extended Data Figure 1. Geographical coverage
#
# Map the number of respondents per postcode area.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)
library(sf)
library(ggplot2)

# 1. Read the postcode boundaries
# # # # # # # # # # # # # # # # # # # # # # # #

# Download the boundary file if it is missing
if (!file.exists(boundary_file)) {
  download.file(
    "https://raw.githubusercontent.com/tdudek/de-plz-geojson/56cb0a70dda59455ed11f0b0eeaf4bcaca125aa7/plz-5stellig.geojson",
    boundary_file, mode = "wb"
  )
}
geo <- st_read(boundary_file) |> select(plz)
geo$plz <- sprintf("%05d", as.integer(geo$plz))

# 2. Map survey coverage
# # # # # # # # # # # # # # # # # # # # # # # #

# Group respondent counts into the categories displayed on the map.
categories <- c("0", "1", "2-4", "5-9", "10-19", "20+")
counts <- read_csv(
  file.path(intermediate_dir, "postcode_counts.csv"),
  col_types = cols(plz = col_character())
)
p <- left_join(geo, counts, by = "plz") |>
  st_transform(3035)
p$category <- cut(coalesce(p$n, 0L), c(-1, 0, 1, 4, 9, 19, Inf), labels = categories)

g <- ggplot(p) +
  geom_sf(aes(fill = category), colour = NA) +
  scale_fill_manual(
    values = c(
      "0" = "#eceeef", "1" = "#c6dbef", "2-4" = "#8cb9d8",
      "5-9" = "#4b91bf", "10-19" = "#226595", "20+" = "#113c60"
    ),
    drop = FALSE, name = "Respondents per\npostal code area"
  ) +
  coord_sf(datum = NA) +
  theme_void(base_size = 12) +
  theme(legend.position = "right", plot.margin = margin(8, 8, 8, 8))
ggsave(file.path(figures_dir, "postal_coverage.png"), g, width = 8, height = 9, bg = "white")
