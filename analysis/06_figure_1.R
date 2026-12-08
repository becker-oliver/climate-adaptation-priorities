# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Figure 1. Local hazard exposure
#
# Draw the seven exposure maps from the postcode data.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)
library(sf)
library(ggplot2)
library(scico)
library(patchwork)

# 1. Read the postcode boundaries and map inputs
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
wide <- read_csv(file.path(intermediate_dir, "postcode_exposure.csv"), col_types = cols(plz = col_character()))
wide <- wide[match(geo$plz, wide$plz), ]

# 2. Fig. 1  Local hazard exposure
# # # # # # # # # # # # # # # # #

# Arrange the seven maps and their common color legend in a two-row grid
keys <- c("COA", "FLO", "RAI", "HEA", "DRO", "FOR", "BIO")
labs <- c(
  "Coastal flood depth", "River flood depth", "Extreme rainfall",
  "Hot-day frequency", "Soil-moisture deficit", "Forest canopy loss",
  "Biodiversity impairment"
)
plots <- list()
scale <- function(guide = "none") {
  scale_fill_scico(
    palette = "broc", limits = c(-4, 4), breaks = c(-4, -2, 0, 2, 4),
    midpoint = 0, oob = scales::squish, na.value = "#c7c7c7", name = NULL, guide = guide
  )
}
for (i in seq_along(keys)) {
  d <- geo
  d$value <- wide[[keys[i]]]
  d$panel <- labs[i]
  plots[[i]] <- ggplot(d) +
    geom_sf(aes(fill = value), colour = NA) +
    facet_wrap(~panel) +
    scale() +
    coord_sf(datum = NA, expand = FALSE) +
    theme_void(base_size = 12) +
    theme(
      strip.background = element_rect(fill = "grey95", colour = "grey75", linewidth = .4),
      strip.text = element_text(
        face = "bold", size = 12.5, colour = "grey15", margin = margin(8, 3, 8, 3)
      ),
      panel.border = element_rect(fill = NA, colour = "grey75", linewidth = .4),
      plot.margin = margin(2.5, 1, 2.5, 1)
    )
}
legend_source <- ggplot(data.frame(x = 1, y = 1, value = 0), aes(x, y, fill = value)) +
  geom_tile() +
  scale(guide_colorbar(
    direction = "vertical", barheight = grid::unit(5.8, "cm"),
    barwidth = grid::unit(.8, "cm"), ticks = TRUE, frame.colour = "grey65"
  )) +
  theme_void() +
  theme(legend.position = "right", legend.text = element_text(size = 13), legend.margin = margin(0, 0, 0, 0))
lg <- cowplot::get_plot_component(legend_source, "guide-box-right")
legend <- ggplot(data.frame(x = 0, y = 0, panel = "Standardized exposure"), aes(x, y)) +
  geom_blank() +
  facet_wrap(~panel) +
  annotation_custom(lg, xmin = .15, xmax = .85, ymin = .05, ymax = .86) +
  annotate("text", x = .5, y = .94, label = "(sample SD units)", size = 3.85) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  theme_void(base_size = 12) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      face = "bold", size = 12.5, colour = "grey15", margin = margin(8, 3, 8, 3)
    ),
    plot.margin = margin(2.5, 1, 2.5, 1)
  )
g <- wrap_plots(c(plots, list(legend)), ncol = 4, nrow = 2)
ggsave(
  file.path(figures_dir, "bws_spatial_risk_exposure_current.png"), g,
  width = 12.5, height = 8.5, dpi = 400, bg = "white"
)
