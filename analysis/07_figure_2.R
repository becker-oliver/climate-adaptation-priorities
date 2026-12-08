# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Figure 2. Adaptation priorities and exposure associations
#
# Draw the pooled-model predictions saved by script 04.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)
library(ggplot2)
library(patchwork)

pd <- read_csv(file.path(intermediate_dir, "figure_2_predictions.csv"))

# Use the same domain order in both panels, based on first-choice probabilities.
baseline <- filter(pd, metric == "first_choice")
ord <- baseline$label[order(baseline$estimate)]

# Scale every text element by the same factor
text_scale <- 1.10
base <- theme_classic(base_size = 10.5 * text_scale, base_family = "Helvetica") +
  theme(
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text = element_text(size = 10.5 * text_scale, colour = "#24282b"),
    axis.text.y = element_text(size = 10.5 * text_scale, margin = margin(r = 8)),
    axis.title.x = element_text(size = 10.5 * text_scale, margin = margin(t = 10)),
    axis.line.x = element_line(linewidth = .35, colour = "#8e969c"),
    axis.ticks = element_line(linewidth = .35),
    plot.margin = margin(7, 8, 7, 4),
    panel.border = element_rect(fill = NA, colour = "#c9ced2", linewidth = .35),
    strip.background = element_rect(fill = "#f0f2f3", colour = "#c9ced2", linewidth = .35),
    strip.text = element_text(size = 11 * text_scale, face = "bold", margin = margin(t = 8, b = 8)),
    panel.spacing = grid::unit(0, "pt")
  )

plot_pooled_panel <- function(metric, right = FALSE) {
  z <- filter(pd, metric == !!metric)
  z$label <- factor(z$label, levels = ord)
  z$panel <- if (right) "(b)  Changes with higher exposure" else "(a)  Adaptation priorities"
  if (metric == "first_choice") {
    z <- z |> mutate(across(c(estimate, lower95, upper95), ~ 100 * .x))
    z$display <- sprintf("%.1f%%", z$estimate)
    ref <- 100 / 7
    off <- .6
    mx <- max(z$upper95)
    lim <- c(0, ceiling((mx + 6) / 5) * 5)
    br <- seq(0, lim[2], 10)
    xl <- "Probability of being selected first (%)"
  }
  if (metric == "relative_probability_change") {
    z$display <- sprintf("%+.1f%%", z$estimate)
    ref <- 0
    off <- .35
    lim <- c(min(-.5, min(z$lower95) - .4), ceiling((max(z$upper95) + 8) / 5) * 5)
    br <- scales::breaks_pretty(5)
    xl <- "Relative change in first-choice probability\nper 1 SD higher exposure (%)"
  }
  col <- if (right) "#A45D2D" else "#246481"
  dot <- if (right) "#91491E" else "#174A62"
  z$textpos <- z$upper95 + off
  p <- ggplot(z, aes(estimate, label)) +
    geom_vline(xintercept = ref, linetype = "dashed", colour = "#b8c0c6", linewidth = .35) +
    geom_errorbar(aes(xmin = lower95, xmax = upper95), orientation = "y", width = .16, linewidth = .55, colour = col) +
    geom_point(size = 1.8, colour = dot) +
    geom_text(
      aes(x = textpos, label = display), hjust = 0,
      size = 3.35 * text_scale, family = "Helvetica", colour = dot
    ) +
    scale_y_discrete(limits = ord, expand = expansion(add = .65)) +
    labs(x = xl, y = NULL) +
    facet_wrap(~panel) +
    base
  p <- p + scale_x_continuous(limits = lim, breaks = br, expand = expansion(mult = c(.01, .02)))
  if (right) p <- p + theme(axis.text.y = element_blank())
  p
}
fig2 <- plot_pooled_panel("first_choice") + plot_pooled_panel("relative_probability_change", TRUE) +
  plot_layout(widths = c(1, 1.13))
ggsave(
  file.path(figures_dir, "T13_coastal_reference_first_choice_relative_probability_change.png"), fig2,
  width = 225, height = 106.25, units = "mm", dpi = 600, bg = "white"
)
