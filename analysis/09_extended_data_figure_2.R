# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#
#   Extended Data Figure 2. Adaptation priorities by survey sequence
#
# Draw the two sets of predictions saved by script 04.
#
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #

# Load packages
library(dplyr)
library(readr)
library(ggplot2)
library(patchwork)

pd <- read_csv(file.path(intermediate_dir, "extended_data_figure_2_predictions.csv"))
groups <- c("BWS first", "Coastal choice experiment first")
pd$group <- factor(pd$group, levels = groups)

# Order the domains by their first-choice probabilities in the BWS-first group.
baseline <- filter(pd, metric == "first_choice", group == groups[1])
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

# Draw one panel for each outcome, with a common domain order
panel_metrics <- c("first_choice", "relative_probability_change")
sequence_panels <- list()
for (panel_metric in panel_metrics) {
  right <- panel_metric == "relative_probability_change"
  z <- filter(pd, metric == panel_metric)
  z$y <- match(z$label, ord) + ifelse(z$group == groups[1], .15, -.15)
  z$panel <- if (right) "(b)  Changes with higher exposure" else "(a)  Adaptation priorities"
  if (!right) {
    z <- z |> mutate(across(c(estimate, lower95, upper95), ~ 100 * .x))
    ref <- 100 / 7
    off <- .6
    lim <- c(0, ceiling((max(z$upper95) + 6) / 5) * 5)
    br <- scales::breaks_pretty(5)
    xl <- "Probability of being selected first (%)"
    z$display <- sprintf("%.1f%%", z$estimate)
  } else {
    ref <- 0
    off <- .35
    lim <- c(min(-.5, min(z$lower95) - 1), max(z$upper95) + 15)
    br <- scales::breaks_pretty(5)
    xl <- "Relative change in first-choice probability\nper 1 SD higher exposure (%)"
    z$display <- sprintf("%+.1f%%", ifelse(abs(z$estimate) < .05, 0, z$estimate))
  }
  z$text_position <- z$upper95 + off
  p <- ggplot(z, aes(estimate, y, colour = group, shape = group)) +
    geom_vline(xintercept = ref, linetype = "dashed", colour = "#b8c0c6", linewidth = .35) +
    geom_errorbar(aes(xmin = lower95, xmax = upper95), orientation = "y", width = .11, linewidth = .5) +
    geom_point(size = 1.8) +
    geom_text(
      aes(x = text_position, label = display), hjust = 0,
      size = 3.1 * text_scale, family = "Helvetica", show.legend = FALSE
    ) +
    scale_y_continuous(breaks = 1:7, labels = ord, limits = c(.4, 7.6), expand = c(0, 0)) +
    scale_x_continuous(limits = lim, breaks = br, expand = expansion(mult = c(.01, .02))) +
    scale_colour_manual(values = c("#246481", "#A45D2D"), name = NULL) +
    scale_shape_manual(values = c(16, 17), name = NULL) +
    labs(x = xl, y = NULL) +
    facet_wrap(~panel) +
    base
  if (right) p <- p + theme(axis.text.y = element_blank())
  sequence_panels[[panel_metric]] <- p
}
g <- (sequence_panels[["first_choice"]] + sequence_panels[["relative_probability_change"]]) +
  plot_layout(widths = c(1, 1.13), guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 10 * text_scale),
    legend.margin = margin(3, 0, 0, 0)
  )
ggsave(
  file.path(figures_dir, "BWS_globio_cross_order_comparison.png"), g,
  width = 225, height = 135, units = "mm", dpi = 600, bg = "white"
)
