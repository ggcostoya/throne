# Shared look for the plots in the throne articles. Each article sources this
# file in its (hidden) setup chunk, so the code shown in the articles stays
# plain ggplot2: run elsewhere, it gives the same plots in ggplot2's default look.

library(ggplot2)

# Assistant (the site's font) when the system has it, else the default sans
plot_font <- if (requireNamespace("systemfonts", quietly = TRUE) &&
                 "Assistant" %in% systemfonts::system_fonts()$family) {
  "Assistant"
} else {
  "sans"
}

ink <- "#1d1730"      # text, axes
muted <- "#6b6478"    # tick labels, legends
hairline <- "#ece6ee" # grid lines
purple <- "#3b0f70"   # magma: strips, single-colour geoms
accent <- "#b73779"   # magma: highlights

theme_set(
  theme_minimal(base_size = 12, base_family = plot_font) +
    theme(
      text = element_text(colour = ink),
      axis.title = element_text(colour = ink),
      axis.text = element_text(colour = muted),
      axis.line = element_line(colour = ink, linewidth = 0.4),
      axis.ticks = element_line(colour = ink, linewidth = 0.4),
      # set on panel.grid (not .major) so a plot can drop all grid lines
      # with theme(panel.grid = element_blank())
      panel.grid = element_line(colour = hairline, linewidth = 0.4),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", colour = purple, hjust = 0,
                                size = rel(0.95)),
      legend.title = element_text(colour = ink, size = rel(0.9)),
      legend.text = element_text(colour = muted, size = rel(0.85)),
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(8, 8, 8, 8)
    )
)

# single-colour geoms (points, lines, bars...) in magma purple
for (g in c("point", "line", "path", "boxplot", "violin", "smooth")) {
  update_geom_defaults(g, aes(colour = purple))
}
for (g in c("bar", "col", "area", "ribbon")) {
  update_geom_defaults(g, aes(fill = purple))
}

# default colour scales: magma, stopping short of its near-white end
options(
  ggplot2.continuous.colour = function(...)
    scale_colour_viridis_c(option = "magma", end = 0.9, ...),
  ggplot2.continuous.fill = function(...)
    scale_fill_viridis_c(option = "magma", ...),
  ggplot2.discrete.colour = function(...)
    scale_colour_viridis_d(option = "magma", begin = 0.15, end = 0.8, ...),
  ggplot2.discrete.fill = function(...)
    scale_fill_viridis_d(option = "magma", begin = 0.15, end = 0.8, ...)
)
