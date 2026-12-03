# theme.R
# The look of every chart in the report: colors, fonts, and one ggplot theme.
# Every script that draws a chart starts with source("R/theme.R").

library(ggplot2)

# Page colors. These match report.css so a chart sits on the page with no box around it.
page_background <- "#FAF7F2"
ink_primary     <- "#2B2620"   # titles and values
ink_secondary   <- "#5E564C"   # subtitles and axis titles
ink_muted       <- "#8A8176"   # tick labels and captions
hairline        <- "#E6DFD3"   # gridlines

# Series colors in a fixed order. Slot 1 is always the series the chart is about.
# This order passed a colorblind check for bars and lines.
# Ochre is light on the beige page, so anything drawn in ochre gets a direct label.
series_colors <- c(
  terracotta = "#C4502A",
  slate      = "#2B5F94",
  olive      = "#6B8E23",
  plum       = "#8E4F8A",
  ochre      = "#D9A11A"
)

# Gray for everything that is context and not the story.
context_gray <- "#CFC7BA"

# Scatter plots compare every color with every other, and only these 3 pass that check.
# With 4 or more groups, use small multiples (one group highlighted per panel) instead.
scatter_colors <- c("#C4502A", "#3B78B0", "#E0A526")

# The outcome. Lapsed customers are the story, so they get the accent color.
outcome_colors <- c(Returned = "#2B5F94", Lapsed = "#C4502A")

# Diverging scale for loadings and correlations: slate below zero, terracotta above.
diverging_low  <- "#2B5F94"
diverging_mid  <- "#EFEAE2"
diverging_high <- "#C4502A"

# Use Avenir Next when the computer has it, otherwise the default sans font.
chart_font <- if ("Avenir Next" %in% systemfonts::system_fonts()$family) {
  "Avenir Next"
} else {
  "sans"
}

# One theme for every chart: quiet grid, left-aligned titles, legend on top.
theme_journey <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = chart_font) +
    theme(
      plot.background       = element_rect(fill = page_background, color = NA),
      panel.background      = element_rect(fill = page_background, color = NA),
      panel.grid.major      = element_line(color = hairline, linewidth = 0.35),
      panel.grid.minor      = element_blank(),
      axis.text             = element_text(color = ink_muted),
      axis.title            = element_text(color = ink_secondary),
      plot.title            = element_text(color = ink_primary, face = "bold",
                                           size = rel(1.2)),
      plot.subtitle         = element_text(color = ink_secondary, margin = margin(b = 12)),
      plot.caption          = element_text(color = ink_muted, hjust = 0, size = rel(0.8)),
      plot.title.position   = "plot",   # titles line up with the left edge of the image
      plot.caption.position = "plot",
      legend.position       = "top",
      legend.justification  = "left",
      legend.title          = element_blank(),
      legend.text           = element_text(color = ink_secondary),
      strip.text            = element_text(color = ink_primary, face = "bold", hjust = 0),
      plot.margin           = margin(16, 20, 12, 16)
    )
}

# Save a chart to figures/ as a sharp PNG. The report draws charts inline, and
# these files are only for the README.
save_chart <- function(plot, file_name, width = 8, height = 5) {
  ggsave(
    filename = file.path("figures", file_name),
    plot     = plot,
    width    = width,
    height   = height,
    dpi      = 300,
    device   = ragg::agg_png,
    bg       = page_background
  )
}
