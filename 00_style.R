# Shared chart and table style for 09_figures.R and 10_tables.R

library(tidyverse)
library(scales)

# Font: Inter (Google Fonts' "Inter 18pt" cut preferred); falls back to the default sans font if Inter isn't installed
font_family <- intersect(c("Inter 18pt", "Inter", "Inter 24pt", "Inter 28pt"),
                         systemfonts::system_fonts()$family)[1]
if (is.na(font_family)) font_family <- "sans"

# Text colors
ink     <- "#1a1a1a"   # titles, key values
ink_2   <- "#52514e"   # subtitles, labels
muted   <- "#898781"   # notes and sources
rule    <- "#d3d1c7"   # table lines
shade   <- "#f1efe8"   # highlighted table rows

# One color per concept, matching the maps
col_food_insecurity <- "#54278F"   # purple (food insecurity map)
col_hardship        <- "#2A9DA6"   # teal (high economic hardship)
col_affordability   <- "#2E6B34"   # green (grocery share of income)
col_far             <- "#C99A06"   # gold (far from a supermarket)
col_city_site       <- "#E0A526"   # gold star (city-selected sites)
gray_lt             <- "#d3d1c7"
gray_md             <- "#a9a7a1"

byline <- "Analysis: Dan Lasky"

theme_news <- function(base_size = 11.5) {
  theme_minimal(base_size = base_size, base_family = font_family) +
    theme(
      plot.title            = element_text(face = "bold", colour = ink, size = rel(1.45),
                                           margin = margin(b = 4), lineheight = 1.1),
      plot.subtitle         = element_text(colour = ink_2, size = rel(1), lineheight = 1.25,
                                           margin = margin(b = 14)),
      plot.caption          = element_text(colour = muted, size = rel(0.72), hjust = 0,
                                           lineheight = 1.3, margin = margin(t = 14)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.text.x           = element_blank(),
      axis.text.y           = element_text(colour = ink, size = rel(0.95), hjust = 0),
      axis.title            = element_blank(),
      axis.ticks            = element_blank(),
      panel.grid            = element_blank(),
      legend.position       = "top",
      legend.justification  = "left",
      legend.title          = element_blank(),
      legend.text           = element_text(colour = ink_2, size = rel(0.85)),
      legend.key.size       = unit(10, "pt"),
      legend.margin         = margin(0, 0, 4, 0),
      strip.text            = element_text(face = "bold", colour = ink, hjust = 0,
                                           size = rel(1), margin = margin(t = 8, b = 2)),
      plot.background       = element_rect(fill = "white", colour = NA),
      plot.margin           = margin(18, 22, 14, 18)
    )
}

update_geom_defaults("text", list(family = font_family, colour = ink))

# Save at blog width (7-in)
save_news <- function(plot, file, height, width = 7) {
  dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
  ggsave(file, plot, width = width, height = height, dpi = 200, bg = "white", device = dev)
}

# Wrap long text to fit the 7-in width
wrap_sub <- function(x, width = 82) str_wrap(x, width)
wrap_cap <- function(note, source, width = 104) {
  paste0(str_wrap(note, width), "\n", str_wrap(paste0("Source: ", source, ". ", byline), width))
}

# Formatting
pct  <- function(x, digits = 0) paste0(formatC(x, format = "f", digits = digits), "%")
num  <- function(x) formatC(round(x), format = "d", big.mark = ",")
