################################################################################
# Script Name: theme_parks.R
# Author: Emre Kocer
# GitHub: emrekocer2230
#
# Purpose: Shared ggplot2 theme and color palette for the national park
#          project figures, so every plot reads as one system.
#
# Color logic (see "Design choices" on the Data & Methods page):
#   - one hue (blue) for magnitude, light = low, dark = high
#   - one accent (orange) for the thing the plot is about; everything else gray
#   - blue <-> red with a gray midpoint for growth vs. decline
################################################################################

library(ggplot2)

# palette ----------------------------------------------------------------------
park_cols <- list(
  ink       = "#0b0b0b",  # titles, primary text
  ink_2     = "#52514e",  # subtitles, axis text
  ink_3     = "#8a8984",  # captions, muted labels
  grid      = "#e7e6e2",  # hairline gridlines
  context   = "#c3c2bd",  # de-emphasized marks
  blue      = "#2a78d6",  # main series
  orange    = "#eb6834",  # highlight / accent
  red       = "#e34948",  # decline pole
  mid       = "#f0efec"   # diverging midpoint (no change)
)

# sequential blue ramp, light -> dark
park_blues <- c("#cde2fb", "#9ec5f4", "#6da7ec", "#3987e5",
                "#2a78d6", "#1c5cab", "#184f95", "#104281", "#0d366b")

# theme ------------------------------------------------------------------------
theme_parks <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      text               = element_text(color = park_cols$ink_2),
      plot.title         = element_text(color = park_cols$ink, face = "bold",
                                        size = rel(1.25), margin = margin(b = 4)),
      plot.subtitle      = element_text(color = park_cols$ink_2, size = rel(.95),
                                        margin = margin(b = 12), lineheight = 1.1),
      plot.caption       = element_text(color = park_cols$ink_3, size = rel(.72),
                                        hjust = 0, margin = margin(t = 10)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.text          = element_text(color = park_cols$ink_2),
      axis.title         = element_text(color = park_cols$ink_2, size = rel(.9)),
      panel.grid.major   = element_line(color = park_cols$grid, linewidth = .35),
      panel.grid.minor   = element_blank(),
      strip.text         = element_text(color = park_cols$ink, face = "bold",
                                        hjust = 0, size = rel(.9)),
      legend.title       = element_text(color = park_cols$ink_2, size = rel(.85)),
      legend.text        = element_text(color = park_cols$ink_2, size = rel(.8)),
      plot.background    = element_rect(fill = "white", color = NA),
      plot.margin        = margin(14, 18, 10, 14)
    )
}

# standard caption
park_caption <- "Source: National Park Service, IRMA Visitor Use Statistics (recreation visits, 1980-2025). Chart: Emre Kocer"
