################################################################################
# Script:  theme_parks.R
# Author:  Emre Kocer
#
# Purpose: The shared color palette and ggplot2 theme for the National Parks
#          figures, so every chart reads as one system.
#
# Inputs:  options(parks.dark = TRUE) switches to the dark palette
# Outputs: park_palette(), park_cols, park_greens, theme_parks(), park_caption
#
# Color roles (explained under "Design choices" on the Data & Methods page):
#   green   how much: one light-to-dark ramp, darker = more
#   gold    the one thing the chart is about; everything else is gray
#   purple  decline, on a purple - gray - green scale for decline vs. growth
#           (a PRGn-style pair that stays readable with red-green color
#           blindness)
#
# Every chart is drawn twice on the website, once on white and once for the
# site's dark mode. The saved pngs always use the light palette.
################################################################################

library(ggplot2)

# palette ----------------------------------------------------------------------
# Same names in both modes, so plot code never needs to know which one it gets.
park_palette <- function(dark = FALSE) {
  light_cols <- list(
    ink      = "#0b0b0b",  # titles, primary text
    ink_2    = "#52514e",  # subtitles, axis text
    ink_3    = "#8a8984",  # captions, muted labels
    grid     = "#e7e6e2",  # hairline gridlines
    context  = "#c3c2bd",  # de-emphasized marks
    green    = "#2f7a57",  # main series
    gold     = "#b8862a",  # highlight / accent (3.2:1 on white)
    purple   = "#762a83",  # decline pole
    mid      = "#f0efec",  # shaded bands, diverging midpoint
    bg       = "white",    # plot background, point fills, tile gaps
    greens   = c("#e3efe7", "#c3dccb", "#9cc4aa", "#74aa88", "#4f8f6a",
                 "#2f7a57", "#226447", "#174f37", "#0e3a28"),
    diverge5 = c("#762a83", "#c2a5cf", "#ecebe7", "#8fc29f", "#2f7a57")  # decline -> growth
  )
  dark_cols <- list(
    ink      = "#ece6d8",
    ink_2    = "#c3c8c0",
    ink_3    = "#97a39b",
    grid     = "#2a4236",
    context  = "#5b6d63",
    green    = "#6fbf95",
    gold     = "#d9ad4f",
    purple   = "#b78bd0",
    mid      = "#1d3429",
    bg       = "#16291f",
    greens   = c("#1f3a2d", "#26493a", "#2e5c48", "#397357", "#4a8b69",
                 "#5fa47d", "#7cbe95", "#a3d6b4", "#d0eedb"),
    diverge5 = c("#b78bd0", "#5e4470", "#2b3c34", "#2f6b4f", "#5aae82")
  )
  if (dark) dark_cols else light_cols
}
park_cols   <- park_palette(isTRUE(getOption("parks.dark")))
park_greens <- park_cols$greens   # low -> high (light to dark; dark mode: dark to light)

# theme ------------------------------------------------------------------------
theme_parks <- function(base_size = 11, dark = isTRUE(getOption("parks.dark"))) {
  pc <- park_palette(dark)
  theme_minimal(base_size = base_size) +
    theme(
      text               = element_text(color = pc$ink_2),
      plot.title         = element_text(color = pc$ink, face = "bold",
                                        size = rel(1.25), margin = margin(b = 4)),
      plot.subtitle      = element_text(color = pc$ink_2, size = rel(.95),
                                        margin = margin(b = 12), lineheight = 1.1),
      plot.caption       = element_text(color = pc$ink_3, size = rel(.72),
                                        hjust = 0, margin = margin(t = 10)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.text          = element_text(color = pc$ink_2),
      axis.title         = element_text(color = pc$ink_2, size = rel(.9)),
      panel.grid.major   = element_line(color = pc$grid, linewidth = .35),
      panel.grid.minor   = element_blank(),
      strip.text         = element_text(color = pc$ink, face = "bold",
                                        hjust = 0, size = rel(.9)),
      legend.title       = element_text(color = pc$ink_2, size = rel(.85)),
      legend.text        = element_text(color = pc$ink_2, size = rel(.8)),
      plot.background    = element_rect(fill = pc$bg, color = NA),
      plot.margin        = margin(14, 18, 10, 14)
    )
}

# standard caption
park_caption <- "Source: National Park Service, IRMA Visitor Use Statistics (recreation visits, 1980-2025). Chart: Emre Kocer"
