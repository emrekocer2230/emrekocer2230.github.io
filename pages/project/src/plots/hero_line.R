################################################################################
# Script:  hero_line.R
# Author:  Emre Kocer
#
# Purpose: The line across the top banner of the story page: total yearly visits
#          to the 63 National Parks, 1980-2025, as a plain SVG path with no axes
#          or labels.
#
# Inputs:  np_annual (from 00_setup.R)
# Outputs: figs/hero-line.svg
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

hero <-
  np_annual |>
  group_by(year) |>
  summarize(visits = sum(recreation_visits) / 1e6, .groups = "drop")

# drawing area (SVG units); the line runs a little past both edges so it
# bleeds off the banner instead of stopping short
W <- 1200; H <- 260
x_of <- function(yr) -12 + (yr - 1980) / (2025 - 1980) * (W + 24)
y_of <- function(v)  H - 16 - (v - 50) / (100 - 50) * (H - 40)

pts  <- sprintf("%.1f,%.1f", x_of(hero$year), y_of(hero$visits))
path <- paste0("M", paste(pts, collapse = " L"))

svg <- c(
  sprintf('<svg class="hero-line" viewBox="0 0 %d %d" preserveAspectRatio="none" xmlns="http://www.w3.org/2000/svg" aria-hidden="true" focusable="false">', W, H),
  sprintf('<path class="hl-line" pathLength="1" d="%s"/>', path),
  "</svg>"
)

writeLines(svg, here::here("pages", "project", "figs", "hero-line.svg"))
