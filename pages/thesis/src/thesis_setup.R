################################################################################
# Script:  thesis_setup.R
# Author:  Emre Kocer
#
# Purpose: Loads the libraries, the shared theme and the figure data that every
#          thesis figure script uses. Each figure script sources this file
#          first.
#
# Inputs:  pages/thesis/data/*.Rds (built by src/data/build_thesis_data.R if
#          they are missing)
# Outputs: thesis_cols, thesis_caption_* helpers, the figure data frames
#
# Colors follow the thesis PDF (red #b90023 and near-black), not the Parks
# palette. Setting options(parks.dark = TRUE) gives the dark-mode versions.
################################################################################

library(here)
library(dplyr)
library(ggplot2)
library(ggiraph)

source(here::here("pages", "project", "src", "functions", "save_plot_as_png.R"))
source(here::here("pages", "project", "src", "functions", "theme_parks.R"))

# figure data ------------------------------------------------------------------
data_dir <- here::here("pages", "thesis", "data")
if (!file.exists(file.path(data_dir, "marian_neisser_2000.Rds"))) {
  source(here::here("pages", "thesis", "src", "data", "build_thesis_data.R"))
}
marian_neisser <- readRDS(file.path(data_dir, "marian_neisser_2000.Rds"))
exp1_predicted <- readRDS(file.path(data_dir, "exp1_predicted.Rds"))
exp2_predicted <- readRDS(file.path(data_dir, "exp2_predicted.Rds"))
exp3_predicted <- readRDS(file.path(data_dir, "exp3_predicted.Rds"))

# colors from the thesis -------------------------------------------------------
# red = the home language (Russian, Turkish) or the social media generation,
# black = English or the pre-internet generation
dark_mode   <- isTRUE(getOption("parks.dark"))
thesis_cols <- if (dark_mode) {
  list(red = "#f0647a", black = "#ece6d8", bg = park_cols$bg)
} else {
  list(red = "#b90023", black = "#111111", bg = "white")
}

theme_set(theme_parks())

# the y-axis of the predicted figures has no numbers, only its two ends
rating_axis <- scale_y_continuous(
  limits = c(0, 1), breaks = c(0, 1), expand = expansion(mult = .04),
  labels = c("More self-\nfocused", "More others-\nfocused"),
  name = "Main agent rating"
)

thesis_caption <- function(note) paste0(note, " Source: Kocer (2026), senior thesis. Chart: Emre Kocer")
