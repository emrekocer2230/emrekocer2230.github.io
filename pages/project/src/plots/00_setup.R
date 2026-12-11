################################################################################
# Script:  00_setup.R
# Author:  Emre Kocer
#
# Purpose: Loads the libraries, the shared theme and the cleaned data that every
#          figure script uses. Each figure script sources this file first.
#
# Inputs:  data/cleaned/park_visits_clean.Rds, data/cleaned/park_visits_annual.Rds
#          (built by src/data/clean_park_visits.R if they are missing)
# Outputs: monthly, annual, np_monthly, np_annual (data frames in the session)
################################################################################

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(ggrepel)
library(ggiraph)   # interactive (hover) versions of the geoms

source(here::here("pages", "project", "src", "functions", "save_plot_as_png.R"))
source(here::here("pages", "project", "src", "functions", "theme_parks.R"))

# build the cleaned files if they don't exist yet
clean_file <- here::here("pages", "project", "data", "cleaned", "park_visits_clean.Rds")
if (!file.exists(clean_file)) {
  source(here::here("pages", "project", "src", "data", "clean_park_visits.R"))
}

monthly <- readRDS(clean_file)
annual  <- readRDS(here::here("pages", "project", "data", "cleaned", "park_visits_annual.Rds"))

# the 63 units currently designated "National Park"
np_monthly <- monthly |> filter(park_type == "National Park")
np_annual  <- annual  |> filter(park_type == "National Park")

theme_set(theme_parks())
