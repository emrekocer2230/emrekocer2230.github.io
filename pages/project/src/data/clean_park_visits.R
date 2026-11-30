################################################################################
# Script Name: clean_park_visits.R
# Author: Emre Kocer
# GitHub: emrekocer2230
#
# Purpose: Reads the raw NPS visitor use data (1980-2025, monthly, by park unit),
#          fixes small data issues, adds grouping variables, and writes a
#          cleaned file to pages/project/data/cleaned/.
#
# Input:   pages/project/data/park_visits_irma_nps_gov.Rds
# Output:  pages/project/data/cleaned/park_visits_clean.Rds   (monthly, park level)
#          pages/project/data/cleaned/park_visits_annual.Rds  (annual, park level)
#
# Status:  EXPLORATORY. Groupings below are first-pass choices for poking at
#          the data and will likely change once the project type is settled.
################################################################################

################################################################################
# Load libraries
library(here)
library(dplyr)

################################################################################
# Read raw data
raw <- readRDS(here::here("pages", "project", "data", "park_visits_irma_nps_gov.Rds"))

################################################################################
# Notes on raw data (checked 10/7)
# - 190,444 rows x 18 cols; one row = one park unit in one month
# - years 1980-2025, all 12 months present for 2025
# - 406 unit codes but 407 park names: SAMA was renamed
#   "Salem Maritime NHS" -> "Salem Maritime NHP"
# - 4 rows have negative recreation_visits (count corrections, e.g. San Juan
#   Island NHP Nov 2002 = -20,331)
# - number of units reporting grows from 275 (1980) to 400 (2025), so raw
#   totals mix real change with new parks being added
# - 19 NAs in non_recreation_overnight_stays

################################################################################
# Clean
cleaned <-
  raw |>
  mutate(
    # use one name per unit code (most recent name)
    park = if_else(unit_code == "SAMA", "Salem Maritime NHP", park),

    # flag and zero out negative visit corrections
    neg_correction = recreation_visits < 0,
    recreation_visits = pmax(recreation_visits, 0),

    # date helpers
    date = as.Date(paste(year, month, 1, sep = "-")),
    month_lab = factor(month.abb[month], levels = month.abb),
    season = case_when(
      month %in% c(12, 1, 2) ~ "Winter",
      month %in% 3:5         ~ "Spring",
      month %in% 6:8         ~ "Summer",
      month %in% 9:11        ~ "Fall"
    ),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),

    # collapse 20 park types into 5 broader groups
    park_group = case_when(
      park_type == "National Park" ~ "National Parks",
      park_type == "National Monument" ~ "Monuments",
      park_type %in% c(
        "National Historic Site", "National Historical Park",
        "International Historic Site", "National Memorial",
        "National Battlefield", "National Battlefield Park",
        "National Battlefield Site", "National Military Park"
      ) ~ "History & Memorials",
      park_type %in% c(
        "National Recreation Area", "National Seashore",
        "National Lakeshore", "National River",
        "National Wild & Scenic River"
      ) ~ "Recreation & Water",
      TRUE ~ "Other (Parkways, Preserves, Trails)"
    ),

    # rough time periods
    era = case_when(
      year < 2020  ~ "Pre-COVID",
      year == 2020 ~ "2020",
      TRUE         ~ "Post-2020"
    )
  ) |>
  group_by(unit_code) |>
  mutate(
    first_year = min(year),
    # TRUE if the unit has data back to 1980 (useful for apples-to-apples trends)
    in_since_1980 = first_year == 1980
  ) |>
  ungroup()

################################################################################
# Annual park-level summary
annual <-
  cleaned |>
  group_by(year, unit_code, park, park_type, park_group, region, state,
           in_since_1980) |>
  summarize(
    # note: summer_visits and peak_month must come before recreation_visits
    # is overwritten by its annual sum
    summer_visits     = sum(recreation_visits[season == "Summer"], na.rm = TRUE),
    peak_month        = month_lab[which.max(recreation_visits)],
    campers           = sum(tent_campers + rv_campers + backcountry_campers,
                            na.rm = TRUE),
    recreation_visits = sum(recreation_visits, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(summer_share = if_else(recreation_visits > 0,
                                summer_visits / recreation_visits, NA_real_)) |>
  # size tier based on each park's average annual visits
  group_by(unit_code) |>
  mutate(avg_annual = mean(recreation_visits)) |>
  ungroup() |>
  mutate(size_tier = cut(
    avg_annual,
    breaks = c(-Inf, 50e3, 500e3, 2e6, Inf),
    labels = c("Small (<50k)", "Medium (50k-500k)",
               "Large (500k-2M)", "Very large (2M+)")
  ))

################################################################################
# Write cleaned data
saveRDS(cleaned, here::here("pages", "project", "data", "cleaned", "park_visits_clean.Rds"))
saveRDS(annual,  here::here("pages", "project", "data", "cleaned", "park_visits_annual.Rds"))
