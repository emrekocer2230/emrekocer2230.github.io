################################################################################
# Script Name: explore_park_visits.R
# Author: Emre Kocer
#
# Purpose: SANDBOX / SCRATCH WORK. Playing around with the NPS park visits data
#          to get a feel for it before picking a project direction. None of
#          these plots are final project figures; they are quick looks to see
#          what's in the data and which angles might be worth pursuing.
#
# Run clean_park_visits.R first (or it gets sourced below).
# Plots save to pages/project/figs/explore/
################################################################################

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
source(here::here("pages", "project", "src", "functions", "save_plot_as_png.R"))

source(here::here("pages", "project", "src", "data", "clean_park_visits.R"))
monthly <- readRDS(here::here("pages", "project", "data", "cleaned", "park_visits_clean.Rds"))
annual  <- readRDS(here::here("pages", "project", "data", "cleaned", "park_visits_annual.Rds"))

dir.create(here::here("pages", "project", "figs", "explore"), showWarnings = FALSE)
save_explore <- function(p, name) {
  save_plot_as_png(plot = p, file_name = file.path("explore", name), bg = "white")
}

theme_set(theme_minimal(base_size = 12))

################################################################################
# Quick counts
annual |> distinct(unit_code) |> nrow()                     # number of units
annual |> count(year, name = "units") |> filter(year %in% c(1980, 2000, 2025))
annual |> distinct(unit_code, park_group) |> count(park_group, sort = TRUE)
annual |> distinct(unit_code, region) |> count(region, sort = TRUE)

################################################################################
# 1. Total visits per year: all units vs. units present since 1980
p1 <-
  annual |>
  group_by(year) |>
  summarize(
    `All units` = sum(recreation_visits),
    `Units present since 1980` = sum(recreation_visits[in_since_1980])
  ) |>
  pivot_longer(-year, names_to = "set", values_to = "visits") |>
  ggplot(aes(year, visits / 1e6, color = set)) +
  geom_line(linewidth = 1) +
  labs(x = NULL, y = "Recreation visits (millions)", color = NULL,
       title = "Explore: total visits, all units vs. original units") +
  theme(legend.position = "top")
p1
save_explore(p1, "01-total-visits.png")

################################################################################
# 2. Composition by park group over time
p2 <-
  annual |>
  group_by(year, park_group) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(year) |>
  mutate(share = visits / sum(visits)) |>
  ggplot(aes(year, share, fill = park_group)) +
  geom_area() +
  scale_y_continuous(labels = percent) +
  labs(x = NULL, y = "Share of visits", fill = NULL,
       title = "Explore: share of visits by park group") +
  theme(legend.position = "top")
p2
save_explore(p2, "02-park-group-share.png")

################################################################################
# 3. Seasonality: share of each region's visits by month
p3 <-
  monthly |>
  filter(year >= 2015, year != 2020) |>
  group_by(region, month_lab) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(region) |>
  mutate(share = visits / sum(visits)) |>
  ggplot(aes(month_lab, region, fill = share)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(labels = percent) +
  labs(x = NULL, y = NULL, fill = "Share",
       title = "Explore: monthly share of visits by region (2015-2025, excl. 2020)")
p3
save_explore(p3, "03-seasonality-heatmap.png")

################################################################################
# 4. Summer share vs. size for National Parks (who breaks the summer pattern?)
p4 <-
  annual |>
  filter(park_group == "National Parks", year >= 2015, year != 2020) |>
  group_by(park, region) |>
  summarize(summer_share = mean(summer_share, na.rm = TRUE),
            avg_visits = mean(recreation_visits), .groups = "drop") |>
  ggplot(aes(avg_visits, summer_share, color = region)) +
  geom_point(size = 2.5, alpha = .8) +
  geom_hline(yintercept = .25, linetype = "dashed") +   # 25% = evenly spread
  scale_x_log10(labels = label_comma()) +
  scale_y_continuous(labels = percent) +
  labs(x = "Avg annual visits (log scale)", y = "Share of visits in Jun-Aug",
       color = NULL, title = "Explore: summer share for National Parks")
p4
save_explore(p4, "04-summer-share-nps.png")

################################################################################
# 5. Top 15 National Parks, 2025
p5 <-
  annual |>
  filter(park_group == "National Parks", year == 2025) |>
  slice_max(recreation_visits, n = 15) |>
  ggplot(aes(recreation_visits / 1e6, reorder(park, recreation_visits))) +
  geom_col() +
  labs(x = "Recreation visits (millions)", y = NULL,
       title = "Explore: top 15 National Parks, 2025")
p5
save_explore(p5, "05-top-nps-2025.png")

################################################################################
# 6. 2019 vs 2020 vs 2022 by region
p6 <-
  annual |>
  filter(year %in% c(2019, 2020, 2022)) |>
  group_by(region, year) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(region) |>
  mutate(index = visits / visits[year == 2019]) |>
  ggplot(aes(index, reorder(region, index), color = factor(year))) +
  geom_line(aes(group = region), color = "grey70") +
  geom_point(size = 3) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  scale_x_continuous(labels = percent) +
  labs(x = "Visits relative to 2019", y = NULL, color = NULL,
       title = "Explore: 2020 dip and recovery by region")
p6
save_explore(p6, "06-covid-by-region.png")
