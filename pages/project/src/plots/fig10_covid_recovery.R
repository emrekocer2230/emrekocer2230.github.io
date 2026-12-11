################################################################################
# Script:  fig10_covid_recovery.R
# Author:  Emre Kocer
#
# Purpose: Figure 10, small-multiple area charts. Monthly visits in 2020-2025 as
#          a percent of the same month in 2019 (3-month rolling average), one
#          panel per type of unit, ordered by how fast each got back to 2019
#          levels.
#
# Inputs:  monthly (from 00_setup.R)
# Outputs: p (ggplot), figs/fig10-covid-recovery.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

rec <-
  monthly |>
  filter(year %in% 2019:2025) |>
  group_by(park_group, year, month) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(park_group, month) |>
  mutate(index = visits / visits[year == 2019]) |>
  ungroup() |>
  filter(year >= 2020) |>
  arrange(park_group, year, month) |>
  group_by(park_group) |>
  # 3-month rolling average to smooth out month-to-month noise (weather, holidays)
  mutate(index = as.numeric(stats::filter(index, rep(1 / 3, 3), sides = 2))) |>
  ungroup() |>
  filter(!is.na(index)) |>
  mutate(date = as.Date(paste(year, month, 1, sep = "-")),
         park_group = if_else(park_group == "Other (Parkways, Preserves, Trails)",
                              "Parkways, Preserves & Trails", park_group))

# first month each group was back at (or above) 2019, after the spring 2020 drop
back <-
  rec |>
  filter(date >= as.Date("2020-04-01"), index >= 1) |>
  group_by(park_group) |>
  summarize(first_back = min(date), .groups = "drop")

rec <- rec |>
  left_join(back, by = "park_group") |>
  mutate(panel = reorder(park_group, as.numeric(coalesce(first_back, as.Date("2100-01-01")))),
         above = pmax(index, 1),
         below = pmin(index, 1),
         tip   = sprintf("%s\n%s: %.0f%% of 2019", park_group, format(date, "%b %Y"), 100 * index))

p <-
  ggplot(rec, aes(date)) +
  # green where visits were above the same month of 2019, purple where below
  geom_ribbon_interactive(aes(ymin = 1, ymax = above, data_id = park_group, tooltip = park_group),
                          fill = park_cols$green, alpha = .55) +
  geom_ribbon_interactive(aes(ymin = below, ymax = 1, data_id = park_group, tooltip = park_group),
                          fill = park_cols$purple, alpha = .5) +
  geom_hline(yintercept = 1, color = park_cols$ink_3, linewidth = .4) +
  geom_line_interactive(aes(y = index, data_id = park_group, tooltip = park_group),
                        color = park_cols$ink, linewidth = .5) +
  # invisible hover targets, one per month, so the tooltip can give that month's exact value
  geom_point_interactive(aes(y = index, data_id = park_group, tooltip = tip),
                         color = park_cols$ink, size = 1.6, alpha = 0,
                         hover_nearest = TRUE) +
  facet_wrap(~ panel, nrow = 1, labeller = label_wrap_gen(18)) +
  scale_y_continuous(labels = label_percent(), breaks = seq(0, 1.5, .25)) +
  coord_cartesian(ylim = c(0, 1.45)) +
  scale_x_date(date_breaks = "1 year", date_labels = "'%y", expand = expansion(0)) +
  labs(
    title = "Monthly visits compared with 2019, by type of NPS unit, 2020-2025",
    subtitle = "Each month as a percent of the same month in 2019. Green = above 2019, purple = below.\nLines are 3-month rolling averages. Panels go from the fastest to the slowest return to 2019 levels.",
    x = NULL, y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major.x = element_blank(),
        panel.spacing = unit(1.2, "lines"),
        strip.text = element_text(lineheight = 1.05))

save_plot_as_png(plot = p, file_name = "fig10-covid-recovery.png", width = 10, height = 4.6)
