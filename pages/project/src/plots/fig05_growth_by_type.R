################################################################################
# Script:  fig05_growth_by_type.R
# Author:  Emre Kocer
#
# Purpose: Figure 5, box plots with every unit as a dot. Percent change in
#          average yearly visits from 2005-09 to 2021-25 for NPS units with at
#          least 10,000 visits a year, grouped by type of unit.
#
# Inputs:  annual (from 00_setup.R)
# Outputs: p (ggplot), figs/fig05-growth-by-type.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

unit_growth <-
  annual |>
  mutate(period = case_when(year %in% 2005:2009 ~ "then",
                            year %in% 2021:2025 ~ "now")) |>
  filter(!is.na(period)) |>
  group_by(unit_code, park, park_group, period) |>
  summarize(visits = mean(recreation_visits), n_years = n(), .groups = "drop") |>
  filter(n_years == 5) |>                     # unit reported all 5 years of both periods
  select(-n_years) |>
  pivot_wider(names_from = period, values_from = visits) |>
  filter(!is.na(then), !is.na(now), then >= 10000) |>   # drop tiny units (noisy %)
  mutate(change = now / then - 1,
         park_group = if_else(park_group == "Other (Parkways, Preserves, Trails)",
                              "Parkways, Preserves & Trails", park_group))

medians <-
  unit_growth |>
  group_by(park_group) |>
  summarize(med = median(change), n = n(), .groups = "drop")

# y-axis label carries the median and count, e.g. "National Parks\nmedian +40% (n = 60)"
medians <- medians |>
  mutate(axis_lab = sprintf("%s\nmedian %+.0f%%  (n = %d)", park_group, 100 * med, n)) |>
  arrange(med)

unit_growth <- unit_growth |>
  left_join(select(medians, park_group, axis_lab), by = "park_group") |>
  mutate(is_np = park_group == "National Parks",
         axis_lab = factor(axis_lab, levels = medians$axis_lab))

set.seed(167)
p <-
  ggplot(unit_growth, aes(change, axis_lab)) +
  geom_vline(xintercept = 0, color = park_cols$ink_3, linewidth = .4) +
  geom_jitter_interactive(aes(color = is_np, data_id = unit_code,
                              tooltip = sprintf("%s\n%s: %+.0f%%", park, park_group, 100 * change)),
                          height = .18, size = 1.7, alpha = .75) +
  geom_boxplot(aes(color = is_np), fill = NA, width = .5, outlier.shape = NA, linewidth = .6) +
  scale_color_manual(values = c(`TRUE` = park_cols$green, `FALSE` = park_cols$ink_3), guide = "none") +
  scale_x_continuous(labels = label_percent(), breaks = seq(-1, 2, .5)) +
  coord_cartesian(xlim = c(-1, 2.1)) +
  labs(
    title = "Change in yearly visits by type of NPS unit, 2005-09 to 2021-25",
    subtitle = "Each dot is one NPS unit; boxes show the middle 50% of units and the median.\nUnits under 10,000 visits a year in 2005-09 are left out. A few units above +200% are off the right edge.",
    x = "Change in yearly visits", y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(color = park_cols$ink, lineheight = 1.1))

save_plot_as_png(plot = p, file_name = "fig05-growth-by-type.png", width = 9, height = 5.5)
