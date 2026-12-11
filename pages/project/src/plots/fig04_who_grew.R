################################################################################
# Script:  fig04_who_grew.R
# Author:  Emre Kocer
#
# Purpose: Figure 4, dumbbell chart. Average yearly visits in 2005-09 vs.
#          2021-25 for every National Park with over 1 million visits a year,
#          colored by percent change (purple = decline, green = growth).
#
# Inputs:  np_annual (from 00_setup.R)
# Outputs: p (ggplot), figs/fig04-who-grew.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

growth <-
  np_annual |>
  mutate(period = case_when(year %in% 2005:2009 ~ "then",
                            year %in% 2021:2025 ~ "now")) |>
  filter(!is.na(period)) |>
  group_by(park, state, period) |>
  summarize(visits = mean(recreation_visits) / 1e6, .groups = "drop") |>
  pivot_wider(names_from = period, values_from = visits) |>
  filter(now >= 1) |>
  mutate(
    change = now / then - 1,
    name   = paste0(sub(" NP.*$", "", park), " (", state, ")"),
    name   = reorder(name, change),
    tip    = sprintf("%s\n2005-09: %.2fM a year\n2021-25: %.2fM a year\nChange: %+.0f%%",
                     name, then, now, 100 * change)
  )

p <-
  ggplot(growth, aes(y = name)) +
  # the segment and the 2021-25 dot are colored by percent change; every piece
  # of a row shares the park as its data_id, so hovering any of them lights up
  # the whole row
  geom_segment_interactive(aes(x = then, xend = now, yend = name, color = change,
                               tooltip = tip, data_id = name), linewidth = 1.1) +
  geom_point_interactive(aes(x = then, tooltip = tip, data_id = name),
                         color = park_cols$context, size = 2.4) +
  geom_point_interactive(aes(x = now, color = change, tooltip = tip, data_id = name), size = 3) +
  geom_text_interactive(aes(x = pmax(then, now), label = sprintf("%+.0f%%", 100 * change),
                            tooltip = tip, data_id = name),
                        nudge_x = .035, hjust = 0, size = 3, color = park_cols$ink_2) +
  # diverging scale centered at 0, with limits that fit the data (-18% to +136%):
  # declines are purple, little change is gray, bigger growth is deeper green
  scale_color_gradientn(colors = c(park_cols$purple, park_cols$diverge5[2], park_cols$context,
                                   park_greens[c(4, 7, 9)]),
                        values = scales::rescale(c(-.3, -.15, 0, .45, .9, 1.4)),
                        limits = c(-.3, 1.4), oob = scales::squish,
                        breaks = c(-.2, 0, .5, 1),
                        labels = c("-20%", "0%", "+50%", "+100%"),
                        name = "% change") +
  guides(color = guide_colorbar(barheight = unit(10, "lines"), barwidth = unit(.6, "lines"))) +
  scale_x_log10(breaks = c(.5, 1, 2, 4, 8, 12), labels = \(x) paste0(x, "M"),
                expand = expansion(mult = c(.03, .1))) +
  labs(
    title = "Average yearly visits before and after the boom, National Parks above 1 million a year",
    subtitle = "2005-09 (gray dot) vs. 2021-25 (colored dot), sorted by percent change. Color shows the percent change (legend at right).\nLog scale, so equal distances mean equal percent change.",
    x = "Average yearly recreation visits (log scale)", y = NULL,
    caption = park_caption
  ) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(color = park_cols$ink))

save_plot_as_png(plot = p, file_name = "fig04-who-grew.png", width = 9, height = 7.5)
