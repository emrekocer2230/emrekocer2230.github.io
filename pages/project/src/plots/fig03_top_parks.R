################################################################################
# Script:  fig03_top_parks.R
# Author:  Emre Kocer
#
# Purpose: Figure 3, ranked bar chart. The 15 most-visited National Parks in
#          2025, with Great Smoky Mountains highlighted.
#
# Inputs:  np_annual (from 00_setup.R)
# Outputs: p (ggplot), figs/fig03-top-parks.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

top <-
  np_annual |>
  filter(year == 2025) |>
  slice_max(recreation_visits, n = 15) |>
  mutate(
    name  = paste0(sub(" NP.*$", "", park), " (", state, ")"),
    name  = reorder(name, recreation_visits),
    first = rank(-recreation_visits) == 1
  )

p <-
  ggplot(top, aes(recreation_visits / 1e6, name, fill = first)) +
  geom_col_interactive(aes(tooltip = sprintf("%s: %.2fM visits in 2025", name, recreation_visits / 1e6),
                           data_id = name),
                       width = .7) +
  geom_text(aes(label = sprintf("%.1fM", recreation_visits / 1e6)),
            hjust = -.15, size = 3.2, color = park_cols$ink) +
  scale_fill_manual(values = c(`TRUE` = park_cols$gold, `FALSE` = park_cols$context),
                    guide = "none") +
  scale_x_continuous(labels = \(x) paste0(x, "M"), expand = expansion(mult = c(0, .1))) +
  labs(
    title = "Recreation visits to the 15 most-visited National Parks, 2025",
    subtitle = "Great Smoky Mountains highlighted in gold.",
    x = NULL, y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(color = park_cols$ink))

save_plot_as_png(plot = p, file_name = "fig03-top-parks.png", width = 9, height = 5.5)
