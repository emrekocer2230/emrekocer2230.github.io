################################################################################
# Script:  fig01_plateau_and_boom.R
# Author:  Emre Kocer
#
# Purpose: Figure 1, line chart. Total yearly visits to the 63 National Parks,
#          1980-2025, with the 1987-2013 plateau, the 2013-2016 jump, the 2020
#          closures and the 2024 record marked.
#
# Inputs:  np_annual (from 00_setup.R)
# Outputs: p (ggplot), figs/fig01-plateau-and-boom.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

trend <-
  np_annual |>
  group_by(year) |>
  summarize(visits = sum(recreation_visits) / 1e6, .groups = "drop")

plateau_mean <- trend |> filter(year %in% 1987:2013) |> pull(visits) |> mean()
record       <- trend |> slice_max(visits, n = 1)
low_2020     <- trend |> filter(year == 2020)
v2013        <- trend |> filter(year == 2013)
v2016        <- trend |> filter(year == 2016)

p <-
  ggplot(trend, aes(year, visits)) +
  # plateau band
  annotate("rect", xmin = 1987, xmax = 2013, ymin = -Inf, ymax = Inf,
           fill = park_cols$mid) +
  annotate("segment", x = 1987, xend = 2013, y = plateau_mean, yend = plateau_mean,
           color = park_cols$ink_3, linewidth = .4) +
  annotate("text", x = 2000, y = 80.5,
           label = sprintf("The plateau: 27 years averaging %.0f million visits", plateau_mean),
           color = park_cols$ink_2, size = 3.5) +
  # the line
  geom_line(color = park_cols$green, linewidth = 1.1) +
  # invisible hover targets, one per year (they appear when hovered)
  geom_point_interactive(aes(tooltip = sprintf("%d: %.1fM visits", year, visits),
                             data_id = year),
                         color = park_cols$green, fill = park_cols$bg, shape = 21,
                         size = 2.6, stroke = 1.1, alpha = 0, hover_nearest = TRUE,
                         hover_css = "fill-opacity:1;stroke-opacity:1;") +
  geom_point(data = bind_rows(v2013, v2016, low_2020, record),
             color = park_cols$green, fill = park_cols$bg, shape = 21, size = 2.6, stroke = 1.1) +
  # annotations
  annotate("text", x = 2014.2, y = 96.5, hjust = 1, size = 3.4, color = park_cols$ink, lineheight = .95,
           label = sprintf("2013 to 2016: +%.0f%% in three years\n(run-up to the 2016 NPS centennial)",
                           100 * (v2016$visits / v2013$visits - 1))) +
  annotate("text", x = 2020.6, y = low_2020$visits - 3.2, hjust = 0.5, size = 3.4,
           color = park_cols$ink, label = "2020: closures, -25%") +
  annotate("text", x = record$year, y = record$visits + 3.4, hjust = 0.8, size = 3.4,
           color = park_cols$ink, label = sprintf("%d record: %.1fM", record$year, record$visits)) +
  scale_x_continuous(breaks = seq(1980, 2025, 5), expand = expansion(mult = c(.01, .03))) +
  scale_y_continuous(limits = c(50, 100), breaks = seq(50, 100, 10),
                     labels = \(x) paste0(x, "M"), expand = expansion(0)) +
  labs(
    title = "Yearly recreation visits to the 63 National Parks, 1980-2025",
    subtitle = "The y-axis starts at 50 million to focus on the change over time.",
    x = NULL, y = NULL,
    caption = park_caption
  ) +
  theme(panel.grid.major.x = element_blank())

save_plot_as_png(plot = p, file_name = "fig01-plateau-and-boom.png", width = 9, height = 5)
