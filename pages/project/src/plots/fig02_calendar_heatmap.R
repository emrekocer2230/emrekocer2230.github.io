################################################################################
# Script:  fig02_calendar_heatmap.R
# Author:  Emre Kocer
#
# Purpose: Figure 2, calendar heatmap. Every month from Jan 1980 to Dec 2025 as
#          one tile, showing the summer peak, its spread after 2014 and the
#          spring 2020 closures.
#
# Inputs:  np_monthly (from 00_setup.R)
# Outputs: p (ggplot), figs/fig02-calendar-heatmap.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

cal <-
  np_monthly |>
  group_by(year, month_lab) |>
  summarize(visits = sum(recreation_visits) / 1e6, .groups = "drop") |>
  mutate(month_lab = factor(month_lab, levels = rev(month.abb)))  # Jan on top

p <-
  ggplot(cal, aes(year, month_lab, fill = visits)) +
  geom_tile_interactive(aes(tooltip = sprintf("%s %d: %.1fM visits", month_lab, year, visits),
                            data_id = paste(year, month_lab)),
                        color = park_cols$bg, linewidth = .5,
                        # the hovered month gets a dark outline so it is clear which tile you are on
                        hover_css = sprintf("stroke:%s;stroke-width:2px;", park_cols$ink)) +
  annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = 7.5, ymax = 9.5,
           fill = NA, color = park_cols$gold, linewidth = .9) +
  scale_fill_gradientn(colors = park_greens, limits = c(0, 15),
                       breaks = c(0, 5, 10, 15),
                       labels = \(x) paste0(x, "M"),
                       name = "Visits in month") +
  scale_x_continuous(breaks = seq(1980, 2025, 5), expand = expansion(0)) +
  scale_y_discrete(expand = expansion(0)) +
  guides(fill = guide_colorbar(barwidth = unit(14, "lines"), barheight = unit(.5, "lines"),
                               title.position = "top")) +
  labs(
    title = "Monthly recreation visits to the 63 National Parks, 1980-2025",
    subtitle = paste0("Each tile represents one month. ",
                      if (isTRUE(getOption("parks.dark"))) "Brighter" else "Darker",
                      " = more visits. The gold box marks the April-May 2020 closures."),
    x = NULL, y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major = element_blank(),
        legend.position = "top", legend.justification = "left",
        axis.text.y = element_text(size = rel(.85)))

save_plot_as_png(plot = p, file_name = "fig02-calendar-heatmap.png", width = 10, height = 5)
