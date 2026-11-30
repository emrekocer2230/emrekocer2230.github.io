################################################################################
# fig02_calendar_heatmap.R
# Every month from Jan 1980 to Dec 2025 as one tile: the "pulse" of visits to
# the National Parks. Shows the summer peak, its growth after 2014, and the
# April 2020 closure.
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

cal <-
  np_monthly |>
  group_by(year, month_lab) |>
  summarize(visits = sum(recreation_visits) / 1e6, .groups = "drop") |>
  mutate(month_lab = factor(month_lab, levels = rev(month.abb)))  # Jan on top

p <-
  ggplot(cal, aes(year, month_lab, fill = visits)) +
  geom_tile(color = "white", linewidth = .5) +
  annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = 7.5, ymax = 9.5,
           fill = NA, color = park_cols$orange, linewidth = .8) +
  scale_fill_gradientn(colors = park_blues, limits = c(0, NA),
                       breaks = c(0, 5, 10, 15),
                       labels = \(x) paste0(x, "M"),
                       name = "Visits in month") +
  scale_x_continuous(breaks = seq(1980, 2025, 5), expand = expansion(0)) +
  scale_y_discrete(expand = expansion(0)) +
  guides(fill = guide_colorbar(barwidth = unit(14, "lines"), barheight = unit(.5, "lines"),
                               title.position = "top")) +
  labs(
    title = "Monthly recreation visits to the 63 National Parks, 1980-2025",
    subtitle = "Each tile represents one month. Darker = more visits. The orange box marks the April-May 2020 closures.",
    x = NULL, y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major = element_blank(),
        legend.position = "top", legend.justification = "left",
        axis.text.y = element_text(size = rel(.85)))

save_plot_as_png(plot = p, file_name = "fig02-calendar-heatmap.png", width = 10, height = 5)
