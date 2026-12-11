################################################################################
# Script:  fig07_summer_flattening.R
# Author:  Emre Kocer
#
# Purpose: Figure 7, interval plot. Share of each year's National Park visits
#          that falls in each month, 1980-89 vs. 2016-25: points are the period
#          average, bars are 95% confidence intervals.
#
# Inputs:  np_monthly (from 00_setup.R)
# Outputs: p (ggplot), figs/fig07-summer-flattening.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

yearly_share <-
  np_monthly |>
  filter(year %in% c(1980:1989, 2016:2025), year != 2020) |>
  mutate(period = if_else(year <= 1989, "1980-89", "2016-25 (excl. 2020)")) |>
  group_by(period, year, month, month_lab) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(period, year) |>
  mutate(share = visits / sum(visits)) |>
  ungroup()

ci <-
  yearly_share |>
  group_by(period, month, month_lab) |>
  summarize(
    n    = n(),
    mean = mean(share),
    se   = sd(share) / sqrt(n),
    lo   = mean - qt(.975, n - 1) * se,
    hi   = mean + qt(.975, n - 1) * se,
    .groups = "drop"
  )

ci <- ci |>
  mutate(tip = sprintf("%s, %s\nMean share: %.1f%%\n95%% CI: %.1f%% to %.1f%%",
                       month_lab, period, 100 * mean, 100 * lo, 100 * hi))

jul_aug <- ci |> filter(month %in% 7:8) |> group_by(period) |> summarize(s = sum(mean))

period_labs <- tibble(period = c("1980-89", "2016-25 (excl. 2020)"),
                      x = c(6.75, 7.3), y = c(.19, .158), hj = c(1, 0))

p <-
  ggplot(ci, aes(month_lab, mean, color = period)) +
  # a thin line through each period's months shows the shape of the year
  geom_line_interactive(aes(group = period, data_id = period, tooltip = period),
                        linewidth = .6, alpha = .8, position = position_dodge(width = .55)) +
  geom_point_interactive(aes(tooltip = tip, data_id = month_lab),
                         size = 2.6, position = position_dodge(width = .55)) +
  # intervals drawn on top of the points, in a darker shade of each period's
  # color, so even the short ones stay visible
  geom_linerange_interactive(aes(ymin = lo, ymax = hi, group = period, tooltip = tip, data_id = month_lab),
                 color = ifelse(ci$period == "1980-89", park_cols$ink_3, park_greens[8]),
                 linewidth = 1.1, position = position_dodge(width = .55)) +
  annotate("text", x = 1, y = .17, hjust = 0, vjust = 1, size = 3.4,
           color = park_cols$ink, lineheight = 1.05,
           label = sprintf("July + August share of the year\n1980-89: %.0f%%\n2016-25: %.0f%%",
                           100 * jul_aug$s[1], 100 * jul_aug$s[2])) +
  scale_color_manual(values = c("1980-89" = park_cols$context,
                                "2016-25 (excl. 2020)" = park_cols$green),
                     guide = "none") +
  # periods are labeled on the chart instead of a legend; hovering a label
  # highlights that period's line
  geom_text_interactive(data = period_labs,
                        aes(x, y, label = period, hjust = hj, data_id = period, tooltip = period),
                        color = c(park_cols$ink_3, park_cols$green),
                        size = 3.6, fontface = "bold", inherit.aes = FALSE) +
  scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0, .2),
                     expand = expansion(0)) +
  labs(
    title = "Share of each year's National Park visits by month, 1980s vs. 2016-25",
    subtitle = "Points = average share over the years in each period, joined by a line; bars = 95% confidence intervals.",
    x = NULL, y = "Share of the year's visits", caption = park_caption
  ) +
  theme(legend.position = "top", legend.justification = "left",
        panel.grid.major.x = element_blank())

save_plot_as_png(plot = p, file_name = "fig07-summer-flattening.png", width = 9, height = 5)
