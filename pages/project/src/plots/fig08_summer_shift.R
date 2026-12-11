################################################################################
# Script:  fig08_summer_shift.R
# Author:  Emre Kocer
#
# Purpose: Figure 8, diverging bar chart. Change in each National Park's June-
#          August share of yearly visits, 2005-09 vs. 2021-25 (percentage
#          points), sorted by change (green = smaller summer share now, purple =
#          larger).
#
# Inputs:  np_monthly (from 00_setup.R)
# Outputs: p (ggplot), figs/fig08-summer-shift.png
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

ss <-
  np_annual |>
  mutate(period = case_when(year %in% 2005:2009 ~ "then",
                            year %in% 2021:2025 ~ "now")) |>
  filter(!is.na(period)) |>
  group_by(park, state, period) |>
  summarize(share = sum(summer_visits) / sum(recreation_visits),
            visits = mean(recreation_visits), .groups = "drop") |>
  pivot_wider(names_from = period, values_from = c(share, visits)) |>
  filter(visits_now >= 50000) |>               # skip the tiniest parks
  mutate(change      = share_now - share_then,
         less_summer = change < 0,
         name        = paste0(sub(" NP.*$", "", park), " (", state, ")"),
         name        = reorder(name, -change))

n_less <- sum(ss$less_summer)

ssB <- ss |>
  mutate(name = reorder(sub(" National Park.*$", "", sub(" NP.*$", "", park)), share_now - share_then),
         change = share_now - share_then,
         less_summer = change < 0)

p <- ggplot(ssB, aes(x = change * 100, y = name, fill = change * 100)) +
  geom_col_interactive(aes(data_id = name,
                           tooltip = sprintf("%s (%s)\nSummer share: %.0f%% in 2005-09, %.0f%% in 2021-25\nChange: %+.1f points",
                                             name, state, 100 * share_then, 100 * share_now, 100 * change)),
                       width = .75) +
  geom_vline(xintercept = 0, color = park_cols$ink_2, linewidth = .4) +
  # color follows the size of the change: deeper green = much less summer-heavy,
  # purple = more summer-heavy, near-gray = little change
  scale_fill_gradient2(low = park_cols$green, mid = park_cols$context, high = park_cols$purple,
                       midpoint = 0, limits = c(-10, 10), oob = scales::squish,
                       breaks = c(-10, -5, 0, 5, 10),
                       labels = c("-10 or less", "-5", "0", "+5", "+10 or more"),
                       name = "Change (points)") +
  guides(fill = guide_colorbar(barwidth = unit(12, "lines"), barheight = unit(.5, "lines"),
                               title.position = "top")) +
  labs(title = "Change in each National Park's summer share of visits, 2005-09 to 2021-25",
       subtitle = sprintf("Percentage-point change in the share of visits in June-August.\n%d of %d parks became less summer-heavy (green).", n_less, nrow(ssB)),
       x = "Change in summer share (percentage points)", y = NULL, caption = park_caption) +
  theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7.5))

save_plot_as_png(plot = p, file_name = "fig08-summer-shift.png", width = 7.5, height = 10)
