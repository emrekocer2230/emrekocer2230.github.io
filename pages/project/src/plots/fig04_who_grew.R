################################################################################
# fig04_who_grew.R
# Dumbbell chart: average yearly visits in 2005-09 vs. 2021-25 for every
# National Park that now draws over 1 million visits a year. Utah's parks are
# highlighted because they account for several of the biggest jumps.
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
    utah   = state == "UT"
  )

p <-
  ggplot(growth, aes(y = name)) +
  geom_segment(aes(x = then, xend = now, yend = name),
               color = park_cols$context, linewidth = 1) +
  geom_point(aes(x = then), color = park_cols$context, size = 2.4) +
  geom_point(aes(x = now, color = utah), size = 2.8) +
  geom_text(aes(x = pmax(then, now), label = sprintf("%+.0f%%", 100 * change),
                color = utah),
            nudge_x = .035, hjust = 0, size = 3.1, fontface = "bold") +
  scale_color_manual(values = c(`TRUE` = park_cols$orange, `FALSE` = park_cols$blue),
                     guide = "none") +
  scale_x_log10(breaks = c(.5, 1, 2, 4, 8, 12), labels = \(x) paste0(x, "M"),
                expand = expansion(mult = c(.03, .1))) +
  labs(
    title = "Average yearly visits before and after the boom, National Parks above 1 million a year",
    subtitle = "2005-09 (gray dot) vs. 2021-25 (colored dot), sorted by percent change. Utah parks in orange.\nLog scale, so equal distances mean equal percent change.",
    x = "Average yearly recreation visits (log scale)", y = NULL,
    caption = park_caption
  ) +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(color = park_cols$ink))

save_plot_as_png(plot = p, file_name = "fig04-who-grew.png", width = 9, height = 7.5)
