################################################################################
# fig10_covid_recovery.R
# Small multiples: monthly visits in 2020-2023 compared to the same month of
# 2019, for each group of park units. Outdoor National Parks bounced back by
# fall 2020; historic sites and monuments took years.
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

rec <-
  monthly |>
  filter(year %in% 2019:2023) |>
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
  mutate(date = as.Date(paste(year, month, 1, sep = "-")),
         park_group = if_else(park_group == "Other (Parkways, Preserves, Trails)",
                              "Parkways, Preserves & Trails", park_group),
         park_group = factor(park_group, levels = c(
           "National Parks", "Recreation & Water", "Parkways, Preserves & Trails",
           "Monuments", "History & Memorials")))

# gray copies of every group, drawn behind each panel for context
context <- rec |> rename(group_ctx = park_group)

p <-
  ggplot(rec, aes(date, index)) +
  geom_hline(yintercept = 1, color = park_cols$ink_3, linewidth = .4) +
  geom_line(data = context, aes(group = group_ctx), color = park_cols$context,
            linewidth = .4) +
  geom_line(color = park_cols$blue, linewidth = 1) +
  facet_wrap(~ park_group, nrow = 1, labeller = label_wrap_gen(16)) +
  scale_y_continuous(labels = label_percent(), breaks = seq(0, 1.25, .25),
                     limits = c(0, 1.3)) +
  scale_x_date(date_breaks = "1 year", date_labels = "'%y") +
  labs(
    title = "Monthly visits compared with 2019, by type of NPS unit, 2020-2023",
    subtitle = "Each month as a percent of the same month in 2019 (100% = back to normal), 3-month rolling average.\nBlue = the group named above each panel; gray = the other four groups for comparison.",
    x = NULL, y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major.x = element_blank(),
        panel.spacing = unit(1.2, "lines"))

save_plot_as_png(plot = p, file_name = "fig10-covid-recovery.png", width = 10, height = 4.6)
