################################################################################
# fig08_summer_shift.R
# Diverging bar chart: for each National Park, the change in the share of
# yearly visits that fall in June-August, 2005-09 vs. 2021-25 (percentage
# points). Parks are sorted by change; blue = smaller summer share now.
# (Replaces an earlier scatterplot of then-vs-now summer share that was hard
# to read.)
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

p <- ggplot(ssB, aes(x = change * 100, y = name, fill = less_summer)) +
  geom_col(width = .75) +
  geom_vline(xintercept = 0, color = park_cols$ink_2, linewidth = .4) +
  scale_fill_manual(values = c(`TRUE` = park_cols$blue, `FALSE` = park_cols$orange),
                    labels = c(`TRUE` = "Less summer-heavy now", `FALSE` = "Same or more summer-heavy now"), name = NULL) +
  labs(title = "Change in each National Park's summer share of visits, 2005-09 to 2021-25",
       subtitle = sprintf("Percentage-point change in the share of visits in June-August.\n%d of %d parks became less summer-heavy (blue).", n_less, nrow(ssB)),
       x = "Change in summer share (percentage points)", y = NULL, caption = park_caption) +
  theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 7.5))

save_plot_as_png(plot = p, file_name = "fig08-summer-shift.png", width = 7.5, height = 10)
