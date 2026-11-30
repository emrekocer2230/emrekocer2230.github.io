################################################################################
# fig09_seasonal_fingerprints.R
# One row per National Park: when in the year do people visit? Each row is
# scaled to its own busiest month so small and large parks are comparable.
# Rows are ordered by the "center" of each park's visiting season.
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

fp <-
  np_monthly |>
  filter(year >= 2015, year != 2020) |>
  group_by(park, state, month, month_lab) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(park) |>
  filter(sum(visits) > 0) |>
  mutate(share = visits / sum(visits),
         rel   = visits / max(visits)) |>
  ungroup()

# seasonal "center" and "strength" for each park, treating months as a circle
# (so December and January count as neighbors):
#   center   = the average month of a visit (1 = Jan ... 12 = Dec)
#   strength = 0 if visits are spread evenly over the year, 1 if all in one month
order_tbl <-
  fp |>
  group_by(park, state) |>
  summarize(
    cx = sum(share * cos(2 * pi * (month - 1) / 12)),
    sy = sum(share * sin(2 * pi * (month - 1) / 12)),
    .groups = "drop"
  ) |>
  mutate(
    strength = sqrt(cx^2 + sy^2),
    center   = (atan2(sy, cx) * 12 / (2 * pi)) %% 12 + 1,
    group = case_when(
      strength < .10                ~ "All year",
      center < 5.5 | center > 9.5   ~ "Winter & spring peak",
      TRUE                          ~ "Summer peak"
    ),
    group = factor(group, levels = c("All year", "Winter & spring peak", "Summer peak")),
    # sort: winter parks by center month; summer parks from mildest to sharpest peak
    sort_key = if_else(group == "Summer peak", strength, center),
    label = paste0(sub(" NP.*$", "", park), " (", state, ")")
  ) |>
  arrange(group, sort_key)

fp <- fp |>
  left_join(select(order_tbl, park, label, group), by = "park") |>
  mutate(label = factor(label, levels = rev(order_tbl$label)))

n_parks <- nrow(order_tbl)

p <-
  ggplot(fp, aes(month_lab, label, fill = rel)) +
  geom_tile(color = "white", linewidth = .6) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_fill_gradientn(colors = c("#f4f8fd", park_blues), limits = c(0, 1),
                       breaks = c(0, .5, 1),
                       labels = c("Quiet", "Half of peak", "Busiest month"),
                       name = NULL) +
  scale_x_discrete(position = "top", expand = expansion(0)) +
  scale_y_discrete(expand = expansion(0)) +
  guides(fill = guide_colorbar(barwidth = unit(14, "lines"), barheight = unit(.5, "lines"))) +
  labs(
    title = "Monthly visit pattern at each of the 63 National Parks, 2015-2025",
    subtitle = sprintf("Each row is one of the %d parks, scaled to its own busiest month (darkest). 2020 left out.", n_parks),
    x = NULL, y = NULL, caption = park_caption
  ) +
  theme(panel.grid.major = element_blank(),
        legend.position = "top", legend.justification = "left",
        axis.text.y = element_text(size = rel(.78), color = park_cols$ink),
        axis.text.x = element_text(size = rel(.85)),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 90, hjust = .5, size = rel(.85), face = "bold", color = park_cols$ink),
        panel.spacing.y = unit(.8, "lines"))

save_plot_as_png(plot = p, file_name = "fig09-seasonal-fingerprints.png", width = 8.5, height = 13)
