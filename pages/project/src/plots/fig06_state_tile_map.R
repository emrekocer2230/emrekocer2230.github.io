################################################################################
# fig06_state_tile_map.R
# A tile-grid map of the U.S. Each state is one square with a sparkline of
# visits to all of its NPS units since 1990, colored by the change from
# 2005-09 to 2021-25. Uses only units that reported every year 1990-2025 so
# new parks don't inflate growth.
################################################################################

source(here::here("pages", "project", "src", "plots", "00_setup.R"))

# tile-grid layout (column, row) -------------------------------------------------
grid_tbl <- tribble(
  ~state, ~col, ~row,
  "AK", 0, 0, "ME", 10, 0,
  "WI", 5, 1, "VT", 9, 1, "NH", 10, 1,
  "WA", 0, 2, "ID", 1, 2, "MT", 2, 2, "ND", 3, 2, "MN", 4, 2, "IL", 5, 2,
  "MI", 6, 2, "NY", 8, 2, "MA", 9, 2,
  "OR", 0, 3, "NV", 1, 3, "WY", 2, 3, "SD", 3, 3, "IA", 4, 3, "IN", 5, 3,
  "OH", 6, 3, "PA", 7, 3, "NJ", 8, 3, "CT", 9, 3, "RI", 10, 3,
  "CA", 0, 4, "UT", 1, 4, "CO", 2, 4, "NE", 3, 4, "MO", 4, 4, "KY", 5, 4,
  "WV", 6, 4, "VA", 7, 4, "MD", 8, 4, "DE", 9, 4,
  "AZ", 1, 5, "NM", 2, 5, "KS", 3, 5, "AR", 4, 5, "TN", 5, 5, "NC", 6, 5,
  "SC", 7, 5, "DC", 8, 5,
  "OK", 3, 6, "LA", 4, 6, "MS", 5, 6, "AL", 6, 6, "GA", 7, 6,
  "HI", 0, 7, "TX", 3, 7, "FL", 8, 7
)

# consistent set of units ---------------------------------------------------------
stable_units <-
  annual |>
  filter(year >= 1990) |>
  group_by(unit_code) |>
  filter(n_distinct(year) == 36) |>
  ungroup()

state_year <-
  stable_units |>
  group_by(state, year) |>
  summarize(visits = sum(recreation_visits), .groups = "drop") |>
  group_by(state) |>
  mutate(base   = mean(visits[year %in% 2005:2009]),
         recent = mean(visits[year %in% 2021:2025]),
         change = recent / base - 1,
         # scale each state's line to its own range so shapes are comparable
         y_s    = (visits - min(visits)) / (max(visits) - min(visits))) |>
  ungroup() |>
  inner_join(grid_tbl, by = "state")

tiles <- state_year |> distinct(state, col, row, change)
empty <- anti_join(grid_tbl, tiles, by = "state")

pad <- .1
p <-
  ggplot() +
  geom_tile(data = tiles, aes(col, -row, fill = change), width = .94, height = .94) +
  geom_tile(data = empty, aes(col, -row), width = .94, height = .94,
            fill = "white", color = park_cols$grid) +
  geom_line(data = state_year,
            aes(x = col - .5 + pad + (year - 1990) / 35 * (1 - 2 * pad),
                y = -row - .42 + .55 * y_s, group = state),
            color = park_cols$ink, linewidth = .35) +
  geom_text(data = tiles, aes(col - .4, -row + .38, label = state),
            hjust = 0, vjust = 1, size = 2.9, fontface = "bold", color = park_cols$ink) +
  geom_text(data = tiles, aes(col + .42, -row + .38, label = sprintf("%+.0f%%", 100 * change)),
            hjust = 1, vjust = 1, size = 2.3, color = park_cols$ink) +
  geom_text(data = empty, aes(col - .4, -row + .38, label = state),
            hjust = 0, vjust = 1, size = 2.9, color = park_cols$ink_3) +
  scale_fill_gradient2(low = park_cols$red, mid = park_cols$mid, high = park_cols$blue,
                       midpoint = 0, limits = c(-.6, .6), oob = squish,
                       breaks = c(-.6, -.3, 0, .3, .6),
                       labels = c("-60% or less", "-30%", "No change", "+30%", "+60% or more"),
                       name = "Change in yearly visits, 2005-09 to 2021-25") +
  coord_equal() +
  guides(fill = guide_colorbar(barwidth = unit(18, "lines"), barheight = unit(.5, "lines"),
                               title.position = "top")) +
  labs(
    title = "Change in yearly visits to all NPS units, by state, 2005-09 to 2021-25",
    subtitle = "Color = percent change. The line in each square is that state's yearly visits 1990-2025, scaled to its own range.\nWhite = no units with complete records.",
    x = NULL, y = NULL,
    caption = park_caption
  ) +
  theme(panel.grid.major = element_blank(), axis.text = element_blank(),
        legend.position = "top", legend.justification = "left")

save_plot_as_png(plot = p, file_name = "fig06-state-tile-map.png", width = 9, height = 7.2)
