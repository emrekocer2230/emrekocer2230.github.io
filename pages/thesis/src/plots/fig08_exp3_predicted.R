################################################################################
# Script:  fig08_exp3_predicted.R
# Author:  Emre Kocer
#
# Purpose: Thesis Figure 8, line chart. Predicted language shift (home-language
#          rating minus English rating) by daily online English use and
#          generation in Experiment 3. Predicted trends, not data.
#
# Inputs:  exp3_predicted (from thesis_setup.R)
# Outputs: p (ggplot), pages/thesis/figs/fig08-exp3-predicted.png
################################################################################

source(here::here("pages", "thesis", "src", "thesis_setup.R"))

# points along each line, so hovering anywhere on it gives a reading
plot_data <-
  exp3_predicted |>
  group_by(generation) |>
  reframe(online_use = seq(0, 1, by = .1),
          shift      = approx(exp3_predicted$online_use[exp3_predicted$generation == first(generation)],
                              exp3_predicted$shift[exp3_predicted$generation == first(generation)],
                              xout = online_use)$y) |>
  mutate(generation = factor(generation, levels = c("Social media generation (18-25)",
                                                    "Pre-internet generation (45-60)")),
         tip = sprintf("Predicted, not data\n%s\nThe shift grows %s with daily online English",
                       generation,
                       if_else(grepl("Social", generation), "steeply", "slowly")))

p <-
  ggplot(plot_data, aes(online_use, shift, color = generation)) +
  geom_line_interactive(aes(data_id = generation, tooltip = tip), linewidth = 1.3) +
  geom_point_interactive(aes(data_id = generation, tooltip = tip), size = 6, alpha = 0) +
  scale_color_manual(values = c(thesis_cols$red, thesis_cols$black), name = NULL) +
  scale_x_continuous(breaks = c(0, 1), labels = c("Little", "A lot"),
                     expand = expansion(mult = .03)) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 1), labels = c("No shift", "Larger\nshift"),
                     expand = expansion(mult = .03)) +
  labs(title    = "Predicted language shift by daily online English use and generation",
       subtitle = "Predicted trends, not data. The shift is the home-language rating minus the\nEnglish rating for the same memories.",
       x = "Daily English use online (self-report)",
       y = "Language shift\n(home language vs. English)",
       caption = "Predicted trends from the thesis (Figure 8). Chart: Emre Kocer") +
  theme(legend.position = "inside", legend.position.inside = c(.3, .92),
        panel.grid.major.x = element_blank())

save_plot_as_png(user_name = "thesis", plot = p, file_name = "fig08-exp3-predicted.png", width = 7.5, height = 5)
