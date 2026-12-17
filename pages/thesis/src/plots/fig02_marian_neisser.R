################################################################################
# Script:  fig02_marian_neisser.R
# Author:  Emre Kocer
#
# Purpose: Thesis Figure 2, line chart. Memories retrieved (out of 8 prompts)
#          by interview language in Marian & Neisser (2000), Experiment 1.
#
# Inputs:  marian_neisser (from thesis_setup.R)
# Outputs: p (ggplot), pages/thesis/figs/fig02-marian-neisser.png
################################################################################

source(here::here("pages", "thesis", "src", "thesis_setup.R"))

plot_data <-
  marian_neisser |>
  mutate(period = factor(period, levels = c("Russian-period memories", "English-period memories")),
         tip    = sprintf("%s\n%s: %.2f of 8 prompts", interview, period, memories))

p <-
  ggplot(plot_data, aes(period, memories, color = interview, group = interview)) +
  geom_line_interactive(aes(data_id = interview, tooltip = interview), linewidth = 1.1) +
  geom_point_interactive(aes(shape = interview, data_id = interview, tooltip = tip), size = 4) +
  geom_text(aes(label = sprintf("%.2f", memories)), color = park_cols$ink_2, size = 3.6,
            nudge_x = c(.12, .12, -.12, -.12), nudge_y = c(.3, .3, -.3, -.3)) +
  scale_color_manual(values = c(thesis_cols$black, thesis_cols$red), name = NULL) +
  scale_shape_manual(values = c(15, 16), name = NULL) +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x), expand = expansion(add = .45)) +
  scale_y_continuous(limits = c(0, 6.2), breaks = 0:6, expand = expansion(mult = c(0, .02))) +
  labs(title    = "Memories retrieved by interview language",
       subtitle = "Marian & Neisser (2000), Experiment 1: average memories retrieved out of 8 prompts",
       x = NULL, y = "Memories retrieved (out of 8 prompts)",
       caption = "Data from Marian and Neisser (2000). Chart: Emre Kocer") +
  theme(legend.position = "inside", legend.position.inside = c(.82, .92),
        panel.grid.major.x = element_blank(), axis.text.x = element_text(size = rel(1.05)))

save_plot_as_png(user_name = "thesis", plot = p, file_name = "fig02-marian-neisser.png", width = 7, height = 5)
