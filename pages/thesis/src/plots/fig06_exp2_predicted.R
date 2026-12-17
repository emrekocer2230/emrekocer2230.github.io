################################################################################
# Script:  fig06_exp2_predicted.R
# Author:  Emre Kocer
#
# Purpose: Thesis Figure 6, line chart. Predicted main agent ratings in
#          Experiment 2 for online and immersion learners of English.
#          Predicted pattern, not data.
#
# Inputs:  exp2_predicted (from thesis_setup.R)
# Outputs: p (ggplot), pages/thesis/figs/fig06-exp2-predicted.png
################################################################################

source(here::here("pages", "thesis", "src", "thesis_setup.R"))

plot_data <-
  exp2_predicted |>
  mutate(group = factor(group, levels = c("Learned English online before moving",
                                          "Learned English by immersion after moving")),
         tip   = sprintf("Predicted, not data\n%s\n%s", group, told_in))

p <-
  ggplot(plot_data, aes(group, rating, color = told_in, group = told_in)) +
  geom_line_interactive(aes(data_id = told_in, tooltip = told_in), linewidth = 1.1) +
  geom_point_interactive(aes(shape = told_in, data_id = told_in, tooltip = tip), size = 4) +
  scale_color_manual(values = c(thesis_cols$black, thesis_cols$red), name = NULL) +
  scale_shape_manual(values = c(15, 16), name = NULL) +
  scale_x_discrete(labels = c("Learned English\nonline before moving",
                              "Learned English by\nimmersion after moving"),
                   expand = expansion(add = .45)) +
  rating_axis +
  labs(title    = "Predicted main agent ratings in Experiment 2",
       subtitle = "Predicted pattern, not data. The online group is predicted to show a smaller gap\nbetween Turkish and English than the immersion group.",
       x = NULL,
       caption = "Predicted pattern from the thesis (Figure 6). Higher ratings mean the self is less central. Chart: Emre Kocer") +
  theme(legend.position = "inside", legend.position.inside = c(.82, .95),
        panel.grid.major.x = element_blank(), axis.text.x = element_text(size = rel(1.05)))

save_plot_as_png(user_name = "thesis", plot = p, file_name = "fig06-exp2-predicted.png", width = 7, height = 5)
