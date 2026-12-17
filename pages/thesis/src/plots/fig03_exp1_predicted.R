################################################################################
# Script:  fig03_exp1_predicted.R
# Author:  Emre Kocer
#
# Purpose: Thesis Figure 3, two-panel line chart. Predicted main agent ratings
#          in Experiment 1 under encoding specificity and the self-memory
#          system. Predicted pattern, not data.
#
# Inputs:  exp1_predicted (from thesis_setup.R)
# Outputs: p (ggplot), pages/thesis/figs/fig03-exp1-predicted.png
################################################################################

source(here::here("pages", "thesis", "src", "thesis_setup.R"))

plot_data <-
  exp1_predicted |>
  mutate(memory = factor(memory, levels = c("Memory from life in Russia", "Memory from life in the U.S.")),
         line_id = paste(model, told_in),
         tip     = sprintf("Predicted, not data\n%s\n%s, %s", model, memory, tolower(told_in)))

# under encoding specificity both tellings get the same rating, so (as in the
# thesis) the English line is drawn again as a dashed line on top of the
# Russian one to keep both visible
overlap <- plot_data |> filter(model == "Encoding specificity predicts", told_in == "Told in English")

p <-
  ggplot(plot_data, aes(memory, rating, color = told_in, group = told_in)) +
  geom_line_interactive(aes(data_id = line_id, tooltip = paste(model, told_in, sep = "\n")),
                        linewidth = 1.1) +
  geom_line_interactive(data = overlap, aes(data_id = line_id, tooltip = paste(model, told_in, sep = "\n")),
                        linewidth = 1.1, linetype = "22", show.legend = FALSE) +
  geom_point_interactive(aes(shape = told_in, data_id = line_id, tooltip = tip), size = 4) +
  facet_wrap(~ model) +
  scale_color_manual(values = c(thesis_cols$black, thesis_cols$red), name = NULL) +
  scale_shape_manual(values = c(15, 16), name = NULL) +
  scale_x_discrete(labels = function(x) sub(" life", "\nlife", x), expand = expansion(add = .45)) +
  rating_axis +
  labs(title    = "Predicted main agent ratings in Experiment 1",
       subtitle = "Predicted pattern, not data. Higher ratings mean the self is less central.",
       x = NULL,
       caption = "Predicted pattern from the thesis (Figure 3). Chart: Emre Kocer") +
  theme(legend.position = "top", legend.justification = "right",
        panel.grid.major.x = element_blank(), panel.spacing = unit(2, "lines"),
        strip.text = element_text(hjust = .5, size = rel(1.05)))

save_plot_as_png(user_name = "thesis", plot = p, file_name = "fig03-exp1-predicted.png", width = 9, height = 5)
