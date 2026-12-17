################################################################################
# Script:  build_thesis_data.R
# Author:  Emre Kocer
#
# Purpose: Builds the small data sets behind the four interactive thesis
#          figures.
#            - Figure 2 uses the published means printed in the thesis
#              (Marian & Neisser, 2000, Experiment 1).
#            - Figures 3, 6 and 8 are predicted patterns, not data. Their
#              values are positions on a 0-1 scale (0 = more self-focused or
#              no shift, 1 = more others-focused or a larger shift), traced
#              from the thesis figures so the redrawn charts keep their shape.
#
# Inputs:  none (values typed in from files/kocer-senior-thesis.pdf)
# Outputs: pages/thesis/data/marian_neisser_2000.Rds, exp1_predicted.Rds,
#          exp2_predicted.Rds, exp3_predicted.Rds
################################################################################

library(here)
library(dplyr)

data_dir <- here::here("pages", "thesis", "data")
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# Figure 2: memories retrieved (out of 8 prompts), Marian & Neisser (2000) -----
marian_neisser <- tibble(
  interview = rep(c("English interview", "Russian interview"), each = 2),
  period    = rep(c("Russian-period memories", "English-period memories"), 2),
  memories  = c(2.85, 3.35, 5.15, 1.30)
)

# Figure 3: Experiment 1, predicted main agent ratings -------------------------
exp1_predicted <- tibble(
  model   = rep(c("Encoding specificity predicts", "Self-memory system predicts"), each = 4),
  told_in = rep(rep(c("Told in English", "Told in Russian"), each = 2), 2),
  memory  = rep(c("Memory from life in Russia", "Memory from life in the U.S."), 4),
  rating  = c(.555, .353, .555, .353,    # encoding specificity: the two lines overlap
              .341, .218, .782, .479)    # self-memory system
)

# Figure 6: Experiment 2, predicted main agent ratings -------------------------
exp2_predicted <- tibble(
  told_in = rep(c("Told in English", "Told in Turkish"), each = 2),
  group   = rep(c("Learned English online before moving",
                  "Learned English by immersion after moving"), 2),
  rating  = c(.480, .233, .729, .729)
)

# Figure 8: Experiment 3, predicted language shift -----------------------------
exp3_predicted <- tibble(
  generation = rep(c("Social media generation (18-25)", "Pre-internet generation (45-60)"), each = 2),
  online_use = rep(c(0, 1), 2),   # 0 = little daily English online, 1 = a lot
  shift      = c(.053, .736, .023, .288)
)

saveRDS(marian_neisser, file.path(data_dir, "marian_neisser_2000.Rds"))
saveRDS(exp1_predicted, file.path(data_dir, "exp1_predicted.Rds"))
saveRDS(exp2_predicted, file.path(data_dir, "exp2_predicted.Rds"))
saveRDS(exp3_predicted, file.path(data_dir, "exp3_predicted.Rds"))
