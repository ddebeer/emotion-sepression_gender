# install required packages
if(!require("glmmTMB")) install.packages("glmmTMB")
if(!require("dplyr")) install.packages("dplyr")
if(!require("marginaleffects")) install.packages("marginaleffects")
if(!require("ggplot2")) install.packages("ggplot2")

# load required packages
library(marginaleffects)
library(dplyr)
library(ggplot2)

# source to get SESOI
source("R/99_do_TOST.R")

# get models
fit_erq <- readRDS("R/03_RQ1a/reported_models/reported_model_erq_b.RDS")
fit_er <- readRDS("R/04_RQ1b/reported_models/reported_model_er_b.RDS")

# Exexted difference trait emotion suppression (0 to 1 scale) for each study
diffs_erq <- avg_comparisons(
  fit_erq,
  variables = "female_pd",
  by = "study",
  type = "response",
  equivalence = sesoi * c(-1, 1),
  re.form = NA
)

diff_erq <- avg_comparisons(
  fit_erq,
  variables = "female_pd",
  type = "response",
  equivalence = sesoi * c(-1, 1),
  re.form = NA
)

diffs_erq <- rbind(as.data.frame(diffs_erq)[, c(3:5, 8:10)],
                   cbind(study = "Overall", as.data.frame(diff_erq)[, c(3:4, 7:9)]))
names(diffs_erq)[2:6] <-  c("diff", "SE", "s", "low", "hi")
diffs_erq$es <- "Trait Responses"

print(diffs_erq)


# Exexted difference momentary emotion suppression (0 to 1 scale) for each study
diffs_er <- avg_comparisons(
  fit_er,
  variables = "female_pd",
  by = "study",
  type = "response",
  equivalence = sesoi * c(-1, 1),
  re.form = NA
)

diff_er <- avg_comparisons(
  fit_er,
  variables = "female_pd",
  type = "response",
  equivalence = sesoi * c(-1, 1),
  re.form = NA
)

diffs_er <- rbind(as.data.frame(diffs_er)[, c(3:5, 8:10)],
                  cbind(study = "Overall", as.data.frame(diff_er)[, c(3:4, 7:9)]))
names(diffs_er)[2:6] <-  c("diff", "SE", "s", "low", "hi")
diffs_er$es <- "Average Momentary Responses"




data <- rbind(diffs_erq, diffs_er) |> arrange(study)

# plot the effects ----
# rename studies to fit on plot
data$study_plot <- data$study
data$study_plot[data$study_plot == "Goals, Emotions, Moods, and Strategies (GEMS) 2024"] <- "Goals, etc. (GEMS) 2024"
data$study_plot[data$study_plot == "Assessing, Understanding, and Regulating Affect (AURA)"] <- "Assessing, etc. (AURA)"


forest <- ggplot(data, aes(x = diff, y = study_plot, color = es, shape = es)) +
  # Reference line at 0 (no difference)
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +

  # Points and 95% confidence intervals, dodged vertically so they don't overlap
  geom_pointrange(
    aes(xmin = low, xmax = hi),
    position = position_dodge(width = 0.5),
    size = 0.6,
    linewidth = 0.8
  ) +

  # Clean styling and labels
  scale_color_brewer(palette = "Set1", name = "Gender Difference") +
  scale_shape_discrete(name = "Gender Difference") +
  labs(
    x = "Estimated Gender Difference in Emotion Suppression (95% CI)",
    y = "Study"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.text.y = element_blank()
  ) +
  guides(
    color = guide_legend(ncol = 1),
    shape = guide_legend(ncol = 1)
  ) +
  facet_grid(study == "Overall" ~ ., scales = "free_y", space = "free_y")


# save plot
ggsave("img/forest-plot.pdf", plot = forest, units = "mm", width = 180, height = 120)
ggsave("img/forest-plott.eps", plot = forest, units = "mm", width = 180, height = 120)
