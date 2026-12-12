# install required packages
if(!require("ggplot2")) install.packages("ggplot2")
if(!require("ggthemes")) install.packages("ggthemes")


# load required packages
library(ggplot2)
library(ggthemes)

# read data
data <- readRDS("Data/person-level-data.RDS")
data$gender <- factor(ifelse(data$female_pd > 0, "Women", "Men"),
                      levels = c("Women", "Men"))


# rename studies to fit on plot
data$study_plot <- data$study
data$study_plot[data$study_plot == "Goals, Emotions, Moods, and Strategies (GEMS) 2024"] <- "Goals, etc. (GEMS) 2024"
data$study_plot[data$study_plot == "Assessing, Understanding, and Regulating Affect (AURA)"] <- "Assessing, etc. (AURA)"


# make plot
es_trait_plot <- ggplot(data[data$has_erq, ], aes(x = gender, y = erq, fill = gender)) +
  ggdist::stat_halfeye(
    # adjust bandwidth
    adjust = 0.5,
    # move to the right
    justification = -.15,
    # remove the slab interval
    .width = 0,
    point_colour = NA) +

  # boxplot
  geom_boxplot(
    width = 0.12,
    linewidth = .3,
    # exclude outlier points
    outlier.color = NA,
    alpha = 0.5) +

  # dots
  ggdist::stat_dots(dotsize = 0.15,
                    # ploting on left side
                    side = "left",
                    linewidth = 0,
                    show.legend = FALSE,
                    # adjusting position
                    justification = 1.1,
                    # adjust grouping (binning) of observations
                    binwidth = NA) +

  # Labels
  labs(title = "", fill = "Gender", x = "Gender", y = "Trait Expressive Suppression (0 to 1)") +
  theme_gray(base_size = 6) +
  facet_wrap( ~ study_plot, ncol = 4) +

  # Horizontal to vertical
  coord_flip()

# check plot
print(es_trait_plot)

# save plot
ggsave("img/plot_trait.pdf", plot = es_trait_plot, units = "mm", width = 180, height = 80)
ggsave("img/plot_trait.eps", plot = es_trait_plot, units = "mm", width = 180, height = 80)
