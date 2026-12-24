# RQ2 a


# install required packages
if(!require("lmerTest")) install.packages("lmerTest")
if(!require("glmmTMB")) install.packages("glmmTMB")
if(!require("emmeans")) install.packages("emmeans")
if(!require("preformance")) install.packages("performance")
if(!require("knitr")) install.packages("knitr")
if(!require("car")) install.packages("car")


# load packages
library(lmerTest)
library(glmmTMB)
library(emmeans)

source("R/99_do_TOST.R")

# read data
data <- readRDS("Data/beep-level-data.RDS")
data <- data[data$type == "cont",]
data <- data[!is.na(data$er_b), ]
data <- data[!is.na(data$neg_aff_bd_lag), ]
data$ppID <- as.integer(factor(data$ppID))



# RQ2 a - beta regression ----


## using female dummy (0 - 1) ----

### model selection ----
# random structure from complex to intercept only
fit_er_b_all <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                          (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
                          (1 + neg_aff_bd_lag | ppID) +
                          (1 + female_pd + age_pd | study),
                        dispformula = ~ 1 + (female_sd + female_pd) *
                          (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
                          (1 + female_pd + age_pd | study),
                        data = data,
                        family = beta_family(link = "logit"))


fit_er_b_age_neg_aff <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                                  (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                  age_sd + age_pd +
                                  (1 + neg_aff_bd_lag | ppID) +
                                  (1 + neg_aff_pd + age_pd | study),
                                dispformula = ~ 1 + (female_sd + female_pd) *
                                  (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                  age_sd + age_pd +
#                                  (1 + neg_aff_bd_lag | ppID) +
                                  (1 + neg_aff_pd + age_pd | study)
                                data = data,
                                family = beta_family(link = "logit"))


fit_er_b_age_female <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                                 (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
                          (1 + neg_aff_bd_lag | ppID) +
                          (1 + female_pd + age_pd | study),
                        dispformula = ~ 1 + (female_sd + female_pd) *
                          (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
#                          (1 + neg_aff_bd_lag | ppID) +
                          (1 + female_pd + age_pd | study),
                        data = data,
                        family = beta_family(link = "logit"))


fit_er_b_neg_aff_female <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                          (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
                          (1 + neg_aff_bd_lag | ppID) +
                          (1 + female_pd + neg_aff_pd  | study),
                        dispformula = ~ 1 + (female_sd + female_pd) *
                          (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
#                          (1 + neg_aff_bd_lag | ppID) +
                          (1 + female_pd + neg_aff_pd | study),
                        data = data,
                        family = beta_family(link = "logit"))


fit_er_b_age <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                                  (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                  age_sd + age_pd +
                                  (1 + neg_aff_bd_lag | ppID) +
                                  (1 + age_pd | study),
                                dispformula = ~ 1 + (female_sd + female_pd) *
                                  (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                  age_sd + age_pd +
#                                  (1 + neg_aff_bd_lag | ppID) +
                                  (1 + age_pd | study),
                                data = data,
                                family = beta_family(link = "logit"))


fit_er_b_female <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                                 (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                 age_sd + age_pd +
                                 (1 + neg_aff_bd_lag | ppID) +
                                 (1 + age_pd | study),
                               dispformula = ~ 1 + (female_sd + female_pd) *
                                 (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                 age_sd + age_pd +
#                                 (1 + neg_aff_bd_lag | ppID) +
                                 (1 + age_pd | study),
                               data = data,
                               family = beta_family(link = "logit"))


fit_er_b_neg_aff <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                                     (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                     age_sd + age_pd +
                                     (1 + neg_aff_bd_lag | ppID) +
                                     (1 + neg_aff_pd  | study),
                                   dispformula = ~ 1 + (female_sd + female_pd) *
                                     (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                                     age_sd + age_pd +
#                                     (1 + neg_aff_bd_lag | ppID) +
                                     (1 + neg_aff_pd | study),
                                   data = data,
                                   family = beta_family(link = "logit"))


fit_er_b <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                              (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                              age_sd + age_pd +
                              (1 + neg_aff_bd_lag | ppID) +
                              (1 | study),
                            dispformula = ~ 1 + (female_sd + female_pd) *
                              (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                              age_sd + age_pd +
                              (1 | study),
                            data = data,
                            family = beta_family(link = "logit"))



# compare fit of models
anova_er_b <- anova(fit_er_b, fit_er_b_female, fit_er_b_neg_aff, fit_er_b_age,
                    fit_er_b_age_female, fit_er_b_age_neg_aff, fit_er_b_neg_aff_female,
                    fit_er_b_all)
knitr::kable(anova_er_b)

# => model with random intercept and random slope for negative affect provides best fit




saveRDS(anova_er_b, "R/05_RQ2a/reported_models/anova_er_b.RDS")


# check fixed effects;
car::Anova(fit_er_b_neg_aff, type = "III")

summary(fit_er_b_neg_aff)

# => model with random intercept and random slope for neg_aff provides best fit



# => evidence for random intercept and slope for dispersion

saveRDS(anova_er_b, "R/05_RQ2a/reported_models/anova_er_b.RDS")






### diagnostic checks ----

performance::check_model(fit_er_b_neg_aff)



### do tost ----

TOST_er_b <- do_TOST2(fit_er_b_neg_aff, covar = "female_pd",  sesoi = sesoi, type = "beta")

knitr::kable(TOST_er_b, digits = 4)

saveRDS(TOST_er_b, "R/05_RQ2a/reported_models/TOST_er_b.RDS")


saveRDS(fit_er_b_neg_aff, "R/05_RQ2a/reported_models/fit_er_b_neg_aff.RDS")




