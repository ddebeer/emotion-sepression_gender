<<<<<<< HEAD
# RQ2 a
=======
# RQ1 b
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a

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
                          (1 + female_pd + neg_aff_pd + age_pd | study),
                        dispformula = ~ 1 + (female_sd + female_pd) *
                          (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                          age_sd + age_pd +
<<<<<<< HEAD
=======
                          (1 + neg_aff_bd_lag | ppID) +
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
                          (1 + female_pd + neg_aff_pd + age_pd | study),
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
<<<<<<< HEAD
                                  (1 + neg_aff_pd + age_pd | study),
=======
                                  (1 + neg_aff_bd_lag | ppID) +
                                  (1 + neg_aff_pd + age_pd | study)
                                age_sd + age_pd,,
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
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
<<<<<<< HEAD
=======
                          (1 + neg_aff_bd_lag | ppID) +
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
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
<<<<<<< HEAD
=======
                          (1 + neg_aff_bd_lag | ppID) +
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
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
<<<<<<< HEAD
                                  (1 + age_pd | study),
=======
                                  (1 + neg_aff_bd_lag | ppID) +
                                  (1 + age_pd | study)
                                age_sd + age_pd,,
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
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
<<<<<<< HEAD
=======
                                 (1 + neg_aff_bd_lag | ppID) +
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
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
<<<<<<< HEAD
=======
                                     (1 + neg_aff_bd_lag | ppID) +
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
                                     (1 + neg_aff_pd | study),
                                   data = data,
                                   family = beta_family(link = "logit"))


fit_er_b <- glmmTMB(er_b ~ 1 + (female_sd + female_pd) *
                              (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                              age_sd + age_pd +
                              (1 + neg_aff_bd_lag | ppID) +
<<<<<<< HEAD
                              (1 | study),
                            dispformula = ~ 1 + (female_sd + female_pd) *
                              (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                              age_sd + age_pd +
                              (1 | study),
=======
                              (1 + | study),
                            dispformula = ~ 1 + (female_sd + female_pd) *
                              (neg_aff_sd + neg_aff_pd + neg_aff_bd_lag) +
                              age_sd + age_pd +
                              (1 + neg_aff_bd_lag | ppID) +
                              (1 + | study),
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
                            data = data,
                            family = beta_family(link = "logit"))



# compare fit of models
anova_er_b <- anova(fit_er_b, fit_er_b_female, fit_er_b_neg_aff, fit_er_b_age,
                    fit_er_b_age_female, fit_er_b_age_neg_aff, fit_er_b_neg_aff_female,
                    fit_er_b_all)
knitr::kable(anova_er_b)

<<<<<<< HEAD
# => model with random intercept and random slope for negative affect provides best fit




saveRDS(anova_er_b, "R/05_RQ2a/reported_models/anova_er_b.RDS")


# check fixed effects;
car::Anova(fit_er_b_neg_aff, type = "III")

summary(fit_er_b_neg_aff)
=======
# => model with random intercept and random slope for neg_aff provides best fit



# random effects for dispersion
fit_er_b_2 <- glmmTMB(er_b ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                        age_sd + age_pd +
                        (1 + neg_aff_pd| study),
                      dispformula = ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                        age_sd + age_pd +
                        (1  | study),
                      data = data,
                      family = beta_family(link = "logit"))


fit_er_b_3 <- glmmTMB(er_b ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                        age_sd + age_pd +
                        (1 + neg_aff_pd| study),
                      dispformula = ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                        age_sd + age_pd +
                        (1 + neg_aff_pd | study),
                      data = data,
                      family = beta_family(link = "logit"))

anova_er_b <- anova(fit_er_b, fit_er_b_female, fit_er_b_neg_aff, fit_er_b_age, fit_er_b_2, fit_er_b_3)
knitr::kable(anova_er_b)

# => evidence for random intercept and slope for dispersion

saveRDS(anova_er_b, "R/04_RQ1b/reported_models/anova_er_b.RDS")


# check fixed effects;
car::Anova(fit_er_b_3, type = "III")

summary(fit_er_b_3)
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a



### diagnostic checks ----
<<<<<<< HEAD
performance::check_model(fit_er_b_neg_aff)
=======
performance::check_model(fit_erq_b_2)
>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a



### do tost ----
# setting the SESOI

# overall gender difference in Gross & John (2003) and in Rogier (2019)
men <- c(3.64, 3.70)
women <- c(3.14, 3.18)
# transform to [0-1]-scale
diff <- ((men - women)) / 6
# take half and average over two studies
sesoi <- mean(diff / 2)

<<<<<<< HEAD
TOST_er_b <- do_TOST2(fit_er_b_all, covar = "female_pd",  sesoi = sesoi, type = "beta")

knitr::kable(TOST_er_b, digits = 4)

saveRDS(TOST_er_b, "R/05_RQ2a/reported_models/TOST_er_b.RDS")


=======
TOST_er_b <- do_TOST(fit_er_b_all, covar = "female_pd",  sesoi = sesoi, type = "beta")

knitr::kable(TOST_er_b, digits = 4)

saveRDS(TOST_er_b, "R/04_RQ1b/reported_models/TOST_er_b.RDS")








#*****************************************************************************#







# RQ1 b - Gaussian model ----

## using female dummy (0 - 1) ----

### model selection ----
# random structure from complex to intercept only
fit_er_all <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                      age_sd + age_pd +
                      (1 + female_pd + neg_aff_pd + age_pd | study),
                    data = data)

fit_er_age_neg_aff <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                              age_sd + age_pd +
                              (1 + neg_aff_pd + age_pd | study),
                            data = data)

fit_er_age_female <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                             age_sd + age_pd +
                             (1 + female_pd + age_pd | study),
                           data = data)

fit_er_neg_aff_female <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                                 age_sd + age_pd +
                                 (1 + female_pd + neg_aff_pd | study),
                               data = data)

fit_er_age <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                      age_sd + age_pd +
                      (1 + age_pd | study),
                    data = data)

fit_er_neg_aff <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                          age_sd + age_pd +
                          (1 + neg_aff_pd | study),
                        data = data)

fit_er_female <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                         age_sd + age_pd +
                         (1 + female_pd | study),
                       data = data)

fit_er <- lmer(er ~ 1 + female_sd + female_pd + neg_aff_sd + neg_aff_pd +
                  age_sd + age_pd +
                  (1 | study),
                data = data)

# compare fit of models
anova_er <- anova(fit_er, fit_er_neg_aff, fit_er_female, fit_er_age,
                   fit_er_age_female, fit_er_age_neg_aff, fit_er_neg_aff_female,
                   fit_er_all)
knitr::kable(anova_er)

# => model with random intercept and random slope for neg_aff provides best fit (AIC)

### diagnostic checks ----
performance::check_model(fit_er_neg_aff)



### do tost ----
# setting the SESOI

# overall gender difference in Gross & John (2003) and in Rogier (2019)
men <- c(3.64, 3.70)
women <- c(3.14, 3.18)
# transform to [0-1]-scale
diff <- ((men - women)) / 6
# take half and average over two studies
sesoi <- mean(diff / 2)


knitr::kable(do_TOST(fit_er_neg_aff, covar = "female_pd", sesoi = sesoi, type = "gauss"), digits = 4)

>>>>>>> 86077816ce53176866fbb3ce5e7de08e4beb378a
