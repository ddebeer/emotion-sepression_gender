# Combine and beep-level data and add person-level and study-level covariates

# This R-script combines the preprocessed beep-level data and adds
# person-level and study-level covariates


# install required packages ----
if(!require("dplyr")) install.packages("dplyr")
library(dplyr)

# list files
data_files <- list.files("Data/beep-level-data", full.names = TRUE)


# Combine beep level data ----

data <- do.call(rbind, lapply(data_files, function(file){
  #browser()
  data <- readRDS(file)

  # check if anger is present
  if("anger" %in% names(data)) {
    data$has_anger <- TRUE
  } else {
    data$has_anger <- FALSE
    data$anger_pm <- data$anger_pmc <- data$anger_pmc_lag <- 0
  }

  # check if sad is present
  if("sad" %in% names(data)) {
    data$has_sad <- TRUE
  } else {
    data$has_sad <- FALSE
    data$sad_pm <- data$sad_pmc <- data$sad_pmc_lag <- 0
  }

  # check if erq is present
  if("erq" %in% names(data)) {
    data$has_erq <- TRUE
  } else {
    data$has_erq <- FALSE
    data$erq <- 0
  }

  # check if type is binary
  if(all(data$type == "binary")) {
    print(file)
    data$er_b <- NA
  }


  # check
  if(any(data$er_b >= 1, na.rm = TRUE)) {
    browser()
  }


  data <- data |> ungroup() |>
    select(er, er_b,
           neg_aff_pm, neg_aff_pmc, neg_aff_pmc_lag,
           anger_pm, anger_pmc, anger_pmc_lag, has_anger,
           sad_pm, sad_pmc, sad_pmc_lag, has_sad,
           ppID, study, type, time_diff)
  print(paste0(file, "   OK"))
  data
}))


# add person_level_data
person_level_data <- readRDS("Data/person-level-data.RDS")


data <- left_join(data,
                  person_level_data |> select(ppID, study,
                                              age_sd, female_sd, neg_aff_sd,
                                              age_pd, female_pd, neg_aff_pd),
                  by = c("ppID", "study"))

data <- data |> rename(
  neg_aff_bd = neg_aff_pmc,
  neg_aff_bd_lag = neg_aff_pmc_lag,
  anger_bd = anger_pmc,
  anger_bd_lag = anger_pmc_lag,
  sad_bd = sad_pmc,
  sad_bd_lag = sad_pmc_lag
) |> mutate(
  er = er / 100,
  er_b = (0.0005 + er) / 1.001
)

# save combined data
saveRDS(data, "Data/beep-level-data.RDS")



