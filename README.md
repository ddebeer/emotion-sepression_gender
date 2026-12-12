# Men do not suppress emotions more than women in everyday life: Evidence from large scale experience-sampling data


This repository contains R-code, data and results related to the study: "Men do not suppress emotions more than women in everyday life: Evidence from large scale experience-sampling data". 

The preregistration form can be found on OSF via this link: https://osf.io/84uqe


## Raw Data

The raw data from each study included in our analysis is part of the EMOTE data base (Kalokerinos, et al., 2026). Although the raw .csv files for each individual study are not included on this github repository, they can be obtained by sending a request to the maintainers of the EMOTE database. The following link can be used to request data: <https://emotedatabase.com/requestid/LX5RQSRPFX>

To reproduce the results, store the raw data in the `Data-raw` folder within this project, and run the code step by step.



## R-code

In the folder `R` the following folders can be found: 

- `01_preprocess-data`: R-script related to preprocessing the data

- `02_descriptives`: R-scripts related to computing descriptives of each of the 11 studies

- `03_RQ1a`: R-scripts & results related to analyses related to research question RQ1a (with person-level data from 8 studies)

- `04_RQ1b`: R-scripts & results related to analyses related to research question RQ1b (with person-level data from all 11 studies)

- `04_RQ1b_limited-studies`: R-scripts & results related to analyses related to research question RQ1b using only the data from studies in which the momentary measures of emotion suppression were NOT on a binary response scale (with person-level data from 9 studies)

- `04_RQ1b_three-level`: R-scripts & results related to analyses related to research question RQ1b using only the data from studies in which the momentary measures of emotion suppression were NOT on a binary response scale, but without aggregating (with beep-level data from 9 studies)


- `05_RQ2a`:

- `91_img`: R-scripts used to create the figures in the manuscript 


Each folder contains the code and some results for a specific step in the data analysis.


### 01_proprocess-data


The folder `01_preprocess-data` contains the R-scripts that were used to preprocess the data. Because each included study used different variable names, coding schemes, ... separate preprocessing files were created for each study. The study specific preprocessing R-scripts have a name with prefix `99_`. Each preprocessing R script results in saving three data files (with .RDS extension) at different locations. The three saved data files are: 

1. a file with the beep-level-data, saved in the folder `Data/beep-level-data/`

2. a file with the person-level-data, saved in the folder `Data/person-level-data/` beep-level measures are aggregated per person, by computed the average value across all beeps with a response.

3. a file with descriptives and computed scale statistics (Chronbach's alpha, ...),  saved in the folder `Data/descriptives/`

Hence, for each included EMOTE study, three files are saved.


In addition to preprocessing R-scripts per study (with prefix `99_`) the following R scripts are included in the `01_proprocess-data` folder: 

- `1_preprocess.R`

- `2_combine-person-level-data.R`

- `3_combine-beep-level-data.R`

The utility of these to files is discussed in the following sections.


#### `1_preprocess.R`

The R script `1_preprocess.R` can be seen as a convenience wrapper around all the preprocessing R-scripts per study (with prefix `99_`). That is, the R script `1_preprocess.R` executes the study specific preprocessing R scripts (with prefix `99_`) sequentially.


#### `2_combine-person-level-data.R`

The R script `2_combine-person-level-data.R` contains R code that combines all the person level data from the included EMOTE studies. All person-level-data files are loaded and combined. Participants across studies that report a gender different from `male` or `female` are excluded form the data.

For the combined person-level data the following variables are computed: for the covariates `age`, `female` (a dummy coded indicator for gender), and `negative_affect` (i.e., for each person the average of his or her momentary negative affect responses) are decomposed into a level 1 (person level) and and a level 2 (study level) component. More specifically, person deviations from the study average are computed, resulting in `age_pd`, `female_pd`, and `neg_aff_pd`, where the `_pd` suffix stands for "person deviation". In addition, for each covariate, the study deviation from the overall mean is computed, resulting in `age_sd`, `female_sd`, and `neg_aff_sd`, where the suffix `_sd` stands for "study deviation".

The resulting person level data is saved as `Data/person-level-data.RDS1`.


#### `3_combine-beep-level-data.R`

The R script `3_combine-beep-level-data.R` contains R code that combines all the beepl level data from the included EMOTE studies. All beep-level-data files are loaded and combined. Participants across studies that report a gender different from `male` or `female` are excluded form the data. 

The covariates that were computed in the R script `2_combine-person-level-data.R` are included in the beep-level data, by merging the beep-level data with the person-level data.

In addition, for momentary negative affect, sadness and anger, the beep-level scores are centered using the person mean, resulting beep-level deviations from the person mean. As such, the scores for momentary negative affect, sadness and anger are decompsed into a study-level deviation, a person-level deviation, and a beep-level deviation. The beep-level deviations are  `neg_aff_bd`, `sad_bd`, and `anger_bd`, where the `_bd` suffix stands for "beep deviation" form the person average. 

Finally, for lagged values were computed for the beep-level deviations, resulting in `neg_aff_bd_lag`, `sad_bd_lag`, and `anger_bd_lag`.
 



### 02_descriptives

The 02_descriptives folder contains a and R-script (`01_combine-descriptives.R`) in which the descriptive statitistics of each study are combined. In addition, the quarto file (`02_descriptives.qmd`) creates tables with descriptive information about the studies. The information from these tables is used in Table 1 in the manuscript. Finally, the folder contains the rendered .pdf result: `02_descriptives.pdf`. 




### 03_RQ1a

This folder contains the code and the results for the analyses related to research question RQ1a. The results are found in [this .pdf document](https://github.com/ddebeer/emotion-sepression_gender/blob/main/R/03_RQ1a/4_reported-results_RQ1a.pdf)

### 04_RQ1b

This folder contains the code and the results for the analyses related to research question RQ1b. The results are found in [this .pdf document](https://github.com/ddebeer/emotion-sepression_gender/blob/main/R/04_RQ1b/4_reported-results_RQ1b.pdf)


### 04_RQ1b_limited-studies

This folder contains the code and the results for the analyses related to research question RQ1b. The results are found in [this .pdf document](https://github.com/ddebeer/emotion-sepression_gender/blob/main/R/04_RQ1b_limited-studies/4_reported-results_RQ1b.pdf)


### 04_RQ1b_three-level

This folder contains the code and the results for the analyses related to research question RQ1b. The results are found in [this .pdf document](https://github.com/ddebeer/emotion-sepression_gender/blob/main/R/04_RQ1b_three-level/4_reported-results_RQ1b.pdf)


### 05_RQ2a



### 91_img

This folder contains the code to create the figures in the manuscript: 

- [figure 1a](https://github.com/ddebeer/emotion-sepression_gender/blob/main/img/plot_trait.pdf)
- [figure 1b](https://github.com/ddebeer/emotion-sepression_gender/blob/main/img/plot_daily.pdf)
- [a forest plot to compare the estimated gender difference for trait vs average momentary emotion suppresion](https://github.com/ddebeer/emotion-sepression_gender/blob/main/img/forest-plot.pdf)


## References

Kalokerinos, E. K., Russo-Batterham, D., Grewal, K. K., Moeck, E. K., Wilson, E., Smith, I., Greenaway, K. H., Garrett, P., Shrestha, K. M., Kuppens, P., & Koval, P. (2026). The EMOTE Database: An open, searchable database of experience sampling data mapping everyday emotion processes. PsyArXiv. <https://osf.io/preprints/psyarxiv/h7kxd_v1/> 
