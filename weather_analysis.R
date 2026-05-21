library(readr)
library(dplyr)
library(stringr)
library(tidyr)
library(janitor)
library(purrr)
library(lmerTest)
library(lme4)
library(broom.mixed)


source('helper.R')

total_analysis_frame <- read_csv('/Users/hrishi/Desktop/Rebecca/weather_analysis/weather_main_frame.csv')

### Define Outcomes###
outcomes <- c('MVPA_lapse_Fitbit10', 'Intend.to.engage.MVPA', 'Fitbit_ModVig_10_b' )

## Define Predictors ###
predictors <- c("visibility", "feels_like", "humidity", "pressure", "temperature", 
                  "wind_degree", "wind_speed", "min_temperature", "max_temperature","Precipitation", "Clouds")



analysis_frame <- total_analysis_frame %>%
  dplyr::mutate(Precipitation = if_else(Precipitation == 'Yes', 1, 0),
                Clouds = if_else(Clouds == 'Yes', 1, 0)) %>%
  dplyr::select(ID, !!outcome_sym, all_of(weather_vars), 
                day_type, Day.in.Program, Survey) %>%
  pivot_longer(cols = all_of(weather_vars),
               names_to = 'weather_metric',   
               values_to = 'weather_value',
               values_transform = list(weather_value = as.numeric))


model1 <- "{outcome} ~ predictor + day_type + Day.in.Program + Survey + (1 | ID)"
model2 <- "{outcome} ~ predictor + day_type + Day.in.Program + Survey + (1 + predictor | ID)"

results <- run_comparison_pipeline(analysis_frame, model1, model2, outcomes, predictors)