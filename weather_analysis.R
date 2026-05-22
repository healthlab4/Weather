library(readr)
library(dplyr)
library(stringr)
library(tidyr)
library(janitor)
library(purrr)
library(lmerTest)
library(lme4)
library(broom.mixed)

## helper.R includes all the functions
source('helper.R')

total_analysis_frame <- read_csv('/Users/hrishi/Desktop/Rebecca/weather_analysis/weather_main_frame.csv')

## Updating for pivot_longer to process ##
total_analysis_frame <- total_analysis_frame %>%
  dplyr::mutate(
    Precipitation = if_else(Precipitation == 'Yes', 1, 0),
    Clouds = if_else(Clouds == 'Yes', 1, 0)
  )

# Outcomes
outcomes <- c('MVPA_lapse_Fitbit10', 'Intend.to.engage.MVPA', 'Fitbit_ModVig_10_b')

#w
predictors <- c("visibility", "feels_like", "humidity", "pressure", "temperature", 
                "wind_degree", "wind_speed", "min_temperature", "max_temperature", "Precipitation", "Clouds")

covariates <- c('day_type', 'Day.in.Program', 'Survey')

covariates_string <- paste(covariates, collapse = " + ")

# Build explicit structural string paths
model1 <- paste0("{outcome} ~ weather_value + ", covariates_string, " + (1 | ID)")
model2 <- paste0("{outcome} ~ weather_value + ", covariates_string, " + (1 + weather_value | ID)")

all_results <- list()

for(outcome in outcomes){
  message("Processing: ", outcome)
  
  data <- prepare_analysis_data(total_analysis_frame, outcome, predictors, covariates)
  
  outcome_results <- run_comparison_pipeline(
    prepared_data    = data, 
    model_1_template = model1, 
    model_2_template = model2, 
    outcome_vector   = outcome, 
    predictor_vector = predictors
  )
  
  if(!is.null(outcome_results)) {
    all_results[[outcome]] <- outcome_results
  }
}

# Compile final master dataset
final_master_table <- bind_rows(all_results, .id = "outcome_name") %>%
  dplyr::group_by(outcome_name) %>%
  dplyr::arrange(p.value) %>%
  dplyr::mutate(p_adjusted = p.adjust(p.value, method = 'holm')) %>%
  dplyr::ungroup() %>%
  dplyr::select(outcome_name, weather_metric, estimate, std.error,statistic, p.value, p_adjusted, 
                odds_ratio, or_conf_low, or_conf_high, model_used, variable_treatment, outcome_type)

time_stamp <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")

file_name <- paste('weather_modeling_output',time_stamp, 'csv', sep=".")

write_csv(final_master_table, file = file_name)


