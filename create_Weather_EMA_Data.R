library(readr)
library(dplyr)
library(lubridate)
library(tidyr)
library(janitor)
library(ggplot2)

## Read files ###
weather_raw <- read_csv(local_temp_file, show_col_types = FALSE)
mvpa_data <- read_csv(local_bout_file, show_col_types = FALSE)
ema_data <- read_csv(local_ema_file, show_col_types = FALSE)

## Filtering Data to retain US rows ###
weather_raw_filtered <- weather_raw %>%
  dplyr::filter(country == 'US') %>%
  dplyr::mutate(Date_UTC = as_date(ymd_hms(record_time))) 


## Missingness across variables ##
us_missingness <- weather_raw_filtered %>%
  summarise(across(everything(), list(
    na_count = ~sum(is.na(.)),
    na_percent = ~mean(is.na(.)) * 100
  ))) %>%
  # Pivot to a long format to make it easier to read
  pivot_longer(
    cols = everything(),
    names_to = c("column", ".value"),
    names_pattern = "(.*)_(na_count|na_percent)"
  ) %>%
  arrange(desc(na_percent))

## Retain variables with <94 missingness
variables_to_retain <- us_missingness %>%
  dplyr::filter(na_percent < 94) %>%
  pull(column)

## Temp EMA frame to capture essential vars to create final analysis matrix ##
## We created Date_UTC of Survey.Completed.Time_UTC_text
ema_processed_temp <- ema_data %>%
  dplyr::filter(!is.na(Survey.Completed.Time_UTC_text)) %>%
  dplyr::select(ID, Survey.Completed.Time_UTC_text) %>%
  dplyr::mutate(Date_UTC = as_date(ymd_hms(Survey.Completed.Time_UTC_text)))

## Temp weather frame to capture essential vars to create final analysis matrix ##
## We create Date_UTC from record_time ##
weather_temp <- weather_raw_filtered %>%
  dplyr::select(ID, record_time) %>%
  dplyr::mutate(Date_UTC = as_date(ymd_hms(record_time))) %>%
  dplyr::rename(weather_record_time = record_time) 



## For each of the ema survey UTC time, we join all the weather rows.
## We subtract EMA_UTC and weather_UTC (temporal_difference) 
## We include single weather row that precede ema_survey UTC 
## This results in a EMA_weather matrix for each ema_survey and weather data.
## We only include a single weather row preceding the ema_survey, the max time difference
## allowed is 120 mins. 

temporal_frame <- ema_processed_temp %>%
  dplyr::inner_join(weather_temp, by=c('ID','Date_UTC')) %>%
  dplyr::mutate(temporal_difference = difftime(Survey.Completed.Time_UTC_text,weather_record_time, units = 'mins')) %>%
  dplyr::filter(temporal_difference > 0) %>%
  dplyr::group_by(ID, Survey.Completed.Time_UTC_text) %>%
  slice_min(temporal_difference, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  dplyr::filter(temporal_difference < 120)


## The following sections creates a main EMA_weather dataframe that will be used for building models
## We are creating additional predictors Precipitation and Clouds. 
## We create additional predictor variable to represent day of the week (Weekday/Weekend)

total_analysis_frame <- temporal_frame %>%
  dplyr::inner_join(dplyr::select(ema_data, ID, Survey.Completed.Time_UTC_text, MVPA_lapse_Fitbit10,Intend.to.engage.MVPA,
                                  Fitbit_ModVig_10_b, Survey, Day.in.Program, Date.Prompt),
                    by=c('ID', 'Survey.Completed.Time_UTC_text')) %>%
  dplyr::mutate(MVPA_lapse_Fitbit10 = as.factor(MVPA_lapse_Fitbit10),
                Intend.to.engage.MVPA = as.factor(Intend.to.engage.MVPA)) %>%
  dplyr::inner_join(dplyr::select(weather_raw_filtered, ID, weather_vars,weather_group, record_time),
                    by=c('ID','weather_record_time' = 'record_time')) %>%
  dplyr::mutate(Precipitation = if_else(weather_group %in% c('Thunderstorm', 'Squall', 'Snow', 'Rain', 'Mist', 'Drizzle'), 'Yes', 'No')) %>%
  dplyr::mutate(Clouds = if_else(weather_group == 'Clouds','Yes','No')) %>%
  dplyr::mutate(Clouds = as.factor(Clouds),
                Precipitation = as.factor(Precipitation),
                Survey = as.factor(Survey)) %>%
  dplyr::mutate(
    day_of_week = wday(Date.Prompt, label = TRUE, abbr = FALSE),
    day_type = ifelse(wday(Date.Prompt) %in% c(1, 7), "Weekend", "Weekday"),
    day_type = factor(day_type, levels = c("Weekday", "Weekend")) # Set Weekday as baseline
  ) 

write.csv(total_analysis_frame, file='weather_main_frame.csv')

