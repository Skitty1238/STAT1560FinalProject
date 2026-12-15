library(tidyverse)

#' Summarize daily air quality observations
#'
#' Calculates descriptive AQI statistics and the frequency and
#' proportion of elevated AQI days across selected groups.
#'
#' @param data A cleaned daily AQI dataframe, 
#' assumed to have a column called aqi, and columns given in ...
#' @param ... Variables to group by (e.g., region, season, year).
#' @param threshold Numeric AQI threshold for defining elevated
#' air quality conditions. Defaults to 50.
#'
#' @return A dataframe containing AQI summary statistics, the
#' number of observations, and the number and proportion of
#' elevated AQI days for each group.
#' 
#' @details Assumes no missing values in the required columns. 
#' (...) allows passing of variable number of grouping variables as 
#' arguments -- makes the function reusable for different groupings
summarize_aqi <- function(data, ..., threshold = 50) { 
  
  summary <- data %>%
    group_by(...) %>%
    summarise(
      num_days = n(),
      mean_aqi = mean(aqi),
      median_aqi = median(aqi),
      sd_aqi = sd(aqi),
      min_aqi = min(aqi),
      max_aqi = max(aqi),
      elevated_days = sum(aqi > threshold),
      prop_elevated = mean(aqi > threshold)
    ) %>%
    ungroup()
  
  return(summary)
}

#' Identify consecutive elevated AQI episodes
#'
#' Identifies consecutive stretches of days exceeding a specified
#' AQI threshold within each CBSA. Missing dates interrupt episodes
#' (i.e. we do not impute between missing dates). Episodes are assigned to the 
#' season and year in which they begin.
#'
#' @param data A cleaned daily AQI dataframe, assumed to have columns
#' cbsa_code, city, region, season, year, date, and aqi. 
#' Assumes one observation per CBSA per date.
#' 
#' @param threshold Numeric AQI threshold for defining elevated 
#' air quality conditions. Defaults to 50.
#'
#' @return A dataframe containing one row per identified episode,
#' including its CBSA, geographic region, starting season and year,
#' start date, end date, duration, mean AQI, and maximum AQI.
#'
#' @details Assumes no missing values in the required columns.
identify_episodes <- function(data, threshold = 50) {
  
  episodes <- data %>%
    group_by(cbsa_code) %>%
    arrange(date, .by_group = TRUE) %>%
    
    # Identify elevated days and beginnings of episodes
    mutate(
      is_elevated = aqi > threshold, 
      # boolean col identifying if epsiode is elevated / not elevated
      
      new_episode = is_elevated & ( # col
        !lag(is_elevated, default = FALSE) | # check whether prev observation elevated
          is.na(lag(date)) |
          as.numeric(date - lag(date)) != 1
      ),
      # boolean col identifying if epsiode is standalone or part of a streak
      
      episode_id = cumsum(new_episode) # cumulative sum
    ) %>%
    
    # Retain only elevated days
    filter(is_elevated) %>%
    
    # Summarize each individual episode
    group_by(cbsa_code, episode_id) %>% # group by episode
    summarise(
      city = first(city),
      region = first(region),
      season = first(season),
      year = first(year),
      start_date = min(date),
      end_date = max(date),
      duration = n(),
      mean_aqi = mean(aqi),
      max_aqi = max(aqi)
    ) %>%
    ungroup()
  
  return(episodes)
}

#' Summarize elevated AQI episodes
#'
#' Calculates summary statistics describing the frequency,
#' duration, and severity of elevated AQI episodes across
#' selected groups.
#'
#' @param episodes A dataframe of elevated AQI episodes generated
#' by identify_episodes(), assumed to have columns duration, mean_aqi, max_aqi,
#' as well as columns in ...
#' @param ... Variables to group by (e.g., region, season, year).
#' 
#' @return A dataframe containing episode counts, duration
#' statistics, total episode days, severity statistics, and
#' the proportion of episodes lasting at least two days
#' for each group.
#' 
#' @details Assumes no missing values in the required columns.
summarize_episodes <- function(episodes, ...) {
  
  summary <- episodes %>%
    group_by(...) %>%
    summarise(
      num_episodes = n(),
      mean_duration = mean(duration),
      median_duration = median(duration),
      sd_duration = sd(duration),
      max_duration = max(duration),
      total_elevated_days = sum(duration),
      mean_episode_aqi = mean(mean_aqi),
      max_aqi = max(max_aqi),
      prop_multiday = mean(duration >= 2)
    ) %>%
    ungroup()
  
  return(summary)
}

#' Calculate AQI category transition probabilities
#'
#' Calculates the frequency and probability of transitioning
#' between AQI categories on consecutive days within each CBSA.
#' Observations separated by missing dates are excluded.
#' Transitions are grouped using the starting day's characteristics.
#'
#' @param data A cleaned daily AQI dataframe, assumed to have columns
#' cbsa_code, date, and category, as well as columns in (...). 
#' Assumes one observation per CBSA per date.
#' @param ... Variables to group by (e.g., region, season, year).
#'
#' @return A dataframe containing starting and subsequent AQI
#' categories, transition counts, and conditional transition
#' probabilities for each group. Transitions with zero observed
#' frequency are omitted.
#' 
#' @details Assumes no missing values in the required columns.
#' Does not require all six AQI categories to be present in the
#' input dataframe. Probabilities are calculated only for starting
#' categories with observed consecutive-day transitions.
calculate_transitions <- function(data, ...) {
  
  transitions <- data %>%
    group_by(cbsa_code) %>%
    arrange(date, .by_group = TRUE) %>%
    
    # Identify the next observation
    mutate(
      from_category = category,
      to_category = lead(category), 
      # next category not hardcoded, dependent on data
      next_date = lead(date)
    ) %>%
    
    # Retain only consecutive daily observations
    filter(
      !is.na(next_date),
      as.numeric(next_date - date) == 1
    ) %>%
    ungroup() %>%
    
    # Count transitions between categories
    group_by(..., from_category, to_category) %>%
    summarise(
      num_transitions = n(),
    ) %>%
    ungroup()  %>%
    
    # Calculate transition probabilities
    group_by(..., from_category) %>%
    mutate(
      probability = num_transitions / sum(num_transitions)
    ) %>%
    ungroup()
  
  return(transitions)
}

#' Summarize PM2.5 concentrations across wind conditions
#'
#' Calculates descriptive statistics for daily PM2.5
#' concentrations across specified wind conditions and
#' geographic or temporal groupings.
#'
#' @param data A cleaned PM2.5 and wind dataframe containing
#' pm25 and site_id columns.
#' @param ... Variables used to group observations.
#' @param threshold Numeric PM2.5 concentration threshold
#' for identifying elevated observations (default 35).
#'
#' @return A summary dataframe containing observation counts,
#' monitoring site counts, PM2.5 concentration statistics,
#' and the proportion of elevated observations.
summarize_wind_impact <- function(data, ..., threshold = 35) {
  
  summary <- data %>%
    filter(!is.na(pm25)) %>%
    group_by(...) %>%
    summarise(
      num_days = n(),
      num_sites = n_distinct(site_id),
      mean_pm25 = mean(pm25),
      median_pm25 = median(pm25),
      sd_pm25 = sd(pm25),
      min_pm25 = min(pm25),
      max_pm25 = max(pm25),
      elevated_days = sum(pm25 > threshold),
      prop_elevated = mean(pm25 > threshold)
    ) %>%
    ungroup()
  
  return(summary)
}