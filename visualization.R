library(tidyverse)

# AQI

#' Plot annual mean and median AQI
#'
#' Visualizes changes in mean and median AQI over time.
#'
#' @param data An annual AQI summary dataframe containing
#' year, mean_aqi, and median_aqi columns.
#'
#' @return A ggplot object displaying annual AQI trends.
plot_annual_aqi <- function(data) {
  
  plot <- ggplot(data, aes(x = year)) +
    geom_line(aes(y = mean_aqi, color = "Mean")) +
    geom_point(aes(y = mean_aqi, color = "Mean")) +
    geom_line(aes(y = median_aqi, color = "Median")) +
    geom_point(aes(y = median_aqi, color = "Median")) +
    labs(
      title = "Annual AQI Trends Across U.S. CBSAs",
      x = "Year",
      y = "AQI",
      color = "Statistic" # diff color for mean and median
    ) +
    scale_x_continuous(breaks = unique(data$year)) +
    theme_minimal()
  
  return(plot)
}

#' Plot annual proportion of elevated AQI observations
#'
#' Visualizes changes in the percentage of elevated AQI
#' observations over time.
#'
#' @param data An annual AQI summary dataframe containing
#' year and prop_elevated columns.
#'
#' @return A ggplot object displaying annual elevated AQI trends.
plot_annual_elevated <- function(data) {
  
  plot <- ggplot(data, aes(x = year, y = prop_elevated * 100)) +
    geom_line() +
    geom_point() +
    labs(
      title = "Annual Trends in Elevated AQI",
      x = "Year",
      y = "Elevated AQI Observations (%)"
    ) +
    scale_x_continuous(breaks = unique(data$year)) +
    theme_minimal()
  
  return(plot)
}

#' Plot regional and seasonal elevated AQI patterns
#'
#' Visualizes the proportion of elevated AQI observations
#' across geographic regions and seasons using a heatmap.
#'
#' @param data A summary dataframe containing region, season,
#' and prop_elevated columns.
#'
#' @return A ggplot object displaying regional and seasonal
#' elevated AQI patterns.
plot_regional_seasonal <- function(data) {
  
  plot <- ggplot(data, aes(x = season, y = region,
                           fill = prop_elevated * 100)) +
    geom_tile(color = "white", linewidth = 0.8) +
    geom_text(aes(label = round(prop_elevated * 100, 1))) + # adds pct labels
    scale_x_discrete(limits = c("Winter", "Spring",
                                "Summer", "Fall")) +
    scale_fill_gradient(low = "white", high = "steelblue") +
    labs(
      title = "Elevated AQI Across Regions and Seasons",
      x = "Season",
      y = "Region",
      fill = "Elevated AQI (%)"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot seasonal distribution of dominant pollutants
#'
#' Visualizes the relative contribution of each defining
#' pollutant to elevated AQI observations across seasons.
#'
#' @param data A dataframe containing season, pollutant,
#' and proportion columns.
#'
#' @return A ggplot object displaying seasonal pollutant
#' distributions.
plot_seasonal_pollutants <- function(data) {
  
  plot <- ggplot(data, aes(x = season,
                           y = proportion * 100,
                           fill = pollutant)) +
    geom_col(color = "white") +
    scale_x_discrete(limits = c("Winter", "Spring",
                                "Summer", "Fall")) +
    labs(
      title = "Dominant Pollutants on Elevated AQI Days",
      x = "Season",
      y = "Percentage of Elevated AQI Observations",
      fill = "Pollutant"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot distribution of elevated AQI episode durations
#'
#' Visualizes the frequency of elevated AQI episodes
#' of different durations.
#'
#' @param data An episode dataframe containing a numeric
#' duration column.
#' @param max_days Maximum duration displayed on the plot.
#' Defaults to 30.
#'
#' @return A ggplot object displaying episode durations.
plot_episode_duration <- function(data, max_days = 30) {
  
  plot <- ggplot(data, aes(x = duration)) +
    geom_histogram(
      binwidth = 1,
      boundary = 0.5,
      fill = "steelblue",
      color = "white"
    ) +
    coord_cartesian(xlim = c(0.5, max_days + 0.5)) +
    labs(
      title = "Distribution of Elevated AQI Episode Durations",
      subtitle = "Showing the shorter-duration portion of the distribution",
      x = "Episode Duration (Days)",
      y = "Number of Episodes"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot regional and seasonal episode characteristics
#'
#' Compares the frequency, duration, and severity of
#' elevated AQI episodes across regions and seasons.
#'
#' @param data An episode summary dataframe containing region,
#' season, episodes_per_100_days, mean_duration, and
#' mean_episode_aqi columns.
#'
#' @return A faceted ggplot object displaying episode
#' characteristics across regions and seasons.
plot_episode_comparison <- function(data) {
  
  plot_data <- data %>%
    pivot_longer(
      cols = c(episodes_per_100_days, mean_duration,
               mean_episode_aqi),
      names_to = "metric",
      values_to = "value"
    ) %>%
    mutate(
      metric = case_when(
        metric == "episodes_per_100_days" ~
          "Frequency (Episodes per 100 Days)",
        metric == "mean_duration" ~
          "Mean Duration (Days)",
        metric == "mean_episode_aqi" ~
          "Mean Episode AQI"
      )
    )
  
  plot <- ggplot(plot_data, aes(x = region, y = value,
                                fill = season)) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.7,
      color = "white",
      linewidth = 0.3
    ) +
    facet_wrap(~ metric, scales = "free_y", ncol = 1) + # split by metric
    scale_fill_discrete(
      limits = c("Winter", "Spring", "Summer", "Fall")
    ) +
    labs(
      title = "Elevated AQI Episode Characteristics",
      x = "Region",
      y = NULL,
      fill = "Season"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot CBSAs with persistent elevated AQI episodes
#'
#' Compares average elevated AQI episode durations across
#' selected CBSAs using a horizontal bar plot.
#'
#' @param data An episode summary dataframe containing
#' city and mean_duration columns.
#'
#' @return A ggplot object displaying mean episode duration
#' across selected CBSAs.
plot_cbsa_episodes <- function(data) {
  
  plot <- ggplot(data, aes(x = reorder(city, mean_duration),
                           y = mean_duration)) +
    geom_col(fill = "steelblue", color = "white",
             width = 0.75) +
    geom_text(aes(label = round(mean_duration, 1)),
              hjust = -0.2) +
    coord_flip() +
    labs(
      title = "CBSAs with the Longest Average AQI Episodes",
      x = "CBSA",
      y = "Mean Episode Duration (Days)"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot AQI category transition probabilities
#'
#' Visualizes the probability of transitioning between
#' AQI categories on consecutive days using a heatmap.
#'
#' @param data A transition dataframe containing
#' from_category, to_category, and probability columns.
#'
#' @return A ggplot object displaying AQI transition
#' probabilities.
plot_aqi_transitions <- function(data) {
  
  # Order AQI categories by severity
  categories <- c(
    "Good", "Moderate",
    "Unhealthy for Sensitive Groups",
    "Unhealthy", "Very Unhealthy", "Hazardous"
  )
  
  plot <- ggplot(data, aes(x = to_category,
                           y = from_category,
                           fill = probability * 100)) +
    geom_tile(color = "white", linewidth = 0.8) +
    geom_text(aes(label = round(probability * 100, 2))) +
    scale_x_discrete(limits = categories) +
    scale_y_discrete(limits = rev(categories)) +
    scale_fill_gradient(low = "white", high = "steelblue",
                        limits = c(0, 100)) +
    labs(
      title = "AQI Category Transition Probabilities",
      x = "Next Day's AQI Category",
      y = "Current Day's AQI Category",
      fill = "Probability (%)"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid = element_blank()
    )
  
  return(plot)
}

# WIND AND PM2.5

#' Plot PM2.5 concentrations by wind speed
#'
#' Compares mean daily PM2.5 concentrations across
#' wind speed ranges.
#'
#' @param data A summary dataframe containing
#' wind_speed_range and mean_pm25 columns.
#'
#' @return A ggplot bar plot.
plot_wind_speed <- function(data) {
  
  plot <- ggplot(data, aes(x = wind_speed_range,
                           y = mean_pm25)) +
    geom_col(fill = "steelblue", color = "white") +
    geom_text(
      aes(label = round(mean_pm25, 1)),
      vjust = -0.5
    ) +
    scale_x_discrete(
      limits = c("0-1 m/s", "1-2 m/s",
                 "2-3 m/s", "3+ m/s")
    ) +
    labs(
      title = "Mean PM2.5 Concentration by Wind Speed",
      x = "Wind Speed Range",
      y = "Mean PM2.5 (µg/m³)"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot PM2.5 concentrations by wind direction
#'
#' Compares mean daily PM2.5 concentrations across
#' the eight cardinal and intercardinal wind directions.
#'
#' @param data A summary dataframe containing
#' wind_category and mean_pm25 columns.
#'
#' @return A ggplot bar plot.
plot_wind_direction <- function(data) {
  
  plot <- ggplot(data, aes(x = wind_category,
                           y = mean_pm25)) +
    geom_col(fill = "steelblue", color = "white") +
    geom_text(
      aes(label = round(mean_pm25, 1)),
      vjust = -0.5
    ) +
    scale_x_discrete(
      limits = c("N", "NE", "E", "SE",
                 "S", "SW", "W", "NW")
    ) +
    labs(
      title = "Mean PM2.5 Concentration by Wind Direction",
      x = "Wind Direction",
      y = "Mean PM2.5 (µg/m³)"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot seasonal differences in wind speed and PM2.5
#'
#' Compares mean daily PM2.5 concentrations across
#' wind speed ranges and seasons.
#'
#' @param data A summary dataframe containing season,
#' wind_speed_range, and mean_pm25 columns.
#'
#' @return A grouped ggplot bar plot.
plot_seasonal_wind <- function(data) {
  
  plot <- ggplot(data, aes(x = wind_speed_range,
                           y = mean_pm25,
                           fill = season)) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.7,
      color = "white",
      linewidth = 0.3
    ) +
    scale_x_discrete(
      limits = c("0-1 m/s", "1-2 m/s",
                 "2-3 m/s", "3+ m/s")
    ) +
    scale_fill_discrete(
      limits = c("Winter", "Spring", "Summer", "Fall")
    ) +
    labs(
      title = "Mean PM2.5 Concentration by Wind Speed and Season",
      x = "Wind Speed Range",
      y = "Mean PM2.5 (µg/m³)",
      fill = "Season"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot PM2.5 concentrations by monitoring site and wind direction
#'
#' Displays geographic variation in mean daily PM2.5
#' concentrations across wind directions.
#'
#' @param data A summary dataframe containing site_id,
#' county, wind_category, and mean_pm25 columns.
#'
#' @return A ggplot heatmap.
plot_site_wind <- function(data) {
  
  plot_data <- data %>%
    mutate(
      site_label = str_c(county, ", ", state, " (", site_id, ")")
    ) ## appends county name to site ID
  
  plot <- ggplot(plot_data, aes(x = wind_category,
                                y = site_label,
                                fill = mean_pm25)) +
    geom_tile(color = "white", linewidth = 0.8) +
    geom_text(aes(label = round(mean_pm25, 1))) +
    scale_x_discrete(
      limits = c("N", "NE", "E", "SE",
                 "S", "SW", "W", "NW")
    ) +
    scale_fill_gradient(
      low = "white",
      high = "steelblue"
    ) +
    labs(
      title = "Mean PM2.5 Concentration by Monitoring Site and Wind Direction",
      subtitle = "10 sites with the most wind observations; 
      minimum 30 observations per site-direction combination",
      x = "Wind Direction",
      y = "Monitoring Site",
      fill = "Mean PM2.5 (µg/m³)"
    ) +
    theme_minimal() +
    theme(panel.grid = element_blank()) # remove gridlines
  
  return(plot)
}