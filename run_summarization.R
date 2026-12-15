library(tidyverse)

source("summarization.R")
source("visualization.R")

# Import cleaned AQI data
aqi_clean <- read_csv("data/cleaned/aqi_clean.csv") %>%
  mutate(
    cbsa_code = as.character(cbsa_code),
    num_sites = as.integer(num_sites)
  )

### Geographic and seasonal analysis

# National annual AQI summary
annual_summary <- summarize_aqi(aqi_clean, year)

# Visualize annual trends
annual_aqi_plot <- plot_annual_aqi(annual_summary)

annual_elevated_plot <- plot_annual_elevated(annual_summary)


# Regional and seasonal AQI summary
regional_seasonal_summary <- aqi_clean %>%
  filter(region != "Territory") %>% # exclude regional territories
  summarize_aqi(region, season)

regional_seasonal_plot <- plot_regional_seasonal(regional_seasonal_summary)

# Dominant pollutants on elevated AQI days (proportion across all pollutants)
pollutant_seasonal_summary <- aqi_clean %>%
  filter(aqi > 50) %>%
  group_by(season, pollutant) %>%
  summarise(num_days = n()) %>%
  ungroup() %>%
  group_by(season) %>%
  mutate(proportion = num_days / sum(num_days)) %>%
  ungroup()

seasonal_pollutant_plot <-
  plot_seasonal_pollutants(pollutant_seasonal_summary)

### Elevated AQI episode analysis

# Identify elevated AQI episodes
aqi_episodes <- identify_episodes(aqi_clean)

# National episode summary
episode_summary <- summarize_episodes(aqi_episodes)

episode_duration_plot <- plot_episode_duration(aqi_episodes)

# Regional and seasonal episode summary
regional_episode_summary <- aqi_episodes %>%
  filter(region != "Territory") %>%
  summarize_episodes(region, season)

# Normalize episode frequency by number of observed days
# (b/c different regions have diff number of CBSAs, so raw episode
# counts are misleading)
regional_episode_summary <- regional_episode_summary %>%
  left_join(
    regional_seasonal_summary %>% select(region, season, num_days),
    by = c("region", "season")
  ) %>% # add col for num of observation days for each region/season combo
  mutate(
    episodes_per_100_days = (num_episodes / num_days) * 100
  )

regional_episode_plot <- plot_episode_comparison(regional_episode_summary)

# Identify CBSAs with sufficient data coverage
cbsa_coverage <- summarize_aqi(aqi_clean, cbsa_code) %>%
  filter(num_days >= 3000) # 8 cumulative years of data

# Get the most recent name of each CBSA 
# (b/c can change over time, contains multiple counties/cities)
cbsa_names <- aqi_clean %>%
  arrange(desc(date)) %>%
  distinct(cbsa_code, .keep_all = TRUE) %>%
  select(cbsa_code, city)

# Summarize episode characteristics by CBSA
cbsa_episode_summary <- aqi_episodes %>%
  filter(cbsa_code %in% cbsa_coverage$cbsa_code) %>%
  summarize_episodes(cbsa_code) %>%
  left_join(cbsa_names, by = "cbsa_code") %>%
  arrange(desc(mean_duration)) %>%
  head(10) # get top 10 CBSAs w/ longest average elevated AQI episode duration

cbsa_episode_plot <- plot_cbsa_episodes(cbsa_episode_summary)

### AQI category transition analysis

# National AQI category transitions
aqi_transitions <- calculate_transitions(aqi_clean)

# Visualize national AQI transitions
aqi_transition_plot <- plot_aqi_transitions(aqi_transitions)

# Regional AQI category transitions
regional_transitions <- calculate_transitions(aqi_clean, region) %>%
  filter(region != "Territory") %>%
  complete( # adds rows for missing combinations of variables.
    nesting(region, from_category), # retains existing combos
    to_category = unique(aqi_clean$category), # retrieves all AQI categories
    fill = list(num_transitions = 0, probability = 0)
  ) # needed so denominator not 0!

# Visualize regional transitions
regional_transition_plot <- 
  plot_aqi_transitions(regional_transitions) +
  facet_wrap(~ region, ncol = 2) + # divide into subplots by region
  labs(title = "AQI Category Transition Probabilities by Region")

# Seasonal AQI category transitions
seasonal_transitions <- calculate_transitions(aqi_clean, season) %>%
  complete(
    nesting(season, from_category),
    to_category = unique(aqi_clean$category),
    fill = list(num_transitions = 0, probability = 0)
  ) %>%
  mutate(
    season = factor(season, levels = c(
      "Winter", "Spring", "Summer", "Fall"
    )) # specifying as factor to have an order
  )

# Visualize seasonal transitions
seasonal_transition_plot <-
  plot_aqi_transitions(seasonal_transitions) +
  facet_wrap(~ season, ncol = 2) +
  labs(title = "AQI Category Transition Probabilities by Season")

### Save summary tables

write_csv(annual_summary,
          "results/tables/annual_summary.csv")

write_csv(regional_seasonal_summary,
          "results/tables/regional_seasonal_summary.csv")

write_csv(pollutant_seasonal_summary,
          "results/tables/pollutant_seasonal_summary.csv")

write_csv(episode_summary,
          "results/tables/episode_summary.csv")

write_csv(regional_episode_summary,
          "results/tables/regional_episode_summary.csv")

write_csv(cbsa_episode_summary,
          "results/tables/cbsa_episode_summary.csv")

write_csv(aqi_transitions,
          "results/tables/aqi_transitions.csv")

write_csv(regional_transitions,
          "results/tables/regional_transitions.csv")

write_csv(seasonal_transitions,
          "results/tables/seasonal_transitions.csv")

### Save figures

ggsave("results/figures/annual_aqi.png",
       plot = annual_aqi_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/annual_elevated.png",
       plot = annual_elevated_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/regional_seasonal.png",
       plot = regional_seasonal_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/seasonal_pollutants.png",
       plot = seasonal_pollutant_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/episode_duration.png",
       plot = episode_duration_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/regional_episodes.png",
       plot = regional_episode_plot,
       width = 9, height = 10, dpi = 300)

ggsave("results/figures/cbsa_episodes.png",
       plot = cbsa_episode_plot,
       width = 11, height = 6, dpi = 300)

ggsave("results/figures/aqi_transitions.png",
       plot = aqi_transition_plot,
       width = 9, height = 7, dpi = 300)

ggsave("results/figures/regional_transitions.png",
       plot = regional_transition_plot,
       width = 14, height = 11, dpi = 300)

ggsave("results/figures/seasonal_transitions.png",
       plot = seasonal_transition_plot,
       width = 14, height = 11, dpi = 300)

### Wind and PM2.5 Analysis

# Import cleaned PM2.5 and wind data
pm25_wind_clean <- read_csv(
  "data/cleaned/california_pm25_wind.csv"
)

# Retain observations with wind measurements
# and categorize wind speeds
wind_data <- pm25_wind_clean %>%
  filter(!is.na(wind_speed), !is.na(wind_category)) %>%
  mutate(
    wind_speed_range = case_when(
      wind_speed < 1 ~ "0-1 m/s",
      wind_speed < 2 ~ "1-2 m/s",
      wind_speed < 3 ~ "2-3 m/s",
      TRUE ~ "3+ m/s"
    )
  )

# Summarize PM2.5 concentrations by wind direction
wind_direction_summary <- wind_data %>%
  summarize_wind_impact(wind_category)

# Summarize PM2.5 concentrations by wind speed
wind_speed_summary <- wind_data %>%
  summarize_wind_impact(wind_speed_range)

# Compare wind speed and PM2.5 concentrations across seasons
seasonal_wind_summary <- wind_data %>%
  summarize_wind_impact(season, wind_speed_range)

# Identify the 10 monitoring sites with the most wind observations
top_sites <- wind_data %>%
  count(site_id) %>% # creates column n
  arrange(desc(n)) %>% # sort in descending order by total # obs
  head(10)

# Get county names for monitoring sites
site_names <- wind_data %>% distinct(site_id, county, state)

# Compare PM2.5 concentrations across monitoring sites
# and wind directions, only keeping combinations with
# at least 30 observations
site_wind_summary <- wind_data %>%
  filter(site_id %in% top_sites$site_id) %>%
  summarize_wind_impact(site_id, wind_category) %>%
  filter(num_days >= 30) %>%
  left_join(site_names, by = "site_id")

# Generate wind and PM2.5 visualizations
wind_direction_plot <- plot_wind_direction(wind_direction_summary)

wind_speed_plot <- plot_wind_speed(wind_speed_summary)

seasonal_wind_plot <- plot_seasonal_wind(seasonal_wind_summary)

site_wind_plot <- plot_site_wind(site_wind_summary)

# Summary tables
write_csv(wind_direction_summary,
          "results/tables/wind_direction_summary.csv")

write_csv(wind_speed_summary,
          "results/tables/wind_speed_summary.csv")

write_csv(seasonal_wind_summary,
          "results/tables/seasonal_wind_summary.csv")

write_csv(site_wind_summary,
          "results/tables/site_wind_summary.csv")

# Visualizations
ggsave("results/figures/wind_direction.png",
       plot = wind_direction_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/wind_speed.png",
       plot = wind_speed_plot,
       width = 8, height = 5, dpi = 300)

ggsave("results/figures/seasonal_wind.png",
       plot = seasonal_wind_plot,
       width = 9, height = 6, dpi = 300)

ggsave("results/figures/site_wind.png",
       plot = site_wind_plot,
       width = 12, height = 7, dpi = 300)