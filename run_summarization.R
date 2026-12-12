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
  filter(num_days >= 3000)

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