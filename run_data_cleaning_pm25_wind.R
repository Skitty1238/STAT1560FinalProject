library(tidyverse)
library(lubridate)

source("data_cleaning_pm25_wind.R")

# Import PM2.5 observations from 2010 through 2020
pm25_raw <- load_epa_data(
  folder = "data/raw_pm25",
  years = 2010:2020
)

# Import wind observations from 2010 through 2020
wind_raw <- load_epa_data(
  folder = "data/raw_wind",
  years = 2010:2020
)

# Check dimensions of imported datasets
dim(pm25_raw)
dim(wind_raw)

# Verify measurement units
unique(pm25_raw$`Units of Measure`)
unique(wind_raw$`Units of Measure`)

# Identify exceptional event classifications
unique(pm25_raw$`Event Type`)

# Standardize both datasets
pm25_clean <- standardize_epa_data(pm25_raw)
wind_clean <- standardize_epa_data(wind_raw)

# Inspect standardized datasets
head(pm25_clean)
head(wind_clean)

# Examine missing values
colSums(is.na(pm25_clean))
colSums(is.na(wind_clean))

# Identify PM2.5 sampling durations
unique(pm25_clean$duration)

# Verify wind parameter codes
unique(wind_clean$parameter)

# Filter PM2.5 observations nationally, including
# non-metropolitan monitoring sites
pm25_filtered <- filter_pm25_data(
  pm25_clean,
  require_city = FALSE
)

# Check filtered observations
dim(pm25_filtered)
summary(pm25_filtered$value)

# Filter wind observations nationally, including
# non-metropolitan monitoring sites
wind_filtered <- filter_wind_data(
  wind_clean,
  require_city = FALSE
)

# Retain wind speed observations and convert knots to meters per second
wind_speed <- wind_filtered %>%
  filter(parameter == 61103) %>%
  mutate(value = value * 0.514444)

# Retain wind direction observations
wind_direction <- wind_filtered %>%
  filter(parameter == 61104)

# Examine unusually high wind speed observations
wind_speed %>%
  filter(value > 30) %>%
  arrange(desc(value)) %>%
  head(20)

# Count observations above the provisional cutoff
sum(wind_speed$value > 100)

# Remove potentially erroneous extreme wind speeds
wind_speed <- wind_speed %>%
  filter(value <= 100)

# Verify filtered distributions
summary(wind_speed$value)
summary(wind_direction$value)

# Create site-level PM2.5 dataset
pm25_site_daily <- aggregate_pm25_sites(
  pm25_filtered
)

# Inspect site-level PM2.5 data
head(pm25_site_daily)
dim(pm25_site_daily)

# Check for duplicate site-date combinations
sum(duplicated(pm25_site_daily[c("site", "date")]))

# Examine PM2.5 distribution
summary(pm25_site_daily$pm25)

# Create site-level wind dataset
wind_site_daily <- aggregate_wind_sites(
  wind_speed,
  wind_direction
)

# Inspect site-level wind observations
head(wind_site_daily)
dim(wind_site_daily)

# Check for duplicate site-date combinations
sum(duplicated(wind_site_daily[c("site", "date")]))

# Examine wind distributions
summary(wind_site_daily$wind_speed)
summary(wind_site_daily$wind_direction)

# Check missing values
colSums(is.na(wind_site_daily))

# Create metropolitan PM2.5 dataset
pm25_daily <- aggregate_pm25(pm25_site_daily)

# Compare dataset dimensions
dim(pm25_clean)
dim(pm25_filtered)
dim(pm25_site_daily)
dim(pm25_daily)

# Inspect metropolitan PM2.5 observations
head(pm25_daily)

# Count distinct metropolitan areas
n_distinct(pm25_daily$city)

# Check for duplicate city-date combinations
sum(duplicated(pm25_daily[c("city", "date")]))

# Examine PM2.5 concentration distribution
summary(pm25_daily$pm25)

# Create metropolitan wind dataset
wind_daily <- aggregate_wind(wind_site_daily)

# Compare dataset dimensions
dim(wind_clean)
dim(wind_filtered)
dim(wind_site_daily)
dim(wind_daily)

# Inspect metropolitan wind observations
head(wind_daily)

# Count distinct metropolitan areas
n_distinct(wind_daily$city)

# Check for duplicate city-date combinations
sum(duplicated(wind_daily[c("city", "date")]))

# Examine wind speed and direction distributions
summary(wind_daily$wind_speed)
summary(wind_daily$wind_direction)

# Check for missing values
colSums(is.na(wind_daily))

# Match site-level PM2.5 and wind observations
pm25_wind_sites <- combine_site_data(
  pm25_site_daily,
  wind_site_daily
)

# Inspect combined dataset
head(pm25_wind_sites)
dim(pm25_wind_sites)

# Examine missing values
colSums(is.na(pm25_wind_sites))

# Check for duplicate site-date observations
sum(duplicated(pm25_wind_sites[c("site", "date")]))

# Count matched observations nationally
sum(!is.na(pm25_wind_sites$wind_speed))

# Calculate matched monitoring site and date coverage by state
state_coverage <- pm25_wind_sites %>%
  group_by(state_code) %>%
  summarise(
    total_sites = n_distinct(site),
    total_observations = n(),
    matched_sites = n_distinct(
      site[!is.na(wind_speed)]
    ),
    matched_observations = sum(
      !is.na(wind_speed)
    ),
    matched_proportion = mean(
      !is.na(wind_speed)
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(matched_observations))

# Examine the 15 states with the most matched observations
head(state_coverage, 15)

# Select California monitoring site observations
california_data <- pm25_wind_sites %>%
  filter(state_code == "06")

# Examine statewide data coverage
dim(california_data)
n_distinct(california_data$site)

# Count matched PM2.5 and wind observations
sum(!is.na(california_data$wind_speed))

# Examine annual coverage
california_data %>%
  group_by(year) %>%
  summarise(
    total_observations = n(),
    matched_observations = sum(!is.na(wind_speed)),
    matched_sites = n_distinct(site[!is.na(wind_speed)]),
    matched_proportion = mean(!is.na(wind_speed)),
    .groups = "drop"
  )

# Add geographic information to California dataset
california_data <- add_geographic_metadata(
  california_data,
  folder = "data/raw_pm25"
)

# Inspect geographic variables
california_data %>%
  select(site, state, county, latitude, longitude) %>%
  head()

# Check missing geographic information
colSums(is.na(california_data))

# Check for duplicate site-date combinations
sum(duplicated(california_data[c("site", "date")]))

# Create regional analytical variables
california_data <- add_regional_variables(california_data)

# Identify observations with consecutive PM2.5 measurements
prediction_coverage <- california_data %>%
  group_by(site) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    has_previous_day = as.integer(date - lag(date)) == 1,
    has_next_day = as.integer(lead(date) - date) == 1
  ) %>%
  ungroup() %>%
  filter(
    has_previous_day,
    has_next_day,
    !is.na(wind_speed)
  ) %>%
  group_by(year) %>%
  summarise(
    usable_observations = n(),
    usable_sites = n_distinct(site),
    .groups = "drop"
  )

print(prediction_coverage)

# Standardize site identifier to match the project design
regional_data <- california_data %>%
  rename(site_id = site)

# Create output directory if necessary
dir.create(
  "data/cleaned",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save cleaned California PM2.5 and wind dataset
write_csv(
  regional_data,
  "data/cleaned/california_pm25_wind.csv"
)