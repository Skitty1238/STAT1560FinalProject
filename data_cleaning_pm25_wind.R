library(tidyverse)
library(lubridate)

#' Load annual EPA daily datasets
#'
#' @description Imports annual CSV files, preserves monitoring site codes,
#'   retains relevant columns, and combines records for the selected years.
#'
#' @param folder Character string specifying the raw data directory.
#' @param years Numeric vector of years to retain.
#' @return A data frame of combined EPA daily observations.
load_epa_data <- function(folder, years) {
  # Identify CSV files in the specified folder
  files <- list.files(folder, full.names = TRUE)
  files <- files[endsWith(files, ".csv")]
  
  # Import each file and retain relevant columns
  data_list <- lapply(files, function(file) {
    read_csv(
      file,
      show_col_types = FALSE,
      col_types = cols(
        `State Code` = col_character(),
        `County Code` = col_character(),
        `Site Num` = col_character()
      )
    ) %>%
      select(
        `CBSA Name`,
        `Date Local`,
        `State Code`,
        `County Code`,
        `Site Num`,
        POC,
        `Parameter Code`,
        `Sample Duration`,
        `Event Type`,
        `Observation Percent`,
        `Arithmetic Mean`,
        `Units of Measure`
      )
  })
  
  # Combine annual datasets and filter by year
  data <- bind_rows(data_list) %>%
    filter(year(`Date Local`) %in% years)
  return(data)
}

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

#' Standardize EPA daily datasets
#'
#' @description Renames variables, standardizes types, and constructs a unique
#'   monitoring site identifier from padded state, county, and site codes.
#'
#' @param data A data frame of raw EPA daily observations.
#' @return A data frame of standardized observations sorted by city, date, and site.
standardize_epa_data <- function(data) {
  data <- data %>%
    # Rename variables
    rename(
      city = `CBSA Name`,
      date = `Date Local`,
      state_code = `State Code`,
      county_code = `County Code`,
      site_num = `Site Num`,
      parameter = `Parameter Code`,
      duration = `Sample Duration`,
      event = `Event Type`,
      completeness = `Observation Percent`,
      value = `Arithmetic Mean`,
      units = `Units of Measure`
    ) %>%
    # Standardize data types and identifier lengths
    mutate(
      date = as.Date(date),
      state_code = str_pad(
        as.character(state_code), 2, pad = "0"
      ),
      county_code = str_pad(
        as.character(county_code), 3, pad = "0"
      ),
      site_num = str_pad(
        as.character(site_num), 4, pad = "0"
      ),
      POC = as.integer(POC),
      parameter = as.integer(parameter),
      completeness = as.numeric(completeness),
      value = as.numeric(value)
    ) %>%
    # Remove observations without valid site identifiers
    filter(
      !is.na(state_code),
      !is.na(county_code),
      !is.na(site_num)
    ) %>%
    # Create a unique monitoring site identifier
    mutate(
      site = paste(
        state_code,
        county_code,
        site_num,
        sep = "-"
      )
    ) %>%
    # Remove component codes and sort observations
    select(-state_code, -county_code, -site_num) %>%
    arrange(city, date, site)
  return(data)
}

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

#' Filter daily PM2.5 observations
#'
#' @description Retains 24-hour PM2.5 measurements with at least 75 percent
#'   completeness, includes exceptional events, and removes duplicate records.
#'
#' @param data A standardized EPA PM2.5 data frame.
#' @param require_city Logical value indicating whether a metropolitan area
#'   assignment is required (default TRUE).
#' @return A data frame of filtered PM2.5 observations.
filter_pm25_data <- function(data, require_city = TRUE) {
  data <- data %>%
    # Remove missing observations
    filter(
      !require_city | (!is.na(city) & city != ""),
      !is.na(date),
      !is.na(value)
    ) %>%
    # Retain valid daily concentration measurements
    filter(
      parameter == 88101,
      duration %in% c("24 HOUR", "24-HR BLK AVG"),
      event %in% c("None", "Included"),
      completeness >= 75
    ) %>%
    # Retain relevant variables and remove duplicates
    select(city, date, site, POC, value) %>%
    distinct()
  return(data)
}

# Filter PM2.5 observations nationally, including
# non-metropolitan monitoring sites
pm25_filtered <- filter_pm25_data(
  pm25_clean,
  require_city = FALSE
)

# Check filtered observations
dim(pm25_filtered)
summary(pm25_filtered$value)

#' Filter daily wind observations
#'
#' @description Retains resultant wind speed and direction measurements with
#'   at least 75 percent completeness, checks units and valid ranges, and
#'   removes duplicate records.
#'
#' @param data A standardized EPA wind data frame.
#' @param require_city Logical value indicating whether a metropolitan area
#'   assignment is required (default TRUE).
#' @return A data frame of filtered wind speed and direction observations.
filter_wind_data <- function(data, require_city = TRUE) {
  data <- data %>%
    # Remove missing observations
    filter(
      !require_city | (!is.na(city) & city != ""),
      !is.na(date),
      !is.na(value)
    ) %>%
    # Retain resultant wind measurements
    filter(
      parameter %in% c(61103, 61104),
      completeness >= 75,
      event %in% c("None", "Included")
    ) %>%
    # Remove invalid wind measurements
    filter(
      (parameter == 61103 &
         value >= 0 &
         units == "Knots") |
        (parameter == 61104 &
           value >= 0 &
           value <= 360 &
           units == "Degrees Compass")
    ) %>%
    # Remove duplicate records
    select(city, date, site, POC, parameter, value) %>%
    distinct()
  return(data)
}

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

#' Aggregate daily PM2.5 observations by monitoring site
#'
#' @description Calculates the mean daily concentration and counts distinct
#'   reporting instruments at each monitoring site.
#'
#' @param data A filtered EPA PM2.5 data frame.
#' @return A data frame with one row per site and date, containing daily
#'   PM2.5 concentrations and instrument counts.
aggregate_pm25_sites <- function(data) {
  data <- data %>%
    # Calculate daily concentration at each monitoring site
    group_by(site, date) %>%
    summarise(
      city = first(city),
      pm25 = mean(value),
      num_instruments = n_distinct(POC),
      .groups = "drop"
    ) %>%
    arrange(site, date)
  return(data)
}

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

#' Aggregate daily wind observations by monitoring site
#'
#' @description Averages wind speed and circular direction measurements,
#'   matches them by site and date, and calculates wind movement components.
#'
#' @param speed A data frame of filtered wind speed observations in meters per second.
#' @param direction A data frame of filtered wind direction observations in degrees.
#' @return A data frame with one row per matched site and date, containing
#'   speed, directional components, net speed, and estimated wind direction.
aggregate_wind_sites <- function(speed, direction) {
  # Calculate average wind speed at each site
  speed_site <- speed %>%
    group_by(site, date) %>%
    summarise(
      city = first(city),
      wind_speed = mean(value),
      .groups = "drop"
    )
  
  # Calculate directional components at each site
  direction_site <- direction %>%
    group_by(site, date) %>%
    summarise(
      north = mean(cos(value * pi / 180)),
      east = mean(sin(value * pi / 180)),
      .groups = "drop"
    )
  
  # Combine speed and direction by site and date
  data <- inner_join(
    speed_site,
    direction_site,
    by = c("site", "date")
  ) %>%
    # Calculate directional components of wind movement
    mutate(
      wind_north = -wind_speed * north,
      wind_east = -wind_speed * east,
      net_speed = sqrt(
        wind_north^2 + wind_east^2
      ),
      wind_direction = ifelse(
        net_speed < 0.000001,
        NA_real_,
        (atan2(-wind_east, -wind_north) * 180 / pi) %% 360
      )
    ) %>%
    select(-north, -east) %>%
    arrange(site, date)
  return(data)
}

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

#' Aggregate PM2.5 observations by metropolitan area
#'
#' @description Calculates daily metropolitan PM2.5 concentrations by
#'   weighting reporting monitoring sites equally.
#'
#' @param data A data frame of daily site-level PM2.5 concentrations.
#' @return A data frame with one row per metropolitan area and date,
#'   containing mean PM2.5 and the number of reporting sites.
aggregate_pm25 <- function(data) {
  data <- data %>%
    # Retain metropolitan observations
    filter(!is.na(city), city != "") %>%
    # Calculate average concentration across sites
    group_by(city, date) %>%
    summarise(
      pm25 = mean(pm25),
      num_pm25_sites = n(),
      .groups = "drop"
    ) %>%
    arrange(city, date)
  return(data)
}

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

#' Aggregate wind observations by metropolitan area
#'
#' @description Calculates daily metropolitan wind speed and vector
#'   components, then estimates the net speed and wind direction.
#'
#' @param data A data frame of daily site-level wind measurements.
#' @return A data frame with one row per metropolitan area and date,
#'   containing wind measurements and reporting site counts.
aggregate_wind <- function(data) {
  data <- data %>%
    # Retain metropolitan observations
    filter(!is.na(city), city != "") %>%
    # Calculate metropolitan wind averages
    group_by(city, date) %>%
    summarise(
      wind_speed = mean(wind_speed),
      wind_north = mean(wind_north),
      wind_east = mean(wind_east),
      num_wind_sites = n(),
      .groups = "drop"
    ) %>%
    # Calculate resultant wind speed and direction
    mutate(
      net_speed = sqrt(
        wind_north^2 + wind_east^2
      ),
      wind_direction = ifelse(
        net_speed < 0.000001,
        NA_real_,
        (atan2(-wind_east, -wind_north) * 180 / pi) %% 360
      )
    ) %>%
    arrange(city, date)
  return(data)
}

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

#' Combine site-level PM2.5 and wind observations
#'
#' @description Matches PM2.5 and wind measurements by monitoring site and
#'   date while retaining unmatched PM2.5 observations. Adds state codes,
#'   matched wind site identifiers, and observation years.
#'
#' @param pm25 A data frame of daily site-level PM2.5 concentrations.
#' @param wind A data frame of daily site-level wind measurements.
#' @return A combined site-day data frame with PM2.5 and wind measurements.
combine_site_data <- function(pm25, wind) {
  data <- left_join(
    pm25,
    wind %>% select(-city),
    by = c("site", "date")
  ) %>%
    # Extract state code and identify matched wind sites
    mutate(
      state_code = substr(site, 1, 2),
      wind_site_id = ifelse(
        !is.na(wind_speed),
        site,
        NA_character_
      ),
      year = year(date)
    ) %>%
    arrange(site, date)
  return(data)
}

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

#' Add geographic metadata to California monitoring sites
#'
#' @description Imports coordinates and geographic information from annual
#'   EPA PM2.5 files, checks site-date uniqueness, and joins the metadata
#'   to the California pollution dataset.
#'
#' @param data A combined California PM2.5 and wind data frame.
#' @param folder Character string specifying the raw PM2.5 data directory.
#' @return A data frame with state, county, latitude, and longitude for
#'   each matched site-date observation.
add_geographic_metadata <- function(data, folder) {
  # Identify annual PM2.5 CSV files
  files <- list.files(folder, full.names = TRUE)
  files <- files[endsWith(files, ".csv")]
  
  # Extract geographic information from each file
  metadata_list <- lapply(files, function(file) {
    read_csv(
      file,
      show_col_types = FALSE,
      col_types = cols(
        `State Code` = col_character(),
        `County Code` = col_character(),
        `Site Num` = col_character(),
        `Date Local` = col_date()
      ),
      col_select = c(
        `State Code`,
        `County Code`,
        `Site Num`,
        `Date Local`,
        `State Name`,
        `County Name`,
        Latitude,
        Longitude
      )
    ) %>%
      # Retain California monitoring sites
      filter(`State Code` == "06") %>%
      # Construct unique monitoring site identifiers
      mutate(
        site = paste(
          `State Code`,
          `County Code`,
          `Site Num`,
          sep = "-"
        )
      ) %>%
      # Standardize geographic variables
      select(
        site,
        date = `Date Local`,
        state = `State Name`,
        county = `County Name`,
        latitude = Latitude,
        longitude = Longitude
      ) %>%
      distinct()
  })
  
  # Combine annual geographic metadata
  metadata <- bind_rows(metadata_list) %>%
    distinct()
  
  # Verify that each site-date combination is unique
  stopifnot(
    !anyDuplicated(metadata[c("site", "date")])
  )
  
  # Join geographic metadata to California observations
  data <- left_join(
    data,
    metadata,
    by = c("site", "date")
  )
  return(data)
}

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

#' Create regional analytical variables
#'
#' @description Derives year and season, classifies wind origin into eight
#'   compass categories, and flags concentrations above 35 micrograms per
#'   cubic meter.
#'
#' @param data A site-level PM2.5 and wind data frame.
#' @return A data frame with temporal variables, wind categories, and
#'   elevated PM2.5 indicators.
add_regional_variables <- function(data) {
  data <- data %>%
    mutate(
      # Create temporal variables
      year = year(date),
      month = month(date),
      season = case_when(
        month %in% c(12, 1, 2) ~ "Winter",
        month %in% c(3, 4, 5) ~ "Spring",
        month %in% c(6, 7, 8) ~ "Summer",
        month %in% c(9, 10, 11) ~ "Fall"
      ),
      # Classify wind direction into eight compass categories
      wind_category = case_when(
        is.na(wind_direction) ~ NA_character_,
        wind_direction >= 337.5 |
          wind_direction < 22.5 ~ "N",
        wind_direction < 67.5 ~ "NE",
        wind_direction < 112.5 ~ "E",
        wind_direction < 157.5 ~ "SE",
        wind_direction < 202.5 ~ "S",
        wind_direction < 247.5 ~ "SW",
        wind_direction < 292.5 ~ "W",
        TRUE ~ "NW"
      ),
      # Identify elevated PM2.5 concentrations
      elevated_pm25 = pm25 > 35
    ) %>%
    select(-month) %>%
    arrange(site, date)
  return(data)
}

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