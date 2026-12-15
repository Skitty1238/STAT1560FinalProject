# PM2.5 and wind cleaning function definitions
# Load tidyverse and lubridate before calling these functions.

#' Load annual EPA daily datasets
#'
#' @description Imports annual CSV files, preserves monitoring site codes,
#'   retains relevant columns, and combines records for the selected years.
#'
#' @param folder Character string specifying the raw data directory.
#' @param years Numeric vector of years to retain.
#' @return A data frame with the 12 selected EPA columns: CBSA Name, Date Local,
#'   State Code, County Code, Site Num, POC, Parameter Code, Sample Duration,
#'   Event Type, Observation Percent, Arithmetic Mean, and Units of Measure.
#'
#' @examples
#' \dontrun{
#' load_epa_data("data/raw_pm25", 2010:2011)
#' }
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

#' Standardize EPA daily datasets
#'
#' @description Renames variables, standardizes types, and constructs a unique
#'   monitoring site identifier from padded state, county, and site codes.
#'
#' @param data A data frame of raw EPA daily observations.
#' @return A data frame with city, date, POC, parameter, duration, event,
#'   completeness, value, units, and site columns, sorted by city, date, and site.
#'
#' @examples
#' raw <- tibble(
#'   `CBSA Name` = "Example, CA",
#'   `Date Local` = "2019-01-01",
#'   `State Code` = "6",
#'   `County Code` = "1",
#'   `Site Num` = "2",
#'   POC = 1,
#'   `Parameter Code` = 88101,
#'   `Sample Duration` = "24 HOUR",
#'   `Event Type` = "None",
#'   `Observation Percent` = 100,
#'   `Arithmetic Mean` = 12,
#'   `Units of Measure` = "Micrograms/cubic meter (LC)"
#' )
#' standardize_epa_data(raw)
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

#' Filter daily PM2.5 observations
#'
#' @description Retains 24-hour PM2.5 measurements with at least 75 percent
#'   completeness, includes exceptional events, and removes duplicate records.
#'
#' @param data A standardized EPA PM2.5 data frame.
#' @param require_city Logical value indicating whether a metropolitan area
#'   assignment is required (default TRUE).
#' @return A data frame with city, date, site, POC, and value columns.
#'
#' @examples
#' sample <- tibble(
#'   city = "Example, CA", date = as.Date("2019-01-01"),
#'   site = "06-001-0002", POC = 1L, parameter = 88101L,
#'   duration = "24 HOUR", event = "None",
#'   completeness = c(100, 50), value = c(12, 20)
#' )
#' filter_pm25_data(sample)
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

#' Filter daily wind observations
#'
#' @description Retains resultant wind speed and direction measurements with
#'   at least 75 percent completeness, checks units and valid ranges, and
#'   removes duplicate records.
#'
#' @param data A standardized EPA wind data frame.
#' @param require_city Logical value indicating whether a metropolitan area
#'   assignment is required (default TRUE).
#' @return A data frame with city, date, site, POC, parameter, and value columns.
#'
#' @examples
#' sample <- tibble(
#'   city = "Example, CA", date = as.Date("2019-01-01"),
#'   site = "06-001-0002", POC = 1L,
#'   parameter = c(61103L, 61104L), event = "None",
#'   completeness = 100, value = c(10, 90),
#'   units = c("Knots", "Degrees Compass")
#' )
#' filter_wind_data(sample)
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

#' Aggregate daily PM2.5 observations by monitoring site
#'
#' @description Calculates the mean daily concentration and counts distinct
#'   reporting instruments at each monitoring site.
#'
#' @param data A filtered EPA PM2.5 data frame.
#' @return A data frame with one row per site and date, containing site, date,
#'   city, pm25, and num_instruments.
#'
#' @examples
#' sample <- tibble(
#'   city = "Example, CA", date = as.Date("2019-01-01"),
#'   site = "06-001-0002", POC = c(1L, 2L), value = c(10, 20)
#' )
#' aggregate_pm25_sites(sample)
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

#' Aggregate daily wind observations by monitoring site
#'
#' @description Averages wind speed and circular direction measurements,
#'   matches them by site and date, and calculates wind movement components.
#'
#' @param speed A data frame of filtered wind speed observations in meters per second.
#' @param direction A data frame of filtered wind direction observations in degrees.
#' @return A data frame with one row per matched site and date, containing site,
#'   date, city, wind_speed, wind_north, wind_east, net_speed, and wind_direction.
#'
#' @examples
#' speed <- tibble(
#'   site = "06-001-0002", date = as.Date("2019-01-01"),
#'   city = "Example, CA", value = 2
#' )
#' direction <- tibble(
#'   site = "06-001-0002", date = as.Date("2019-01-01"),
#'   value = c(350, 10)
#' )
#' aggregate_wind_sites(speed, direction)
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

#' Aggregate PM2.5 observations by metropolitan area
#'
#' @description Calculates daily metropolitan PM2.5 concentrations by
#'   weighting reporting monitoring sites equally.
#'
#' @param data A data frame of daily site-level PM2.5 concentrations.
#' @return A data frame with one row per city and date, containing city, date,
#'   pm25, and num_pm25_sites.
#'
#' @examples
#' sample <- tibble(
#'   city = "Example, CA", date = as.Date("2019-01-01"),
#'   site = c("06-001-0002", "06-001-0003"), pm25 = c(10, 20)
#' )
#' aggregate_pm25(sample)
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

#' Aggregate wind observations by metropolitan area
#'
#' @description Calculates daily metropolitan wind speed and vector
#'   components, then estimates the net speed and wind direction.
#'
#' @param data A data frame of daily site-level wind measurements.
#' @return A data frame with one row per city and date, containing city, date,
#'   wind_speed, wind_north, wind_east, num_wind_sites, net_speed, and wind_direction.
#'
#' @examples
#' sample <- tibble(
#'   city = "Example, CA", date = as.Date("2019-01-01"),
#'   site = c("06-001-0002", "06-001-0003"),
#'   wind_speed = c(2, 4),
#'   wind_north = c(-2, -4), wind_east = 0
#' )
#' aggregate_wind(sample)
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

#' Combine site-level PM2.5 and wind observations
#'
#' @description Matches PM2.5 and wind measurements by monitoring site and
#'   date while retaining unmatched PM2.5 observations. Adds state codes,
#'   matched wind site identifiers, and observation years.
#'
#' @param pm25 A data frame of daily site-level PM2.5 concentrations.
#' @param wind A data frame of daily site-level wind measurements.
#' @return A site-day data frame retaining PM2.5 columns and matched wind columns
#'   (excluding the duplicate city field), with state_code, wind_site_id, and year.
#'
#' @examples
#' pm25 <- tibble(
#'   site = c("06-001-0002", "06-001-0003"),
#'   date = as.Date("2019-01-01"), city = "Example, CA",
#'   pm25 = c(10, 20)
#' )
#' wind <- tibble(
#'   site = "06-001-0002", date = as.Date("2019-01-01"),
#'   city = "Example, CA", wind_speed = 2
#' )
#' combine_site_data(pm25, wind)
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

#' Add geographic metadata to California monitoring sites
#'
#' @description Imports coordinates and geographic information from annual
#'   EPA PM2.5 files, checks site-date uniqueness, and joins the metadata
#'   to the California pollution dataset.
#'
#' @param data A combined California PM2.5 and wind data frame.
#' @param folder Character string specifying the raw PM2.5 data directory.
#' @return A data frame retaining the input columns and appending state, county,
#'   latitude, and longitude, where matching metadata exists.
#'
#' @examples
#' \dontrun{
#' sample <- tibble(
#'   site = "06-001-0002", date = as.Date("2019-01-01")
#' )
#' add_geographic_metadata(sample, "data/raw_pm25")
#' }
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

#' Create regional analytical variables
#'
#' @description Derives year and season, classifies wind origin into eight
#'   compass categories, and flags concentrations above 35 micrograms per
#'   cubic meter.
#'
#' @param data A site-level PM2.5 and wind data frame.
#' @return A data frame retaining the input columns (except any month column),
#'   with year, season, wind_category, and elevated_pm25.
#'
#' @examples
#' sample <- tibble(
#'   site = c("06-001-0002", "06-001-0003"),
#'   date = as.Date(c("2019-01-01", "2019-07-01")),
#'   wind_direction = c(350, 90), pm25 = c(12, 40)
#' )
#' add_regional_variables(sample)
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
