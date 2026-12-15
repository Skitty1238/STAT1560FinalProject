library(tidyverse)

#' Load daily AQI datasets
#'
#' Imports and combines daily AQI CSV files from a specified
#' folder and filters observations to the selected years.
#'
#' @param folder A character string specifying the folder
#' containing the raw AQI CSV files.
#' @param years A numeric vector of years to retain.
#'
#' @return A combined dataframe of daily AQI observations
#' for the selected years.
load_aqi_data <- function(folder, years) {
  
  # Get CSV file paths
  files <- list.files(folder, full.names = TRUE)
  files <- files[endsWith(files, ".csv")]
  
  # Import and combine datasets
  data_list <- lapply(files, read_csv)
  aqi_data <- bind_rows(data_list)
  
  # Filter to selected years
  aqi_data <- aqi_data %>%
    filter(lubridate::year(Date) %in% years)
  
  return(aqi_data)
}

#' Standardize daily AQI data
#'
#' Standardizes column names and selected data types and
#' sorts observations by CBSA code and date.
#'
#' @param data A raw AQI dataframe containing the original
#' EPA column names.
#'
#' @return An AQI dataframe with standardized column names
#' and data types, sorted by CBSA code and date.
standardize_aqi_data <- function(data) {
  data <- data %>%
    rename(
      city = CBSA,
      cbsa_code = "CBSA Code",
      date = Date,
      aqi = AQI,
      category = Category,
      pollutant = "Defining Parameter",
      defining_site = "Defining Site",
      num_sites = "Number of Sites Reporting"
    ) %>%
    
    # standardizing types
    mutate(
      cbsa_code = as.character(cbsa_code),
      num_sites = as.integer(num_sites)
    ) %>%
    arrange(cbsa_code, date)
  
  return(data)
}

#' Assign geographic regions to CBSAs
#'
#' Extracts the first listed state abbreviation from each
#' CBSA name and assigns its corresponding U.S. Census region.
#' U.S. territories are classified separately.
#'
#' @param data A standardized AQI dataframe containing
#' a city column with CBSA names and state abbreviations.
#'
#' @return An AQI dataframe with additional state and
#' region columns.
assign_regions <- function(data) {
  
  # State abbreviations for each region
  northeast <- c("CT", "ME", "MA", "NH", "RI",
                 "VT", "NJ", "NY", "PA")
  
  midwest <- c("IL", "IN", "MI", "OH", "WI", "IA",
               "KS", "MN", "MO", "NE", "ND", "SD")
  
  south <- c("DE", "DC", "FL", "GA", "MD", "NC",
             "SC", "VA", "WV", "AL", "KY", "MS",
             "TN", "AR", "LA", "OK", "TX")
  
  west <- c("AZ", "CO", "ID", "MT", "NV", "NM",
            "UT", "WY", "AK", "CA", "HI", "OR", "WA")
  
  territories <- c("PR", "VI", "GU", "AS", "MP")
  
  data <- data %>%
    
    # Separate city name and state abbreviations
    separate(
      city,
      into = c("city_name", "states"),
      sep = ", ",
      remove = FALSE
    ) %>%
    
    # Extract first state abbreviation and assign region
    mutate(
      state = substr(states, 1, 2),
      region = case_when(
        state %in% northeast ~ "Northeast",
        state %in% midwest ~ "Midwest",
        state %in% south ~ "South",
        state %in% west ~ "West",
        state %in% territories ~ "Territory",
        TRUE ~ "Unknown"
      )
    ) %>%
    
    # Remove temporary columns
    select(-city_name, -states)
  
  return(data)
}

#' Create additional AQI variables
#'
#' Extracts the year and season from each observation's date
#' and identifies elevated AQI days using a threshold of 50.
#'
#' @param data An AQI dataframe containing date and aqi columns.
#'
#' @return An AQI dataframe with additional year, season,
#' and elevated columns.
add_aqi_variables <- function(data) {
  
  data <- data %>%
    mutate(
      year = lubridate::year(date),
      month = lubridate::month(date),
      
      season = case_when(
        month %in% c(12, 1, 2) ~ "Winter",
        month %in% c(3, 4, 5) ~ "Spring",
        month %in% c(6, 7, 8) ~ "Summer",
        month %in% c(9, 10, 11) ~ "Fall"
      ),
      
      elevated = aqi > 50
    ) %>%
    select(-month)
  
  return(data)
}

# Data preparation decisions:
# - Retain all CBSAs, including territories
# - Assign regions based on the first listed state
# - Retain extreme AQI values above 500
# - Do not impute missing daily observations
# - Define elevated AQI as AQI > 50
# - Assign four U.S. Census regions (classify territories separately)
# - Assign regions using the first listed state
# - Categorize months into four seasons
