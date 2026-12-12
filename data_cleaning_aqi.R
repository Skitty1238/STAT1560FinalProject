library(tidyverse)

# Import and combine daily AQI datasets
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

aqi_raw <- load_aqi_data(
  folder = "data/raw_aqi",
  years = 2010:2020
)

# Standardize column names and data types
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

aqi_clean <- standardize_aqi_data(aqi_raw)

# Assign geographic regions to CBSAs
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

aqi_clean <- assign_regions(aqi_clean)

# Create additional AQI variables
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

aqi_clean <- add_aqi_variables(aqi_clean)

# Data preparation decisions:
# - Retain all CBSAs, including territories
# - Assign regions based on the first listed state
# - Retain extreme AQI values above 500
# - Do not impute missing daily observations
# - Define elevated AQI as AQI > 50

# Save cleaned AQI dataframe
write_csv(aqi_clean, "data/cleaned/aqi_clean.csv")
