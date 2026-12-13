library(tidyverse)
source("data_cleaning_aqi.R")

aqi_clean <- 
  load_aqi_data(
    folder = "data/raw_aqi",
    years = 2010:2020) %>%
  standardize_aqi_data() %>%
  assign_regions() %>%
  add_aqi_variables()

# Save cleaned AQI dataframe
write_csv(aqi_clean, "data/cleaned/aqi_clean.csv")