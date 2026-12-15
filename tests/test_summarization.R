library(testthat)
library(tidyverse)

source("../data_cleaning_aqi.R")
source("../summarization.R")
source("../visualization.R")

test_that("Elevated AQI episodes are correctly identified", {
  data <- tibble(
    cbsa_code = c(rep("A", 6), rep("B", 2)),
    city = c(rep("City A", 6), rep("City B", 2)),
    date = as.Date(c(
      "2020-01-01", "2020-01-02", "2020-01-03",
      "2020-01-05", "2020-01-06", "2020-01-07",
      "2020-01-08", "2020-01-09"
    )),
    aqi = c(50, 60, 80, 90, 40, 70, 95, 100),
    region = "West",
    season = "Winter",
    year = 2020
  )
  
  # Note -- Jan 4 is missing, and Jan 6 is not elevated
  # so 3 elevated episodes should be recorded for city A (Jan 1-3rd, 5th, 7th)
  # 1 elevated episode for city B (Jan 8-9th)
  
  episodes <- identify_episodes(data)
  
  expect_equal(nrow(episodes), 4)
  expect_equal(episodes$cbsa_code, c("A", "A", "A", "B"))
  expect_equal(episodes$duration, c(2, 1, 1, 2))
  
  # City A episode 1 manual mean: (60 + 80) / 2 = 70
  # City A episode 2 manual mean: 90 / 1 = 90
  # City A episode 3 manual mean: 70 / 1 = 70
  # City B episode 1 manual mean: (95 + 100) / 2 = 97.5
  expect_equal(episodes$mean_aqi, c(70, 90, 70, 97.5)) 
  
  # City A episode 1 max: 80
  # City A episode 2 max: 90
  # City A episode 3 max: 70
  # City B episode 1 max: 100
  expect_equal(episodes$max_aqi, c(80, 90, 70, 100))
  
  # Check episode start and end dates
  expect_equal(
    episodes$start_date,
    as.Date(c("2020-01-02", "2020-01-05",
              "2020-01-07", "2020-01-08"))
  )
  
  expect_equal(
    episodes$end_date,
    as.Date(c("2020-01-03", "2020-01-05",
              "2020-01-07", "2020-01-09"))
  )
})

test_that("AQI category transitions are correctly calculated", {
  data <- tibble(
    cbsa_code = c(rep("A", 6), rep("B", 2)),
    date = as.Date(c(
      "2020-01-01", "2020-01-02", "2020-01-03",
      "2020-01-04", "2020-01-06", "2020-01-07",
      "2020-01-08", "2020-01-09"
    )),
    category = c(
      "Good", "Moderate", "Good", "Good",
      "Moderate", "Moderate", "Good", "Moderate"
    )
  )
  
  # Jan 4-6: excluded because Jan 5 is missing
  # Jan 7-8: excluded because observations belong to different CBSAs
  
  transitions <- calculate_transitions(data) %>%
    arrange(from_category, to_category)
  
  expect_equal(nrow(transitions), 4)
  
  expect_equal(
    transitions$from_category,
    c("Good", "Good", "Moderate", "Moderate")
  )
  
  expect_equal(
    transitions$to_category,
    c("Good", "Moderate", "Good", "Moderate")
  )
  
  # Good -> Good: 1 transition (City A)
  # Good -> Moderate: 2 transitions (Cities A and B)
  # Moderate -> Good: 1 transition (City A)
  # Moderate -> Moderate: 1 transition (City A)
  # Exclude transitions across missing dates and between CBSAs
  
  expect_equal(
    transitions$num_transitions,
    c(1, 2, 1, 1)
  )
  
  # Total transitions from Good: 1 + 2 = 3
  # Total transitions from Moderate: 1 + 1 = 2
  
  # Good -> Good manual probability: 1 / 3
  # Good -> Moderate manual probability: 2 / 3
  # Moderate -> Good manual probability: 1 / 2
  # Moderate -> Moderate manual probability: 1 / 2
  
  expect_equal(
    transitions$probability,
    c(1/3, 2/3, 1/2, 1/2)
  )
})

test_that("Wind and PM2.5 statistics are correctly summarized", {
  
  data <- tibble(
    site_id = c("A", "A", "B", "B", "C", "C"),
    wind_category = c("N", "N", "N", "N", "S", "S"),
    pm25 = c(10, 35, 45, NA, 5, 15)
  )
  
  summary <- summarize_wind_impact(data, wind_category) %>%
    arrange(wind_category)
  
  # Two wind direction categories: N and S
  expect_equal(nrow(summary), 2)
  
  # N: 3 valid observations (excluding NA)
  # S: 2 valid observations
  expect_equal(summary$num_days, c(3, 2))
  
  # N: 2 distinct monitoring sites (A and B)
  # S: 1 distinct monitoring site (C)
  expect_equal(summary$num_sites, c(2, 1))
  
  # N manual mean: (10 + 35 + 45) / 3 = 30
  # S manual mean: (5 + 15) / 2 = 10
  expect_equal(summary$mean_pm25, c(30, 10))
  
  # N manual median: middle value of (10, 35, 45) = 35
  # S manual median: (5 + 15) / 2 = 10
  expect_equal(summary$median_pm25, c(35, 10))
  
  # N min: 10
  # S min: 5
  expect_equal(summary$min_pm25, c(10, 5))
  
  # N max: 45
  # S max: 15
  expect_equal(summary$max_pm25, c(45, 15))
  
  # N: 1 observation above 35 (45)
  # S: 0 observations above 35
  # Note: PM2.5 exactly equal to 35 is not elevated
  expect_equal(summary$elevated_days, c(1, 0))
  
  # N manual proportion elevated: 1 / 3
  # S manual proportion elevated: 0 / 2 = 0
  expect_equal(summary$prop_elevated, c(1/3, 0))
})

test_that("The AQI analysis pipeline works end to end", {
  
  # Create artificial raw AQI data
  raw_data <- tibble(
    CBSA = c(
      rep("Boston, MA", 2),
      rep("Los Angeles, CA", 2)
    ),
    "CBSA Code" = c(14460, 14460, 31080, 31080),
    Date = as.Date(c(
      "2010-01-01", "2010-01-02",
      "2011-07-01", "2011-07-02"
    )),
    AQI = c(40, 60, 50, 90),
    Category = c("Good", "Moderate", "Good", "Moderate"),
    "Defining Parameter" = "PM2.5",
    "Defining Site" = c("Site A", "Site A", "Site B", "Site B"),
    "Number of Sites Reporting" = c(2, 2, 3, 3)
  )
  
  # Create a temporary folder and CSV
  folder <- tempfile()
  dir.create(folder)
  
  write_csv(raw_data, file.path(folder, "sample_aqi.csv"))
  
  # Import and clean data
  cleaned_data <- load_aqi_data(folder, years = 2010:2020) %>%
    standardize_aqi_data() %>%
    assign_regions() %>%
    add_aqi_variables()
  
  # Check cleaned data
  expect_equal(nrow(cleaned_data), 4)
  expect_type(cleaned_data$cbsa_code, "character")
  
  # Check cleaned data region 
  expect_equal(
    cleaned_data$region,
    c("Northeast", "Northeast", "West", "West")
  )
  
  # Check cleaned data season 
  expect_equal(
    cleaned_data$season,
    c("Winter", "Winter", "Summer", "Summer")
  )
  
  # Check cleaned data elevated (>50 AQI) 
  expect_equal(
    cleaned_data$elevated,
    c(FALSE, TRUE, FALSE, TRUE)
  )
  
  # Summarize cleaned data
  annual_summary <- summarize_aqi(cleaned_data, year) # group by year
  
  expect_equal(nrow(annual_summary), 2) # 2 years
  expect_equal(annual_summary$year, c(2010, 2011))
  expect_equal(annual_summary$mean_aqi, c(50, 70))
  expect_equal(annual_summary$prop_elevated, c(0.5, 0.5))
  
  # Generate visualization
  plot <- plot_annual_aqi(annual_summary)
  
  expect_s3_class(plot, "ggplot")
  expect_no_error(ggplot_build(plot))
  
  # Remove temporary files
  unlink(folder, recursive = TRUE)
})