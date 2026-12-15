library(tidyverse)
library(lubridate)
library(testthat)

# Load cleaning functions without importing the full EPA datasets.
project_root <- if (file.exists("data_cleaning_pm25_wind.R")) "." else ".."
source(file.path(project_root, "data_cleaning_pm25_wind.R"))

# Small EPA-style dataset used for import, identifier, and metadata tests.
epa_sample <- tibble(
  `CBSA Name` = c("Example, CA", "Example, CA", "Example, MA"),
  `Date Local` = as.Date(c("2010-01-01", "2011-01-01", "2010-01-01")),
  `State Code` = c("06", "06", "25"),
  `County Code` = c("001", "001", "003"),
  `Site Num` = c("0002", "0002", "0001"),
  POC = 1L,
  `Parameter Code` = 88101L,
  `Sample Duration` = "24 HOUR",
  `Event Type` = "None",
  `Observation Percent` = 100,
  `Arithmetic Mean` = c(10, 20, 30),
  `Units of Measure` = "Micrograms/cubic meter (LC)",
  `State Name` = c("California", "California", "Massachusetts"),
  `County Name` = c("Alameda", "Alameda", "Berkshire"),
  Latitude = c(37.8, 37.8, 42.4),
  Longitude = c(-122.2, -122.2, -73.2)
)

test_that("EPA import combines CSVs and retains only requested years", {
  folder <- tempfile()
  dir.create(folder)
  write_csv(epa_sample %>% filter(year(`Date Local`) == 2010),
            file.path(folder, "daily_88101_2010.csv"))
  write_csv(epa_sample %>% filter(year(`Date Local`) == 2011),
            file.path(folder, "daily_88101_2011.csv"))

  out <- load_epa_data(folder, 2010)

  expect_equal(nrow(out), 2)
  expect_equal(ncol(out), 12)
  expect_true(all(year(out$`Date Local`) == 2010))
  expect_setequal(out$`State Code`, c("06", "25"))
  expect_equal(sort(out$`Arithmetic Mean`), c(10, 30))
  unlink(folder, recursive = TRUE)
})

test_that("EPA standardization pads site codes and drops missing identifiers", {
  raw <- epa_sample %>%
    slice(1) %>%
    mutate(
      `State Code` = "6",
      `County Code` = "1",
      `Site Num` = "2"
    )

  out <- standardize_epa_data(bind_rows(
    raw, raw %>% mutate(`State Code` = NA_character_)
  ))

  expect_equal(nrow(out), 1)
  expect_equal(out$site, "06-001-0002")
  expect_s3_class(out$date, "Date")
  expect_type(out$POC, "integer")
  expect_type(out$value, "double")
  expect_false(any(c("state_code", "county_code", "site_num") %in% names(out)))
})

# Construct standardized PM2.5 measurements subject to different filters.
pm25_valid <- tibble(
  city = "Example, CA",
  date = as.Date("2010-01-01"),
  site = "06-001-0002",
  POC = 1L,
  parameter = 88101L,
  duration = "24 HOUR",
  event = "None",
  completeness = 100,
  value = 10
)

pm25_sample <- bind_rows(
  pm25_valid,
  pm25_valid,
  pm25_valid %>% mutate(POC = 2L, event = "Included", completeness = 75),
  pm25_valid %>% mutate(POC = 3L, completeness = 74),
  pm25_valid %>% mutate(POC = 4L, event = "Excluded"),
  pm25_valid %>% mutate(POC = 5L, parameter = 44201L),
  pm25_valid %>% mutate(POC = 6L, duration = "1 HOUR"),
  pm25_valid %>% mutate(POC = 7L, value = NA_real_),
  pm25_valid %>% mutate(POC = 8L, date = as.Date(NA_character_)),
  pm25_valid %>% mutate(POC = 9L, city = "")
)

test_that("PM2.5 filtration removes duplicates and ineligible measurements", {
  out <- filter_pm25_data(pm25_sample)

  expect_equal(nrow(out), 2)
  expect_equal(out$POC, c(1L, 2L))
  expect_equal(names(out), c("city", "date", "site", "POC", "value"))
})

test_that("PM2.5 filtration can retain non-metropolitan observations", {
  out <- filter_pm25_data(pm25_sample, require_city = FALSE)

  expect_equal(nrow(out), 3)
  expect_equal(out$POC, c(1L, 2L, 9L))
})

# Construct valid and invalid wind speed and direction observations.
wind_valid <- tibble(
  city = "Example, CA",
  date = as.Date("2010-01-01"),
  site = "06-001-0002",
  POC = 1L,
  parameter = c(61103L, 61104L),
  event = "None",
  completeness = 100,
  value = c(10, 360),
  units = c("Knots", "Degrees Compass")
)

wind_sample <- bind_rows(
  wind_valid,
  wind_valid %>% slice(1),
  wind_valid %>% slice(1) %>% mutate(POC = 2L, value = -1),
  wind_valid %>% slice(2) %>% mutate(POC = 3L, value = 361),
  wind_valid %>% slice(1) %>% mutate(POC = 4L, units = "Meters/second"),
  wind_valid %>% slice(1) %>% mutate(POC = 5L, completeness = 74),
  wind_valid %>% slice(2) %>% mutate(POC = 6L, event = "Excluded"),
  wind_valid %>% slice(2) %>% mutate(POC = 7L, value = NA_real_),
  wind_valid %>% slice(1) %>% mutate(POC = 8L, parameter = 61101L),
  wind_valid %>% slice(1) %>% mutate(POC = 9L, city = "")
)

test_that("Wind filtration retains only valid resultant wind observations", {
  out <- filter_wind_data(wind_sample)

  expect_equal(nrow(out), 2)
  expect_equal(out$parameter, c(61103L, 61104L))
  expect_equal(out$value, c(10, 360))
})

test_that("Wind filtration can retain non-metropolitan observations", {
  out <- filter_wind_data(wind_sample, require_city = FALSE)

  expect_equal(nrow(out), 3)
  expect_true(9L %in% out$POC)
})

test_that("Site PM2.5 aggregation calculates a mean and counts instruments", {
  sample <- tibble(
    city = "Example, CA",
    date = as.Date("2010-01-01"),
    site = c(rep("06-001-0002", 2), "06-001-0003"),
    POC = c(1L, 2L, 1L),
    value = c(10, 20, 30)
  )

  out <- aggregate_pm25_sites(sample)

  expect_equal(nrow(out), 2)
  expect_equal(out$pm25, c(15, 30))
  expect_equal(out$num_instruments, c(2L, 1L))
  expect_equal(anyDuplicated(out[c("site", "date")]), 0L)
})

# Direction is circular: averaging 350 and 10 degrees is North, not South.
test_that("Wind aggregation handles wraparound, cancellation, and unmatched sites", {
  speed <- tibble(
    city = "Example, CA",
    date = as.Date("2010-01-01"),
    site = c("06-001-0002", "06-001-0003", "06-001-0004"),
    value = c(2, 3, 4)
  )
  direction <- tibble(
    date = as.Date("2010-01-01"),
    site = c(rep("06-001-0002", 2), rep("06-001-0003", 2)),
    value = c(350, 10, 90, 270)
  )

  out <- aggregate_wind_sites(speed, direction)
  north <- out %>% filter(site == "06-001-0002")
  cancelled <- out %>% filter(site == "06-001-0003")

  expect_equal(nrow(out), 2)
  expect_equal(north$wind_speed, 2)
  expect_true(min(abs(north$wind_direction), abs(360 - north$wind_direction)) < 1e-8)
  expect_equal(north$net_speed, 2 * cos(10 * pi / 180), tolerance = 1e-8)
  expect_equal(north$wind_east, 0, tolerance = 1e-8)
  expect_true(cancelled$net_speed < 1e-6)
  expect_true(is.na(cancelled$wind_direction))
})

test_that("Metropolitan PM2.5 aggregation gives reporting sites equal weight", {
  sample <- tibble(
    city = c("Example, CA", "Example, CA", NA_character_),
    date = as.Date("2010-01-01"),
    site = c("06-001-0002", "06-001-0003", "06-001-0004"),
    pm25 = c(10, 30, 100),
    num_instruments = c(10L, 1L, 1L)
  )

  out <- aggregate_pm25(sample)

  expect_equal(nrow(out), 1)
  expect_equal(out$pm25, 20)
  expect_equal(out$num_pm25_sites, 2L)
})

test_that("Metropolitan wind aggregation averages vector components", {
  sample <- tibble(
    city = c("Example, CA", "Example, CA", ""),
    date = as.Date("2010-01-01"),
    site = c("06-001-0002", "06-001-0003", "06-001-0004"),
    wind_speed = c(2, 2, 100),
    wind_north = c(-2, 0, -100),
    wind_east = c(0, -2, 0)
  )

  out <- aggregate_wind(sample)

  expect_equal(nrow(out), 1)
  expect_equal(out$wind_speed, 2)
  expect_equal(out$wind_north, -1)
  expect_equal(out$wind_east, -1)
  expect_equal(out$net_speed, sqrt(2))
  expect_equal(out$wind_direction, 45)
  expect_equal(out$num_wind_sites, 2L)
})

test_that("PM2.5 and wind merge only on the same site and calendar date", {
  pm25 <- tibble(
    city = "Example, CA",
    site = c("06-001-0002", "06-001-0002", "06-001-0003"),
    date = as.Date(c("2010-01-01", "2010-01-02", "2010-01-01")),
    pm25 = c(10, 20, 30)
  )
  wind <- tibble(
    city = "Example, CA",
    site = c("06-001-0002", "06-001-0003"),
    date = as.Date(c("2010-01-01", "2010-01-02")),
    wind_speed = c(2, 3)
  )

  out <- combine_site_data(pm25, wind)

  expect_equal(nrow(out), 3)
  expect_equal(out$wind_speed, c(2, NA_real_, NA_real_))
  expect_equal(out$wind_site_id, c("06-001-0002", NA_character_, NA_character_))
  expect_equal(out$state_code, rep("06", 3))
  expect_equal(out$year, rep(2010, 3))
})

test_that("Geographic metadata match by site and date and retain unmatched rows", {
  folder <- tempfile()
  dir.create(folder)
  write_csv(epa_sample, file.path(folder, "sample_pm25.csv"))

  sample <- tibble(
    site = c("06-001-0002", "06-001-0002"),
    date = as.Date(c("2010-01-01", "2010-01-02")),
    pm25 = c(10, 20)
  )
  out <- add_geographic_metadata(sample, folder)

  expect_equal(nrow(out), 2)
  expect_equal(out$state, c("California", NA_character_))
  expect_equal(out$county, c("Alameda", NA_character_))
  expect_equal(out$latitude, c(37.8, NA_real_))
  expect_equal(out$longitude, c(-122.2, NA_real_))
  unlink(folder, recursive = TRUE)
})

test_that("Conflicting metadata for the same site-date cause an error", {
  folder <- tempfile()
  dir.create(folder)
  conflict <- bind_rows(
    epa_sample,
    epa_sample %>% slice(1) %>% mutate(Latitude = 38.0)
  )
  write_csv(conflict, file.path(folder, "conflicting_metadata.csv"))

  sample <- tibble(site = "06-001-0002", date = as.Date("2010-01-01"))
  expect_error(add_geographic_metadata(sample, folder))
  unlink(folder, recursive = TRUE)
})

test_that("Regional variables identify seasons, compass directions, and elevated PM2.5", {
  sample <- tibble(
    site = "06-001-0002",
    date = as.Date(c(
      "2010-01-01", "2010-01-02", "2010-04-01", "2010-04-02",
      "2010-07-01", "2010-07-02", "2010-10-01", "2010-10-02",
      "2010-10-03", "2010-10-04"
    )),
    wind_direction = c(0, 45, 90, 135, 180, 225, 270, 315, 359, NA_real_),
    pm25 = c(35, 36, rep(10, 8))
  )

  out <- add_regional_variables(sample)

  expect_equal(out$season, c(
    "Winter", "Winter", "Spring", "Spring", "Summer", "Summer",
    "Fall", "Fall", "Fall", "Fall"
  ))
  expect_equal(out$wind_category, c(
    "N", "NE", "E", "SE", "S", "SW", "W", "NW", "N", NA_character_
  ))
  expect_equal(out$elevated_pm25, c(FALSE, TRUE, rep(FALSE, 8)))
  expect_equal(out$year, rep(2010, 10))
})
