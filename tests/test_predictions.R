library(tidyverse)
library(lubridate)
library(testthat)

# Load function definitions without running the full EPA analysis
project_root <- if (file.exists("predict_aqi.R")) "." else ".."
source(file.path(project_root, "predict_aqi.R"))
source(file.path(project_root, "predict_pm25.R"))

# Construct PM2.5 observations with date gaps, different sites,
# a year boundary, and a missing wind measurement.
pm25_sample <- tibble(
  site_id = c(rep("A", 8), rep("B", 3), rep("C", 3), rep("D", 3)),
  date = as.Date(c(
    "2017-12-29", "2017-12-30", "2017-12-31",
    "2018-01-01", "2018-01-02", "2018-01-04",
    "2018-01-05", "2018-01-06", "2018-01-07",
    "2018-01-08", "2018-01-09", "2019-01-01",
    "2019-01-02", "2019-01-03", "2020-01-01",
    "2020-01-02", "2020-01-03"
  )),
  pm25 = c(10, 20, 30, 40, 50, 60, 70, 80,
           100, 110, 120, 15, 25, 35, 10, 20, 30),
  season = "Winter",
  wind_speed = c(rep(2, 15), NA_real_, 2),
  wind_north = 0,
  wind_east = 1
) %>%
  arrange(desc(date))

pm25_sample_split <- prepare_prediction_data(pm25_sample)
pm25_sample_data <- pm25_sample_split$data

test_that("PM2.5 preparation creates six complete prediction rows", {
  expect_equal(nrow(pm25_sample_data), 6)
})

test_that("PM2.5 lags and outcomes use the adjacent calendar days", {
  row <- pm25_sample_data %>%
    filter(site_id == "A", date == as.Date("2017-12-30"))

  expect_equal(nrow(row), 1)
  expect_equal(row$prev_pm25, 10)
  expect_equal(row$pm25, 20)
  expect_equal(row$pm25_tomorrow, 30)
  expect_equal(row$target_date, as.Date("2017-12-31"))
})

test_that("PM2.5 date gaps do not create consecutive observations", {
  expect_false(any(
    pm25_sample_data$site_id == "A" &
      pm25_sample_data$date %in% as.Date(c("2018-01-02", "2018-01-04"))
  ))
})

test_that("PM2.5 lags do not cross monitoring sites", {
  row <- pm25_sample_data %>% filter(site_id == "B")

  expect_equal(nrow(row), 1)
  expect_equal(row$date, as.Date("2018-01-08"))
  expect_equal(row$prev_pm25, 100)
  expect_equal(row$pm25_tomorrow, 120)
})

test_that("Incomplete wind measurements are excluded", {
  expect_false(any(pm25_sample_data$site_id == "D"))
})

test_that("PM2.5 partitions use target date rather than observation date", {
  expect_equal(nrow(pm25_sample_split$train), 1)
  expect_equal(nrow(pm25_sample_split$validation), 4)
  expect_equal(nrow(pm25_sample_split$test), 1)
  expect_true(all(year(pm25_sample_split$train$target_date) %in% 2010:2017))
  expect_true(all(year(pm25_sample_split$validation$target_date) == 2018))
  expect_true(all(year(pm25_sample_split$test$target_date) %in% 2019:2020))
})

# Create a full-rank artificial PM2.5 regression example with known outcomes.
set.seed(1560)
pm25_model_train <- tibble(
  pm25 = runif(40, 5, 30),
  prev_pm25 = runif(40, 5, 30),
  season = rep(c("Winter", "Spring", "Summer", "Fall"), 10),
  wind_speed = runif(40, 1, 5),
  wind_north = runif(40, -2, 2),
  wind_east = runif(40, -2, 2)
) %>%
  mutate(pm25_tomorrow = pm25)

pm25_model_evaluation <- pm25_model_train %>% slice(1:4)

test_that("Perfect PM2.5 predictions have zero MAE and RMSE", {
  result <- predict_pm25(pm25_model_train, pm25_model_evaluation)
  expect_equal(result$results$mae, rep(0, 3), tolerance = 1e-8)
  expect_equal(result$results$rmse, rep(0, 3), tolerance = 1e-8)
})

test_that("PM2.5 error metrics match hand calculations", {
  evaluation <- pm25_model_evaluation %>%
    mutate(pm25_tomorrow = pm25 + c(1, -1, 3, -3))

  result <- predict_pm25(pm25_model_train, evaluation)

  expect_setequal(
    result$results$model,
    c("Persistence baseline", "Historical pollution", "Wind-enhanced")
  )
  expect_equal(result$results$mae, rep(2, 3), tolerance = 1e-8)
  expect_equal(result$results$rmse, rep(sqrt(5), 3), tolerance = 1e-8)
})

# AQI preparation now has its own function, so it can be tested independently.
aqi_sample <- tibble(
  cbsa_code = c(rep("A", 5), rep("B", 2)),
  date = as.Date(c(
    "2019-01-01", "2019-01-02", "2019-01-04",
    "2019-01-05", "2019-01-06", "2019-01-07", "2019-01-08"
  )),
  elevated = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE),
  category = c("Moderate", "Moderate", "Moderate", "Good",
               "Moderate", "Moderate", "Good")
) %>%
  arrange(desc(date))

aqi_sample_prepared <- prepare_aqi_prediction_data(aqi_sample)

test_that("AQI episode duration restarts after a gap or non-elevated day", {
  expect_equal(aqi_sample_prepared$episode_duration,
               c(1L, 2L, 1L, 0L, 1L, 1L, 0L))
})

test_that("AQI next-day outcomes require consecutive dates within a CBSA", {
  expect_equal(
    aqi_sample_prepared$elevated_tomorrow,
    c(TRUE, NA, FALSE, TRUE, NA, FALSE, NA)
  )
  expect_equal(
    aqi_sample_prepared$category_tomorrow,
    c("Moderate", NA, "Good", "Moderate", NA, "Good", NA)
  )
  expect_equal(aqi_sample_prepared$target_date, aqi_sample_prepared$date + 1)
})

# Each predictor combination has one continuing and one ending episode,
# so the expected probability is 0.5 for every combination.
episode_sample <- expand_grid(
  aqi = c(60, 90),
  episode_duration = c(1L, 3L),
  season = c("Winter", "Summer"),
  region = c("West", "South"),
  pollutant = c("PM2.5", "Ozone"),
  elevated_tomorrow = c(TRUE, FALSE)
) %>%
  mutate(elevated = TRUE)

episode_evaluation <- bind_rows(
  episode_sample,
  episode_sample %>% slice(1) %>% mutate(elevated = FALSE),
  episode_sample %>% slice(1) %>% mutate(elevated_tomorrow = NA)
)

episode_result <- predict_episode_persistence(episode_sample, episode_evaluation)

test_that("Episode predictions exclude non-elevated and missing-outcome rows", {
  expect_equal(nrow(episode_result$predictions), nrow(episode_sample))
})

test_that("Balanced episode observations yield probabilities of one half", {
  expect_true(episode_result$basic_model$converged)
  expect_true(episode_result$expanded_model$converged)
  
  expected <- rep(0.5, nrow(episode_sample))
  
  expect_equal(episode_result$predictions$pred_baseline, expected)
  
  expect_equal(
    unname(episode_result$predictions$pred_basic),
    expected,
    tolerance = 1e-8
  )
  
  expect_equal(
    unname(episode_result$predictions$pred_expanded),
    expected,
    tolerance = 1e-8
  )
})

test_that("Balanced episode probabilities yield Brier scores of 0.25", {
  expect_equal(episode_result$results$brier_score, rep(0.25, 3))
})

test_that("The historical baseline classifies all 0.5 probabilities as continuing", {
  baseline <- episode_result$results %>% filter(model == "Historical baseline")
  expect_equal(baseline$accuracy, 0.5)
  expect_equal(baseline$sensitivity, 1)
  expect_equal(baseline$specificity, 0)
})

test_that("Classification threshold metrics match hand calculations", {
  predictions <- tibble(
    elevated_tomorrow = c(TRUE, TRUE, FALSE, FALSE),
    pred_expanded = c(0.8, 0.6, 0.7, 0.2)
  )
  result <- evaluate_episode_thresholds(predictions, thresholds = c(0.5, 0.75))

  expect_equal(result$sensitivity, c(1, 0.5))
  expect_equal(result$specificity, c(0.5, 1))
  expect_equal(result$balanced_accuracy, c(0.75, 0.75))
})

# Construct transitions with known national and regional modal predictions.
transition_sample_train <- tibble(
  category = c(rep("Good", 5), rep("Moderate", 3)),
  category_tomorrow = c("Good", "Good", "Good", "Moderate",
                        "Moderate", "Moderate", "Moderate", "Good"),
  region = c("West", "West", "West", "South", "South",
             "West", "West", "West"),
  season = "Winter"
)

transition_sample_evaluation <- tibble(
  category = c("Good", "Good", "Good", "Unhealthy", "Moderate"),
  category_tomorrow = c("Moderate", "Good", "Good", "Unhealthy", NA),
  region = c("South", "West", "Northeast", "West", "West"),
  season = "Winter"
)

transition_result <- predict_aqi_transitions(
  transition_sample_train, transition_sample_evaluation
)

test_that("Transition predictions exclude missing next-day categories", {
  expect_equal(nrow(transition_result$predictions), 4)
})

test_that("Transition models apply national and persistence fallbacks correctly", {
  expect_equal(
    transition_result$predictions$pred_national,
    c("Good", "Good", "Good", "Unhealthy")
  )
  expect_equal(
    transition_result$predictions$pred_regional,
    c("Moderate", "Good", "Good", "Unhealthy")
  )
})

test_that("Transition classification accuracy and confusion counts match known answers", {
  results <- transition_result$results
  expect_equal(results$observations, rep(4, 3))
  expect_equal(results$accuracy[results$model == "Persistence baseline"], 0.75)
  expect_equal(results$accuracy[results$model == "National transition"], 0.75)
  expect_equal(results$accuracy[results$model == "Regional and seasonal transition"], 1)
  expect_equal(sum(transition_result$confusion$n), 12)
})

test_that("AQI transition probabilities sum to one for each conditioning group", {
  national <- transition_result$national_transitions %>%
    group_by(category) %>%
    summarise(total = sum(probability), .groups = "drop")

  regional <- transition_result$regional_transitions %>%
    group_by(region, season, category) %>%
    summarise(total = sum(probability), .groups = "drop")

  expect_equal(national$total, rep(1, nrow(national)))
  expect_equal(regional$total, rep(1, nrow(regional)))
})
