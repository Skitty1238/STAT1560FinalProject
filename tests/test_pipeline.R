library(tidyverse)
library(lubridate)
library(testthat)

# Run after the cleaning, prediction, and visualization execution scripts.
# These checks validate saved outputs without fitting all models again.
project_root <- if (file.exists("predict_aqi.R")) "." else ".."
source(file.path(project_root, "predict_aqi.R"))
source(file.path(project_root, "predict_pm25.R"))

aqi_clean <- read_csv(
  file.path(project_root, "data/cleaned/aqi_clean.csv"),
  show_col_types = FALSE,
  col_types = cols(cbsa_code = col_character(), date = col_date())
)

regional_data <- read_csv(
  file.path(project_root, "data/cleaned/california_pm25_wind.csv"),
  show_col_types = FALSE,
  col_types = cols(site_id = col_character(), date = col_date())
)

test_that("Cleaned datasets contain unique location-date records", {
  expect_true(nrow(aqi_clean) > 0)
  expect_true(nrow(regional_data) > 0)
  expect_equal(anyDuplicated(aqi_clean[c("cbsa_code", "date")]), 0L)
  expect_equal(anyDuplicated(regional_data[c("site_id", "date")]), 0L)
  expect_false(anyNA(aqi_clean[c("cbsa_code", "date", "aqi", "elevated", "category")]))
  expect_false(anyNA(regional_data[c("site_id", "date", "pm25")]))
})

aqi_prepared <- prepare_aqi_prediction_data(aqi_clean)

# Independently check next-day outcomes and episode durations on real data.
sequence_check <- aqi_prepared %>%
  group_by(cbsa_code) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    next_day = coalesce(as.integer(lead(date) - date) == 1, FALSE),
    previous_elevated = lag(elevated, default = FALSE),
    previous_duration = lag(episode_duration),
    next_elevated = lead(elevated),
    next_category = lead(category)
  ) %>%
  ungroup()

test_that("National AQI date gaps do not create next-day outcomes", {
  expect_true(all(is.na(sequence_check$elevated_tomorrow[!sequence_check$next_day])))
  expect_true(all(is.na(sequence_check$category_tomorrow[!sequence_check$next_day])))
})

test_that("National AQI consecutive observations have correct next-day outcomes", {
  valid <- sequence_check$next_day
  expect_equal(sequence_check$elevated_tomorrow[valid],
               sequence_check$next_elevated[valid])
  expect_equal(sequence_check$category_tomorrow[valid],
               sequence_check$next_category[valid])
  expect_equal(sequence_check$target_date, sequence_check$date + 1)
})

test_that("National AQI episode durations increment and reset correctly", {
  expect_true(all(sequence_check$episode_duration[!sequence_check$elevated] == 0))

  new_episodes <- sequence_check %>%
    filter(elevated, !previous_elevated | !consecutive)
  continuing <- sequence_check %>%
    filter(elevated, previous_elevated, consecutive)

  expect_true(all(new_episodes$episode_duration == 1))
  expect_true(all(continuing$episode_duration == continuing$previous_duration + 1))
})

pm25_split <- prepare_prediction_data(regional_data)

test_that("Prediction partitions are nonempty and chronologically separated", {
  aqi_train <- aqi_prepared %>% filter(year(target_date) %in% 2010:2017)
  aqi_validation <- aqi_prepared %>% filter(year(target_date) == 2018)
  aqi_test <- aqi_prepared %>% filter(year(target_date) %in% 2019:2020)

  for (partitions in list(
    list(train = aqi_train, validation = aqi_validation, test = aqi_test),
    pm25_split
  )) {
    expect_true(nrow(partitions$train) > 0)
    expect_true(nrow(partitions$validation) > 0)
    expect_true(nrow(partitions$test) > 0)
    expect_true(max(partitions$train$target_date) < min(partitions$validation$target_date))
    expect_true(max(partitions$validation$target_date) < min(partitions$test$target_date))
  }
})

test_that("The analysis produces all ten predictive result tables and five figures", {
  tables <- c(
    "episode_validation_results.csv", "episode_test_results.csv",
    "episode_threshold_results.csv", "episode_optimized_test_results.csv",
    "transition_validation_results.csv", "transition_test_results.csv",
    "transition_confusion.csv", "pm25_validation_results.csv",
    "pm25_test_results.csv", "pm25_wind_improvement.csv"
  )
  figures <- c(
    "episode_performance.png", "threshold_comparison.png",
    "transition_performance.png", "transition_confusion.png",
    "pm25_performance.png"
  )
  expect_true(all(file.exists(file.path(project_root, "results/tables", tables))))
  expect_true(all(file.exists(file.path(project_root, "results/figures", figures))))
})

transition_results <- read_csv(
  file.path(project_root, "results/tables/transition_test_results.csv"),
  show_col_types = FALSE
)
confusion <- read_csv(
  file.path(project_root, "results/tables/transition_confusion.csv"),
  show_col_types = FALSE
)

test_that("Saved AQI transition accuracy agrees with confusion counts", {
  calculated <- confusion %>%
    group_by(model) %>%
    summarise(
      observations = sum(n),
      accuracy = sum(n[observed == predicted]) / sum(n),
      .groups = "drop"
    ) %>%
    arrange(model)
  expected <- transition_results %>%
    select(model, observations, accuracy) %>%
    arrange(model)
  expect_equal(calculated$model, expected$model)
  expect_equal(calculated$observations, expected$observations)
  expect_equal(calculated$accuracy, expected$accuracy, tolerance = 1e-8)
})

pm25_predictions <- read_csv(
  file.path(project_root, "data/results/pm25_test_predictions.csv"),
  show_col_types = FALSE
)
pm25_results <- read_csv(
  file.path(project_root, "results/tables/pm25_test_results.csv"),
  show_col_types = FALSE
)

test_that("Saved PM2.5 errors agree with individual held-out predictions", {
  calculated <- pm25_predictions %>%
    pivot_longer(
      cols = c(pred_baseline, pred_historical, pred_wind),
      names_to = "model", values_to = "predicted"
    ) %>%
    group_by(model) %>%
    summarise(
      mae = mean(abs(pm25_tomorrow - predicted)),
      rmse = sqrt(mean((pm25_tomorrow - predicted)^2)),
      .groups = "drop"
    ) %>%
    mutate(
      model = case_when(
        model == "pred_baseline" ~ "Persistence baseline",
        model == "pred_historical" ~ "Historical pollution",
        model == "pred_wind" ~ "Wind-enhanced"
      )
    ) %>%
    arrange(model)

  expect_equal(nrow(pm25_predictions), nrow(pm25_split$test))
  expected <- pm25_results %>% arrange(model)
  expect_equal(calculated$model, expected$model)
  expect_equal(calculated$mae, expected$mae, tolerance = 1e-8)
  expect_equal(calculated$rmse, expected$rmse, tolerance = 1e-8)
})
