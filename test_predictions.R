library(tidyverse)
library(lubridate)

# Load prediction functions and datasets if not already available
if (!exists("predict_episode_persistence", mode = "function") ||
    !exists("predict_aqi_transitions", mode = "function") ||
    !exists("aqi_prediction_data")) {
  source("predict_aqi.R")
}

if (!exists("prepare_prediction_data", mode = "function") ||
    !exists("predict_pm25", mode = "function")) {
  source("predict_pm25.R")
}

# Test PM2.5 prediction data preparation

# Construct observations containing consecutive dates,
# missing dates, multiple sites, and missing wind measurements
pm25_sample <- tibble(
  site_id = c(
    rep("A", 8),
    rep("B", 3),
    rep("C", 3),
    rep("D", 3)
  ),
  date = as.Date(c(
    "2017-12-29",
    "2017-12-30",
    "2017-12-31",
    "2018-01-01",
    "2018-01-02",
    "2018-01-04",
    "2018-01-05",
    "2018-01-06",
    "2018-01-07",
    "2018-01-08",
    "2018-01-09",
    "2019-01-01",
    "2019-01-02",
    "2019-01-03",
    "2020-01-01",
    "2020-01-02",
    "2020-01-03"
  )),
  pm25 = c(
    10, 20, 30, 40, 50, 60, 70, 80,
    100, 110, 120,
    15, 25, 35,
    10, 20, 30
  ),
  season = "Winter",
  wind_speed = c(rep(2, 15), NA_real_, 2),
  wind_north = 0,
  wind_east = 1
) %>%
  arrange(desc(date))

# Prepare artificial prediction observations
pm25_sample_split <- prepare_prediction_data(pm25_sample)

pm25_sample_data <- pm25_sample_split$data

# Verify the expected number of complete observations
stopifnot(nrow(pm25_sample_data) == 6)

# Verify previous-day and next-day PM2.5 concentrations
sample_observation <- pm25_sample_data %>%
  filter(
    site_id == "A",
    date == as.Date("2017-12-30")
  )

stopifnot(
  nrow(sample_observation) == 1,
  sample_observation$prev_pm25 == 10,
  sample_observation$pm25 == 20,
  sample_observation$pm25_tomorrow == 30,
  sample_observation$target_date == as.Date("2017-12-31")
)

# Verify that missing dates interrupt consecutive observations
stopifnot(
  !any(
    pm25_sample_data$site_id == "A" &
      pm25_sample_data$date %in% as.Date(
        c("2018-01-02", "2018-01-04")
      )
  )
)

# Verify that lagged observations do not cross monitoring sites
site_b_observation <- pm25_sample_data %>%
  filter(site_id == "B")

stopifnot(
  nrow(site_b_observation) == 1,
  site_b_observation$date == as.Date("2018-01-08"),
  site_b_observation$prev_pm25 == 100,
  site_b_observation$pm25_tomorrow == 120
)

# Verify that incomplete wind observations are excluded
stopifnot(
  !any(pm25_sample_data$site_id == "D")
)

# Verify the expected chronological partition sizes
stopifnot(
  nrow(pm25_sample_split$train) == 1,
  nrow(pm25_sample_split$validation) == 4,
  nrow(pm25_sample_split$test) == 1
)

# Verify chronological separation of prediction targets
stopifnot(
  all(year(pm25_sample_split$train$target_date) %in% 2010:2017),
  all(year(pm25_sample_split$validation$target_date) == 2018),
  all(year(pm25_sample_split$test$target_date) %in% 2019:2020)
)

print("PM2.5 prediction data preparation tests passed.")

# Test PM2.5 regression models

# Set seed for reproducible artificial observations
set.seed(1560)

# Construct training data where tomorrow's PM2.5 equals today's PM2.5
pm25_model_train <- tibble(
  pm25 = runif(40, 5, 30),
  prev_pm25 = runif(40, 5, 30),
  season = rep(
    c("Winter", "Spring", "Summer", "Fall"),
    10
  ),
  wind_speed = runif(40, 1, 5),
  wind_north = runif(40, -2, 2),
  wind_east = runif(40, -2, 2)
) %>%
  mutate(pm25_tomorrow = pm25)

# Construct evaluation observations with known outcomes
pm25_model_evaluation <- pm25_model_train %>%
  slice(1:4)

# Evaluate models under perfect prediction conditions
perfect_predictions <- predict_pm25(
  pm25_model_train,
  pm25_model_evaluation
)

# Verify that perfect predictions produce approximately zero error
stopifnot(
  all(abs(perfect_predictions$results$mae) < 1e-8),
  all(abs(perfect_predictions$results$rmse) < 1e-8)
)

# Introduce known prediction errors
pm25_error_evaluation <- pm25_model_evaluation %>%
  mutate(
    pm25_tomorrow = pm25 + c(1, -1, 3, -3)
  )

known_errors <- predict_pm25(
  pm25_model_train,
  pm25_error_evaluation
)

# Calculate expected error metrics
expected_mae <- mean(abs(c(1, -1, 3, -3)))

expected_rmse <- sqrt(mean(c(1, -1, 3, -3)^2))

# Verify model performance against known error metrics
stopifnot(
  all(abs(known_errors$results$mae - expected_mae) < 1e-8),
  all(abs(known_errors$results$rmse - expected_rmse) < 1e-8)
)

# Verify that all three prediction models are returned
stopifnot(
  nrow(known_errors$results) == 3,
  all(
    c("Persistence baseline",
      "Historical pollution",
      "Wind-enhanced") %in% known_errors$results$model
  )
)

print("PM2.5 regression model tests passed.")

# Test AQI episode persistence models

# Construct balanced artificial observations in which
# each predictor combination has both possible outcomes
episode_sample <- expand_grid(
  aqi = c(60, 90),
  episode_duration = c(1L, 3L),
  season = c("Winter", "Summer"),
  region = c("West", "South"),
  pollutant = c("PM2.5", "Ozone"),
  elevated_tomorrow = c(TRUE, FALSE)
) %>%
  mutate(elevated = TRUE)

# Construct observations that should be excluded
episode_invalid <- bind_rows(
  episode_sample %>%
    slice(1) %>%
    mutate(elevated = FALSE),
  episode_sample %>%
    slice(1) %>%
    mutate(elevated_tomorrow = NA)
)

episode_sample_evaluation <- bind_rows(
  episode_sample,
  episode_invalid
)

# Evaluate episode persistence models
episode_sample_test <- predict_episode_persistence(
  episode_sample,
  episode_sample_evaluation
)

# Verify that ineligible observations are excluded
stopifnot(
  nrow(episode_sample_test$predictions) == nrow(episode_sample)
)

# Verify logistic regression convergence
stopifnot(
  episode_sample_test$basic_model$converged,
  episode_sample_test$expanded_model$converged
)

# Verify predicted probabilities under balanced outcomes
stopifnot(
  all(
    abs(episode_sample_test$predictions$pred_baseline - 0.5) < 1e-8
  ),
  all(
    abs(episode_sample_test$predictions$pred_basic - 0.5) < 1e-8
  ),
  all(
    abs(episode_sample_test$predictions$pred_expanded - 0.5) < 1e-8
  )
)

# Verify the expected Brier score
stopifnot(
  all(
    abs(episode_sample_test$results$brier_score - 0.25) < 1e-8
  )
)

# Verify baseline classification performance
episode_sample_baseline <- episode_sample_test$results %>%
  filter(model == "Historical baseline")

stopifnot(
  nrow(episode_sample_baseline) == 1,
  episode_sample_baseline$accuracy == 0.5,
  episode_sample_baseline$sensitivity == 1,
  episode_sample_baseline$specificity == 0
)

print("AQI episode persistence model tests passed.")

# Test AQI category transition models

# Construct artificial historical transition observations
transition_sample_train <- tibble(
  category = c(
    "Good", "Good", "Good",
    "Good", "Good",
    "Moderate", "Moderate", "Moderate"
  ),
  category_tomorrow = c(
    "Good", "Good", "Good",
    "Moderate", "Moderate",
    "Moderate", "Moderate", "Good"
  ),
  region = c(
    "West", "West", "West",
    "South", "South",
    "West", "West", "West"
  ),
  season = "Winter"
)

# Construct testing observations with known expected predictions
transition_sample_evaluation <- tibble(
  category = c(
    "Good",
    "Good",
    "Good",
    "Unhealthy",
    "Moderate"
  ),
  category_tomorrow = c(
    "Moderate",
    "Good",
    "Good",
    "Unhealthy",
    NA_character_
  ),
  region = c(
    "South",
    "West",
    "Northeast",
    "West",
    "West"
  ),
  season = "Winter"
)

# Evaluate artificial AQI transition observations
transition_sample_test <- predict_aqi_transitions(
  transition_sample_train,
  transition_sample_evaluation
)

# Verify that observations without next-day outcomes are excluded
stopifnot(
  nrow(transition_sample_test$predictions) == 4
)

# Verify national transition predictions
stopifnot(
  all(
    transition_sample_test$predictions$pred_national ==
      c("Good", "Good", "Good", "Unhealthy")
  )
)

# Verify regional predictions and fallback behavior
stopifnot(
  all(
    transition_sample_test$predictions$pred_regional ==
      c("Moderate", "Good", "Good", "Unhealthy")
  )
)

# Verify classification accuracy values
transition_sample_results <- transition_sample_test$results

stopifnot(
  nrow(transition_sample_results) == 3,
  all(transition_sample_results$observations == 4),
  transition_sample_results$accuracy[
    transition_sample_results$model == "Persistence baseline"
  ] == 0.75,
  transition_sample_results$accuracy[
    transition_sample_results$model == "National transition"
  ] == 0.75,
  transition_sample_results$accuracy[
    transition_sample_results$model ==
      "Regional and seasonal transition"
  ] == 1
)

# Verify that confusion frequencies include all model predictions
stopifnot(
  sum(transition_sample_test$confusion$n) == 12
)

# Verify that transition probabilities sum to one
national_probability_totals <- 
  transition_sample_test$national_transitions %>%
  group_by(category) %>%
  summarise(
    total_probability = sum(probability),
    .groups = "drop"
  )

regional_probability_totals <-
  transition_sample_test$regional_transitions %>%
  group_by(region, season, category) %>%
  summarise(
    total_probability = sum(probability),
    .groups = "drop"
  )

stopifnot(
  all(abs(national_probability_totals$total_probability - 1) < 1e-8),
  all(abs(regional_probability_totals$total_probability - 1) < 1e-8)
)

print("AQI category transition model tests passed.")

# Test national AQI prediction data

# Identify consecutive observations within metropolitan areas
aqi_sequence_check <- aqi_prediction_data %>%
  group_by(cbsa_code) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    next_day = coalesce(
      as.integer(lead(date) - date) == 1,
      FALSE
    ),
    previous_elevated = lag(elevated, default = FALSE),
    previous_duration = lag(episode_duration),
    next_elevated = lead(elevated),
    next_category = lead(category)
  ) %>%
  ungroup()

# Verify that missing dates prevent next-day outcomes
stopifnot(
  all(
    is.na(
      aqi_sequence_check$elevated_tomorrow[
        !aqi_sequence_check$next_day
      ]
    )
  ),
  all(
    is.na(
      aqi_sequence_check$category_tomorrow[
        !aqi_sequence_check$next_day
      ]
    )
  )
)

# Verify that consecutive observations have correct next-day outcomes
stopifnot(
  all(
    aqi_sequence_check$elevated_tomorrow[
      aqi_sequence_check$next_day
    ] ==
      aqi_sequence_check$next_elevated[
        aqi_sequence_check$next_day
      ]
  ),
  all(
    aqi_sequence_check$category_tomorrow[
      aqi_sequence_check$next_day
    ] ==
      aqi_sequence_check$next_category[
        aqi_sequence_check$next_day
      ]
  )
)

# Verify that non-elevated observations have zero episode duration
stopifnot(
  all(
    aqi_sequence_check$episode_duration[
      !aqi_sequence_check$elevated
    ] == 0
  )
)

# Verify that new episodes begin with a duration of one day
new_episode_check <- aqi_sequence_check %>%
  filter(
    elevated,
    !previous_elevated | !consecutive
  )

stopifnot(
  all(new_episode_check$episode_duration == 1)
)

# Verify that ongoing episodes increase in duration by one day
ongoing_episode_check <- aqi_sequence_check %>%
  filter(
    elevated,
    previous_elevated,
    consecutive
  )

stopifnot(
  all(
    ongoing_episode_check$episode_duration ==
      ongoing_episode_check$previous_duration + 1
  )
)

# Verify that AQI prediction targets correspond to the following day
stopifnot(
  all(
    aqi_prediction_data$target_date ==
      aqi_prediction_data$date + 1
  )
)

# Verify chronological separation of AQI datasets
stopifnot(
  all(year(aqi_train$target_date) %in% 2010:2017),
  all(year(aqi_validation$target_date) == 2018),
  all(year(aqi_test$target_date) %in% 2019:2020),
  max(aqi_train$target_date) < min(aqi_validation$target_date),
  max(aqi_validation$target_date) < min(aqi_test$target_date)
)

print("National AQI prediction data tests passed.")

# Confirm successful completion of all tests
print("All prediction tests passed successfully.")