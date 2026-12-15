# PM2.5 prediction function definitions
# Load tidyverse and lubridate before calling these functions.

#' Prepare PM2.5 prediction data
#'
#' @description Creates lagged PM2.5 predictors and next-day outcomes,
#'   accounts for missing dates, removes incomplete observations, and
#'   partitions observations chronologically for model evaluation.
#'
#' @param data A cleaned site-level PM2.5 and wind data frame containing
#'   monitoring site identifiers, dates, concentrations, and wind measurements.
#' @return A list containing the complete prediction data frame (data),
#'   training data from 2010–2017 (train), validation data from 2018
#'   (validation), and testing data from 2019–2020 (test).
#'
#' @examples
#' sample <- tibble(
#'   site_id = "06-001-0002",
#'   date = as.Date(c("2019-01-01", "2019-01-02", "2019-01-03")),
#'   pm25 = c(10, 20, 30),
#'   season = "Winter", wind_speed = 2,
#'   wind_north = 0, wind_east = 2
#' )
#' prepare_prediction_data(sample)$data
prepare_prediction_data <- function(data) {
  # Construct prediction variables
  data <- data %>%
    group_by(site_id) %>%
    arrange(date, .by_group = TRUE) %>%
    mutate(
      # Previous-day PM2.5 concentration
      prev_pm25 = if_else(
        as.integer(date - lag(date)) == 1,
        lag(pm25),
        NA_real_
      ),
      # Next-day PM2.5 concentration
      pm25_tomorrow = if_else(
        as.integer(lead(date) - date) == 1,
        lead(pm25),
        NA_real_
      ),
      # Date of predicted observation
      target_date = date + 1
    ) %>%
    ungroup() %>%
    # Retain complete predictor and response observations
    drop_na(
      pm25,
      prev_pm25,
      pm25_tomorrow,
      season,
      wind_speed,
      wind_north,
      wind_east
    ) %>%
    arrange(site_id, date)
  
  # Construct training dataset
  train <- data %>%
    filter(year(target_date) %in% 2010:2017)
  
  # Construct validation dataset
  validation <- data %>%
    filter(year(target_date) == 2018)
  
  # Construct testing dataset
  test <- data %>%
    filter(year(target_date) %in% 2019:2020)
  
  return(list(
    data = data,
    train = train,
    validation = validation,
    test = test
  ))
}

#' Predict next-day PM2.5 concentrations
#'
#' @description Compares a persistence baseline, a historical pollution
#'   regression model, and a wind-enhanced regression model. Evaluates
#'   predictive performance using mean absolute error (MAE) and root
#'   mean squared error (RMSE).
#'
#' @param train A training data frame containing PM2.5 prediction variables
#'   and observed next-day concentrations.
#' @param evaluation A validation or testing data frame containing the
#'   same prediction variables and observed outcomes.
#' @return A list containing the fitted historical pollution regression
#'   model (historical_model), fitted wind-enhanced regression model
#'   (wind_model), a data frame of observed and predicted concentrations
#'   (predictions), and a data frame of model performance metrics (results).
#'
#' @examples
#' set.seed(1560)
#' sample <- tibble(
#'   pm25 = runif(40, 5, 30),
#'   prev_pm25 = runif(40, 5, 30),
#'   season = rep(c("Winter", "Spring", "Summer", "Fall"), 10),
#'   wind_speed = runif(40, 1, 5),
#'   wind_north = runif(40, -2, 2),
#'   wind_east = runif(40, -2, 2)
#' ) %>%
#'   mutate(pm25_tomorrow = pm25 + rnorm(40))
#' predict_pm25(sample[1:32, ], sample[33:40, ])$results
predict_pm25 <- function(train, evaluation) {
  # Fit historical pollution regression model
  historical_model <- lm(
    pm25_tomorrow ~ pm25 + prev_pm25 + season,
    data = train
  )
  
  # Fit wind-enhanced regression model
  wind_model <- lm(
    pm25_tomorrow ~ pm25 + prev_pm25 + season +
      wind_speed + wind_north + wind_east,
    data = train
  )
  
  # Generate predictions for each model
  predictions <- evaluation %>%
    mutate(
      # Persistence baseline
      pred_baseline = pm25,
      # Historical pollution predictions
      pred_historical = predict(
        historical_model,
        newdata = evaluation
      ),
      # Wind-enhanced predictions
      pred_wind = predict(
        wind_model,
        newdata = evaluation
      )
    )
  
  # Calculate model performance metrics
  results <- predictions %>%
    # Reshape predictions for model comparison
    pivot_longer(
      cols = c(
        pred_baseline,
        pred_historical,
        pred_wind
      ),
      names_to = "model",
      values_to = "predicted"
    ) %>%
    # Calculate MAE and RMSE for each model
    group_by(model) %>%
    summarise(
      mae = mean(abs(pm25_tomorrow - predicted)),
      rmse = sqrt(mean((pm25_tomorrow - predicted)^2)),
      .groups = "drop"
    ) %>%
    # Assign descriptive model names
    mutate(
      model = case_when(
        model == "pred_baseline" ~ "Persistence baseline",
        model == "pred_historical" ~ "Historical pollution",
        model == "pred_wind" ~ "Wind-enhanced"
      )
    )
  
  return(list(
    historical_model = historical_model,
    wind_model = wind_model,
    predictions = predictions,
    results = results
  ))
}
