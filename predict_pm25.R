library(tidyverse)
library(lubridate)

# Import cleaned California PM2.5 and wind observations
regional_data <- read_csv(
  "data/cleaned/california_pm25_wind.csv",
  show_col_types = FALSE
)

# Verify imported dataset
dim(regional_data)
head(regional_data)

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

# Prepare PM2.5 prediction datasets
pm25_split <- prepare_prediction_data(regional_data)

# Extract individual prediction datasets
pm25_prediction_data <- pm25_split$data
train <- pm25_split$train
validation <- pm25_split$validation
test <- pm25_split$test

# Examine prediction dataset dimensions
dim(pm25_prediction_data)

# Inspect predictors and response variables
pm25_prediction_data %>%
  select(
    site_id,
    date,
    target_date,
    prev_pm25,
    pm25,
    pm25_tomorrow,
    wind_speed
  ) %>%
  head(10)

# Examine missing values
colSums(is.na(pm25_prediction_data))

# Verify dataset sizes
nrow(train)
nrow(validation)
nrow(test)

# Verify chronological separation
range(train$target_date)
range(validation$target_date)
range(test$target_date)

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

# Train models and evaluate on 2018 validation observations
pm25_validation <- predict_pm25(train, validation)

# Examine validation regression models
summary(pm25_validation$historical_model)
summary(pm25_validation$wind_model)

# Inspect validation predictions
pm25_validation$predictions %>%
  select(
    site_id,
    target_date,
    pm25_tomorrow,
    pred_baseline,
    pred_historical,
    pred_wind
  ) %>%
  head(10)

# Compare validation performance
print(pm25_validation$results)

# Combine training and validation observations to fit final models
final_train <- bind_rows(
  train,
  validation
)

# Evaluate final models on held-out 2019–2020 data
pm25_test <- predict_pm25(
  final_train,
  test
)

# Examine final regression models
summary(pm25_test$historical_model)
summary(pm25_test$wind_model)

# Inspect testing predictions
pm25_test$predictions %>%
  select(
    site_id,
    target_date,
    pm25_tomorrow,
    pred_baseline,
    pred_historical,
    pred_wind
  ) %>%
  head(10)

# Compare testing performance
print(pm25_test$results)

# Display testing results with additional decimal precision
print(
  as.data.frame(pm25_test$results),
  digits = 7
)

# Calculate percentage improvement attributable to wind predictors
wind_improvement <- pm25_test$results %>%
  summarise(
    # Percentage reduction in mean absolute error
    mae_improvement = 100 * (
      mae[model == "Historical pollution"] -
        mae[model == "Wind-enhanced"]
    ) / mae[model == "Historical pollution"],
    # Percentage reduction in root mean squared error
    rmse_improvement = 100 * (
      rmse[model == "Historical pollution"] -
        rmse[model == "Wind-enhanced"]
    ) / rmse[model == "Historical pollution"]
  )

# Examine percentage improvement
print(wind_improvement)

# Create local results directory
dir.create(
  "data/results",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save validation model performance
write_csv(
  pm25_validation$results,
  "data/results/pm25_validation_results.csv"
)

# Save testing model performance
write_csv(
  pm25_test$results,
  "data/results/pm25_test_results.csv"
)

# Save individual validation predictions
write_csv(
  pm25_validation$predictions,
  "data/results/pm25_validation_predictions.csv"
)

# Save individual testing predictions
write_csv(
  pm25_test$predictions,
  "data/results/pm25_test_predictions.csv"
)

# Save percentage improvement attributable to wind
write_csv(
  wind_improvement,
  "data/results/pm25_wind_improvement.csv"
)