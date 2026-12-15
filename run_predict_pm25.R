library(tidyverse)
library(lubridate)

source("predict_pm25.R")

# Import cleaned California PM2.5 and wind observations
regional_data <- read_csv(
  "data/cleaned/california_pm25_wind.csv",
  show_col_types = FALSE
)

# Verify imported dataset
dim(regional_data)
head(regional_data)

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

# Create local directory for individual predictions
dir.create(
  "data/results",
  recursive = TRUE,
  showWarnings = FALSE
)

# Create output directory for aggregate PM2.5 results
dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save validation model performance
write_csv(
  pm25_validation$results,
  "results/tables/pm25_validation_results.csv"
)

# Save testing model performance
write_csv(
  pm25_test$results,
  "results/tables/pm25_test_results.csv"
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
  "results/tables/pm25_wind_improvement.csv"
)