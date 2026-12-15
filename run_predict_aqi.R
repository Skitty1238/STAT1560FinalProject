library(tidyverse)
library(lubridate)

source("predict_aqi.R")

# Import cleaned national AQI observations
aqi_data <- read_csv(
  "data/cleaned/aqi_clean.csv",
  show_col_types = FALSE,
  col_types = cols(
    cbsa_code = col_character(),
    date = col_date()
  )
)

# Examine dataset dimensions and variables
dim(aqi_data)
head(aqi_data)
names(aqi_data)

# Check for missing values
colSums(is.na(aqi_data))

# Check for duplicate metropolitan area-date observations
sum(duplicated(aqi_data[c("cbsa_code", "date")]))

# Examine AQI categories and geographic regions
unique(aqi_data$category)
unique(aqi_data$region)

# Examine defining pollutants
unique(aqi_data$pollutant)

# Construct national AQI prediction variables
aqi_prediction_data <- prepare_aqi_prediction_data(aqi_data)

# Inspect prediction variables
aqi_prediction_data %>%
  select(
    cbsa_code,
    date,
    aqi,
    elevated,
    episode_duration,
    elevated_tomorrow,
    category_tomorrow
  ) %>%
  head(20)

# Count observations available for next-day prediction
sum(!is.na(aqi_prediction_data$elevated_tomorrow))

# Construct training dataset
aqi_train <- aqi_prediction_data %>%
  filter(year(target_date) %in% 2010:2017)

# Construct validation dataset
aqi_validation <- aqi_prediction_data %>%
  filter(year(target_date) == 2018)

# Construct testing dataset
aqi_test <- aqi_prediction_data %>%
  filter(year(target_date) %in% 2019:2020)

# Verify dataset sizes
nrow(aqi_train)
nrow(aqi_validation)
nrow(aqi_test)

# Verify chronological separation
range(aqi_train$target_date)
range(aqi_validation$target_date)
range(aqi_test$target_date)

# Evaluate episode persistence models on validation data
episode_validation <- predict_episode_persistence(
  aqi_train,
  aqi_validation
)

# Examine logistic regression models
summary(episode_validation$basic_model)
summary(episode_validation$expanded_model)

# Compare validation performance
print(episode_validation$results)

# Evaluate transition models on validation data
transition_validation <- predict_aqi_transitions(
  aqi_train,
  aqi_validation
)

# Examine national transition probabilities
print(transition_validation$national_transitions)

# Compare transition prediction performance
print(transition_validation$results)

# Evaluate alternative classification thresholds using validation data
threshold_results <- evaluate_episode_thresholds(
  episode_validation$predictions
)

# Identify threshold maximizing balanced accuracy
best_threshold <- threshold_results %>%
  arrange(desc(balanced_accuracy)) %>%
  slice(1)

print(best_threshold)

# Combine training and validation observations to fit final models
aqi_final_train <- bind_rows(
  aqi_train,
  aqi_validation
)

# Evaluate episode persistence on held-out 2019–2020 observations
episode_test <- predict_episode_persistence(
  aqi_final_train,
  aqi_test
)

# Examine final logistic regression models
summary(episode_test$basic_model)
summary(episode_test$expanded_model)

# Compare held-out episode persistence performance
print(episode_test$results)

# Evaluate transition models on held-out 2019–2020 observations
transition_test <- predict_aqi_transitions(
  aqi_final_train,
  aqi_test
)

# Compare held-out transition prediction performance
print(transition_test$results)

# Examine transition classification errors
print(transition_test$confusion)

# Apply classification threshold selected using validation observations
optimized_threshold_results <- episode_test$predictions %>%
  mutate(
    predicted = pred_expanded >= best_threshold$threshold
  ) %>%
  summarise(
    threshold = best_threshold$threshold,
    accuracy = mean(
      predicted == elevated_tomorrow
    ),
    sensitivity = mean(
      predicted[elevated_tomorrow]
    ),
    specificity = mean(
      !predicted[!elevated_tomorrow]
    ),
    balanced_accuracy = (sensitivity + specificity) / 2
  )

# Examine optimized threshold performance on testing data
print(optimized_threshold_results)

# Create output directory for aggregate AQI results
dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save threshold sensitivity analysis
write_csv(
  threshold_results,
  "results/tables/episode_threshold_results.csv"
)

# Save optimized threshold testing performance
write_csv(
  optimized_threshold_results,
  "results/tables/episode_optimized_test_results.csv"
)

# Save validation and test episode persistence performance
write_csv(
  episode_validation$results,
  "results/tables/episode_validation_results.csv"
)

write_csv(
  episode_test$results,
  "results/tables/episode_test_results.csv"
)

# Save validation and test AQI transition performance
write_csv(
  transition_validation$results,
  "results/tables/transition_validation_results.csv"
)

write_csv(
  transition_test$results,
  "results/tables/transition_test_results.csv"
)

# Save AQI transition classification frequencies
write_csv(
  transition_test$confusion,
  "results/tables/transition_confusion.csv"
)
