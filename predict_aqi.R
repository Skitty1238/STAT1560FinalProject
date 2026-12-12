library(tidyverse)
library(lubridate)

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
aqi_prediction_data <- aqi_data %>%
  # Organize observations chronologically by metropolitan area
  group_by(cbsa_code) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    # Identify consecutive calendar days
    consecutive = coalesce(
      as.integer(date - lag(date)) == 1,
      FALSE
    ),
    # Identify the beginning of elevated AQI episodes
    new_episode = elevated & (
      !lag(elevated, default = FALSE) |
        !consecutive
    ),
    # Assign unique episode identifiers within each CBSA
    episode_id = cumsum(new_episode),
    # Construct next-day elevated AQI outcome
    elevated_tomorrow = if_else(
      as.integer(lead(date) - date) == 1,
      lead(elevated),
      NA
    ),
    # Construct next-day AQI category outcome
    category_tomorrow = if_else(
      as.integer(lead(date) - date) == 1,
      lead(category),
      NA_character_
    ),
    # Identify prediction target date
    target_date = date + 1
  ) %>%
  ungroup() %>%
  # Calculate elapsed episode duration
  group_by(cbsa_code, episode_id) %>%
  mutate(
    episode_duration = if_else(
      elevated,
      cumsum(elevated),
      0L
    )
  ) %>%
  ungroup() %>%
  arrange(cbsa_code, date)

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

#' Predict elevated AQI episode persistence
#'
#' @description Fits logistic regression models estimating the probability
#'   that elevated AQI conditions continue into the following day.
#'   Compares a historical probability baseline, a basic AQI model,
#'   and an expanded model incorporating elapsed episode duration,
#'   season, region, and defining pollutant.
#'
#' @param train A training data frame containing AQI prediction variables
#'   and observed next-day elevated AQI outcomes.
#' @param evaluation A validation or testing data frame containing the
#'   same prediction variables and observed outcomes.
#' @return A list containing the fitted basic logistic regression model
#'   (basic_model), fitted expanded logistic regression model
#'   (expanded_model), a data frame of predicted probabilities
#'   (predictions), and a data frame of accuracy, sensitivity,
#'   specificity, and Brier scores (results).
predict_episode_persistence <- function(train, evaluation) {
  # Retain ongoing elevated AQI episodes
  train <- train %>%
    filter(elevated) %>%
    drop_na(
      elevated_tomorrow,
      aqi,
      episode_duration,
      season,
      region,
      pollutant
    )
  
  evaluation <- evaluation %>%
    filter(elevated) %>%
    drop_na(
      elevated_tomorrow,
      aqi,
      episode_duration,
      season,
      region,
      pollutant
    )
  
  # Calculate historical probability of episode continuation
  baseline_probability <- mean(train$elevated_tomorrow)
  
  # Fit basic logistic regression model
  basic_model <- glm(
    elevated_tomorrow ~ aqi,
    data = train,
    family = binomial
  )
  
  # Fit expanded logistic regression model
  expanded_model <- glm(
    elevated_tomorrow ~ aqi + episode_duration +
      season + region + pollutant,
    data = train,
    family = binomial
  )
  
  # Generate predicted probabilities
  predictions <- evaluation %>%
    mutate(
      pred_baseline = baseline_probability,
      pred_basic = predict(
        basic_model,
        newdata = evaluation,
        type = "response"
      ),
      pred_expanded = predict(
        expanded_model,
        newdata = evaluation,
        type = "response"
      )
    )
  
  # Evaluate predictive performance
  results <- predictions %>%
    pivot_longer(
      cols = c(
        pred_baseline,
        pred_basic,
        pred_expanded
      ),
      names_to = "model",
      values_to = "probability"
    ) %>%
    # Convert predicted probabilities into classifications
    mutate(predicted = probability >= 0.5) %>%
    group_by(model) %>%
    summarise(
      # Proportion of correctly classified observations
      accuracy = mean(
        predicted == elevated_tomorrow
      ),
      # Proportion of continuing episodes correctly predicted
      sensitivity = mean(
        predicted[elevated_tomorrow]
      ),
      # Proportion of ending episodes correctly predicted
      specificity = mean(
        !predicted[!elevated_tomorrow]
      ),
      # Mean squared error of predicted probabilities
      brier_score = mean(
        (probability - elevated_tomorrow)^2
      ),
      .groups = "drop"
    ) %>%
    # Assign descriptive model names
    mutate(
      model = case_when(
        model == "pred_baseline" ~ "Historical baseline",
        model == "pred_basic" ~ "Basic logistic regression",
        model == "pred_expanded" ~ "Expanded logistic regression"
      )
    )
  
  return(list(
    basic_model = basic_model,
    expanded_model = expanded_model,
    predictions = predictions,
    results = results
  ))
}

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

#' Predict next-day AQI category transitions
#'
#' @description Estimates historical AQI transition probabilities from
#'   training observations and compares a persistence baseline,
#'   a national transition model, and a regional and seasonal
#'   transition model. Uses broader transition estimates when
#'   specific regional or seasonal estimates are unavailable.
#'
#' @param train A training data frame containing current and next-day
#'   AQI categories, geographic regions, and seasons.
#' @param evaluation A validation or testing data frame containing the
#'   same prediction variables and observed next-day categories.
#' @return A list containing national transition probabilities
#'   (national_transitions), regional and seasonal transition
#'   probabilities (regional_transitions), predicted and observed
#'   AQI categories (predictions), model accuracy statistics (results),
#'   and classification frequencies for confusion matrices (confusion).
predict_aqi_transitions <- function(train, evaluation) {
  # Retain consecutive daily observations
  train <- train %>%
    drop_na(category, category_tomorrow, region, season)
  
  evaluation <- evaluation %>%
    drop_na(category, category_tomorrow, region, season)
  
  # Calculate national transition probabilities
  national_transitions <- train %>%
    count(category, category_tomorrow) %>%
    group_by(category) %>%
    mutate(
      probability = n / sum(n)
    ) %>%
    ungroup()
  
  # Calculate regional and seasonal transition probabilities
  regional_transitions <- train %>%
    count(
      region,
      season,
      category,
      category_tomorrow
    ) %>%
    group_by(region, season, category) %>%
    mutate(
      probability = n / sum(n)
    ) %>%
    ungroup()
  
  # Identify most probable national transitions
  national_predictions <- national_transitions %>%
    group_by(category) %>%
    arrange(
      desc(probability),
      category_tomorrow,
      .by_group = TRUE
    ) %>%
    slice(1) %>%
    ungroup() %>%
    select(
      category,
      pred_national = category_tomorrow
    )
  
  # Identify most probable regional and seasonal transitions
  regional_predictions <- regional_transitions %>%
    group_by(region, season, category) %>%
    arrange(
      desc(probability),
      category_tomorrow,
      .by_group = TRUE
    ) %>%
    slice(1) %>%
    ungroup() %>%
    select(
      region,
      season,
      category,
      pred_regional = category_tomorrow
    )
  
  # Generate next-day category predictions
  predictions <- evaluation %>%
    # Construct persistence baseline
    mutate(pred_baseline = category) %>%
    # Apply national transition predictions
    left_join(
      national_predictions,
      by = "category"
    ) %>%
    # Apply regional and seasonal predictions
    left_join(
      regional_predictions,
      by = c("region", "season", "category")
    ) %>%
    # Use broader models when specific transitions are unavailable
    mutate(
      pred_national = coalesce(
        pred_national,
        pred_baseline
      ),
      pred_regional = coalesce(
        pred_regional,
        pred_national
      )
    )
  
  # Reshape model predictions for comparison
  comparison <- predictions %>%
    pivot_longer(
      cols = c(
        pred_baseline,
        pred_national,
        pred_regional
      ),
      names_to = "model",
      values_to = "predicted"
    ) %>%
    mutate(
      model = case_when(
        model == "pred_baseline" ~ "Persistence baseline",
        model == "pred_national" ~ "National transition",
        model == "pred_regional" ~ "Regional and seasonal transition"
      )
    )
  
  # Calculate category prediction accuracy
  results <- comparison %>%
    group_by(model) %>%
    summarise(
      observations = n(),
      accuracy = mean(
        predicted == category_tomorrow
      ),
      .groups = "drop"
    )
  
  # Construct confusion matrix data
  confusion <- comparison %>%
    count(
      model,
      observed = category_tomorrow,
      predicted
    )
  
  return(list(
    national_transitions = national_transitions,
    regional_transitions = regional_transitions,
    predictions = predictions,
    results = results,
    confusion = confusion
  ))
}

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
threshold_results <- bind_rows(
  lapply(seq(0.30, 0.90, by = 0.01), function(threshold) {
    observed <- episode_validation$predictions$elevated_tomorrow
    predicted <- episode_validation$predictions$pred_expanded >= threshold
    
    # Calculate sensitivity and specificity
    sensitivity <- mean(predicted[observed])
    specificity <- mean(!predicted[!observed])
    
    # Return threshold-specific performance metrics
    tibble(
      threshold = threshold,
      sensitivity = sensitivity,
      specificity = specificity,
      balanced_accuracy = (sensitivity + specificity) / 2
    )
  })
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

# Save threshold sensitivity analysis
write_csv(
  threshold_results,
  "data/results/episode_threshold_results.csv"
)

# Save optimized threshold testing performance
write_csv(
  optimized_threshold_results,
  "data/results/episode_optimized_test_results.csv"
)