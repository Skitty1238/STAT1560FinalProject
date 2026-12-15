# National AQI prediction function definitions
# Load tidyverse and lubridate before calling these functions.

#' Prepare national AQI prediction variables
#'
#' @description Constructs next-day outcomes and elapsed elevated-AQI episode
#'   duration within each CBSA. Missing calendar dates interrupt episodes
#'   and prevent next-day outcome assignment.
#'
#' @param data A cleaned AQI data frame with cbsa_code, date, elevated, and
#'   category columns; one observation per CBSA per date.
#' @return A data frame retaining the input columns and adding consecutive,
#'   new_episode, episode_id, elevated_tomorrow, category_tomorrow,
#'   target_date, and episode_duration.
#'
#' @examples
#' sample <- tibble(
#'   cbsa_code = "10100",
#'   date = as.Date(c("2019-01-01", "2019-01-02", "2019-01-04")),
#'   elevated = c(TRUE, TRUE, TRUE),
#'   category = "Moderate"
#' )
#' prepare_aqi_prediction_data(sample)
prepare_aqi_prediction_data <- function(data) {
  data <- data %>%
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
  return(data)
}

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
#'
#' @examples
#' sample <- expand_grid(
#'   aqi = c(60, 90),
#'   episode_duration = c(1L, 3L),
#'   season = c("Winter", "Summer"),
#'   region = c("West", "South"),
#'   pollutant = c("PM2.5", "Ozone"),
#'   elevated_tomorrow = c(TRUE, FALSE)
#' ) %>%
#'   mutate(elevated = TRUE)
#' predict_episode_persistence(sample, sample)$results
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
#'
#' @examples
#' train <- tibble(
#'   category = c("Good", "Good", "Moderate"),
#'   category_tomorrow = c("Good", "Moderate", "Moderate"),
#'   region = "West", season = "Winter"
#' )
#' evaluation <- tibble(
#'   category = "Moderate", category_tomorrow = "Moderate",
#'   region = "West", season = "Winter"
#' )
#' predict_aqi_transitions(train, evaluation)$results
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

#' Evaluate AQI episode classification thresholds
#'
#' @description Calculates sensitivity, specificity, and balanced accuracy
#'   across candidate thresholds using expanded-model validation predictions.
#'
#' @param predictions A data frame containing elevated_tomorrow (logical)
#'   and pred_expanded (numeric predicted probabilities). Both outcomes
#'   must be represented to calculate balanced accuracy.
#' @param thresholds Numeric vector of probability thresholds to compare.
#'   Defaults to 0.30 through 0.90 in increments of 0.01.
#' @return A data frame with threshold, sensitivity, specificity, and
#'   balanced_accuracy columns, one row per threshold.
#'
#' @examples
#' sample <- tibble(
#'   elevated_tomorrow = c(TRUE, FALSE),
#'   pred_expanded = c(0.8, 0.2)
#' )
#' evaluate_episode_thresholds(sample, thresholds = c(0.5, 0.9))
evaluate_episode_thresholds <- function(
    predictions,
    thresholds = seq(0.30, 0.90, by = 0.01)) {
  results <- bind_rows(
    lapply(thresholds, function(threshold) {
      observed <- predictions$elevated_tomorrow
      predicted <- predictions$pred_expanded >= threshold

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
  return(results)
}
