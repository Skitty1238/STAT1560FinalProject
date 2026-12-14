library(tidyverse)

#' Plot AQI episode persistence model performance
#'
#' @description Compares probabilistic prediction performance across
#'   episode persistence models using Brier scores.
#'
#' @param data A dataframe containing model and brier_score columns.
#' @return A ggplot bar plot displaying model performance.
plot_episode_performance <- function(data) {
  plot <- ggplot(data, aes(x = reorder(model, -brier_score),
                           y = brier_score)) +
    geom_col(fill = "steelblue", color = "white") +
    geom_text(
      aes(label = round(brier_score, 3)),
      hjust = -0.2
    ) +
    coord_flip() +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.2))
    ) +
    labs(
      title = "AQI Episode Persistence Model Performance",
      subtitle = "2019–2020 test data; lower scores indicate better predictions",
      x = "Model",
      y = "Brier Score"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot classification threshold performance
#'
#' @description Compares accuracy, sensitivity, specificity, and
#'   balanced accuracy at the default and optimized classification
#'   thresholds for the expanded logistic regression model.
#'
#' @param data A dataframe containing model performance at the
#'   default classification threshold.
#' @param optimized A dataframe containing optimized threshold
#'   performance on testing observations.
#' @return A grouped ggplot bar plot comparing classification thresholds.
plot_threshold_comparison <- function(data, optimized) {
  # Construct label for the optimized classification threshold
  optimized_label <- sprintf(
    "Optimized (%.2f)",
    optimized$threshold[1]
  )
  
  # Extract expanded model performance at the default threshold
  default <- data %>%
    filter(model == "Expanded logistic regression") %>%
    select(accuracy, sensitivity, specificity) %>%
    mutate(threshold = "Default (0.50)")
  
  # Extract optimized threshold performance
  optimized <- optimized %>%
    select(accuracy, sensitivity, specificity) %>%
    mutate(threshold = optimized_label)
  
  # Combine results and calculate balanced accuracy
  plot_data <- bind_rows(default, optimized) %>%
    mutate(
      balanced_accuracy = (sensitivity + specificity) / 2
    ) %>%
    pivot_longer(
      cols = c(
        accuracy,
        sensitivity,
        specificity,
        balanced_accuracy
      ),
      names_to = "metric",
      values_to = "value"
    ) %>%
    mutate(
      metric = case_when(
        metric == "accuracy" ~ "Accuracy",
        metric == "sensitivity" ~ "Sensitivity",
        metric == "specificity" ~ "Specificity",
        metric == "balanced_accuracy" ~ "Balanced Accuracy"
      ),
      threshold = factor(
        threshold,
        levels = c("Default (0.50)", optimized_label)
      )
    )
  
  plot <- ggplot(plot_data, aes(x = metric,
                                y = value * 100,
                                fill = threshold)) +
    geom_col(
      position = position_dodge(width = 0.8),
      width = 0.7,
      color = "white"
    ) +
    geom_text(
      aes(label = round(value * 100, 1)),
      position = position_dodge(width = 0.8),
      vjust = -0.5,
      size = 3
    ) +
    scale_x_discrete(
      limits = c(
        "Accuracy",
        "Sensitivity",
        "Specificity",
        "Balanced Accuracy"
      )
    ) +
    scale_fill_manual(
      values = c("grey65", "steelblue")
    ) +
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 25),
      expand = expansion(mult = c(0, 0.1))
    ) +
    labs(
      title = "Effect of Classification Threshold on AQI Prediction",
      subtitle = "Expanded logistic regression model; 2019–2020 test data",
      x = "Performance Metric",
      y = "Percentage (%)",
      fill = "Threshold"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot AQI transition prediction performance
#'
#' @description Compares next-day AQI category prediction accuracy
#'   across the persistence baseline, national transition model,
#'   and regional and seasonal transition model.
#'
#' @param data A dataframe containing model and accuracy columns.
#' @return A ggplot bar plot displaying classification accuracy.
plot_transition_performance <- function(data) {
  plot <- ggplot(data, aes(x = reorder(model, accuracy),
                           y = accuracy * 100)) +
    geom_col(fill = "steelblue", color = "white") +
    geom_text(
      aes(label = round(accuracy * 100, 2)),
      hjust = -0.2
    ) +
    coord_flip() +
    scale_y_continuous(
      limits = c(0, 100)
    ) +
    labs(
      title = "Next-Day AQI Category Prediction Accuracy",
      subtitle = "2019–2020 test data",
      x = "Model",
      y = "Accuracy (%)"
    ) +
    theme_minimal()
  
  return(plot)
}

#' Plot AQI transition prediction confusion matrix
#'
#' @description Displays the distribution of predicted AQI categories
#'   within each observed AQI category, identifying correct
#'   classifications and common prediction errors.
#'
#' @param data A confusion dataframe containing model, observed,
#'   predicted, and n columns.
#' @param model_name Character string specifying the prediction model
#'   to display. Defaults to the regional and seasonal transition model.
#' @return A ggplot heatmap displaying classification performance.
plot_transition_confusion <- function(
    data,
    model_name = "Regional and seasonal transition") {
  # Order AQI categories by severity
  categories <- c(
    "Good",
    "Moderate",
    "Unhealthy for Sensitive Groups",
    "Unhealthy",
    "Very Unhealthy",
    "Hazardous"
  )
  
  # Abbreviate category labels for readability
  category_labels <- c(
    "Good",
    "Moderate",
    "USG",
    "Unhealthy",
    "Very Unhealthy",
    "Hazardous"
  )
  
  # Calculate prediction percentages within observed categories
  plot_data <- data %>%
    filter(model == model_name) %>%
    select(observed, predicted, n) %>%
    complete(
      observed = categories,
      predicted = categories,
      fill = list(n = 0)
    ) %>%
    group_by(observed) %>%
    mutate(
      percentage = n / sum(n) * 100
    ) %>%
    ungroup()
  
  plot <- ggplot(plot_data, aes(x = predicted,
                                y = observed,
                                fill = percentage)) +
    geom_tile(color = "white", linewidth = 0.8) +
    geom_text(
      aes(
        label = if_else(
          is.na(percentage),
          "N/A",
          as.character(round(percentage, 1))
        ),
        color = percentage >= 65
      ),
      size = 3
    ) +
    scale_color_manual(
      values = c("FALSE" = "black", "TRUE" = "white"),
      na.value = "grey40",
      guide = "none"
    ) +
    scale_x_discrete(
      limits = categories,
      labels = category_labels
    ) +
    scale_y_discrete(
      limits = rev(categories),
      labels = rev(category_labels)
    ) +
    scale_fill_gradient(
      low = "white",
      high = "steelblue",
      limits = c(0, 100),
      na.value = "grey90"
    ) +
    labs(
      title = "AQI Category Prediction Confusion Matrix",
      subtitle = paste(model_name, "| 2019–2020 test data"),
      x = "Predicted AQI Category",
      y = "Observed AQI Category",
      fill = "Percentage (%)",
      caption = "USG = Unhealthy for Sensitive Groups"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid = element_blank()
    )
  
  return(plot)
}

#' Plot PM2.5 prediction model performance
#'
#' @description Compares mean absolute error and root mean squared
#'   error across the persistence baseline, historical pollution,
#'   and wind-enhanced regression models.
#'
#' @param data A dataframe containing model, mae, and rmse columns.
#' @return A faceted ggplot bar plot displaying prediction errors.
plot_pm25_performance <- function(data) {
  # Reshape prediction error metrics for comparison
  plot_data <- data %>%
    pivot_longer(
      cols = c(mae, rmse),
      names_to = "metric",
      values_to = "error"
    ) %>%
    mutate(
      metric = case_when(
        metric == "mae" ~ "Mean Absolute Error",
        metric == "rmse" ~ "Root Mean Squared Error"
      ),
      model = factor(
        model,
        levels = c(
          "Persistence baseline",
          "Historical pollution",
          "Wind-enhanced"
        )
      )
    )
  
  plot <- ggplot(plot_data, aes(x = model, y = error)) +
    geom_col(fill = "steelblue", color = "white") +
    geom_text(
      aes(label = round(error, 3)),
      vjust = -0.5,
      size = 3
    ) +
    facet_wrap(
      ~ metric,
      scales = "free_y",
      ncol = 1
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(
      title = "Next-Day PM2.5 Prediction Model Performance",
      subtitle = "California monitoring sites, 2019–2020 test data",
      x = "Model",
      y = "Prediction Error (µg/m³)"
    ) +
    theme_minimal()
  
  return(plot)
}

# Import episode persistence model performance
episode_results <- read_csv(
  "data/results/episode_test_results.csv",
  show_col_types = FALSE
)

# Import optimized classification threshold performance
optimized_results <- read_csv(
  "data/results/episode_optimized_test_results.csv",
  show_col_types = FALSE
)

# Import AQI transition model performance
transition_results <- read_csv(
  "data/results/transition_test_results.csv",
  show_col_types = FALSE
)

# Import AQI transition classification frequencies
transition_confusion <- read_csv(
  "data/results/transition_confusion.csv",
  show_col_types = FALSE
)

# Import PM2.5 regression model performance
pm25_results <- read_csv(
  "data/results/pm25_test_results.csv",
  show_col_types = FALSE
)

# Generate episode persistence visualization
episode_plot <- plot_episode_performance(episode_results)

# Generate classification threshold visualization
threshold_plot <- plot_threshold_comparison(
  episode_results,
  optimized_results
)

# Generate AQI transition performance visualization
transition_plot <- plot_transition_performance(
  transition_results
)

# Generate AQI transition confusion matrix
confusion_plot <- plot_transition_confusion(
  transition_confusion
)

# Generate PM2.5 prediction performance visualization
pm25_plot <- plot_pm25_performance(pm25_results)

# Display prediction visualizations
print(episode_plot)
print(threshold_plot)
print(transition_plot)
print(confusion_plot)
print(pm25_plot)

# Create local figures directory
dir.create(
  "data/results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save episode persistence performance visualization
ggsave(
  "data/results/figures/episode_performance.png",
  plot = episode_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Save classification threshold comparison
ggsave(
  "data/results/figures/threshold_comparison.png",
  plot = threshold_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Save AQI transition performance visualization
ggsave(
  "data/results/figures/transition_performance.png",
  plot = transition_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Save AQI transition prediction confusion matrix
ggsave(
  "data/results/figures/transition_confusion.png",
  plot = confusion_plot,
  width = 9,
  height = 7,
  dpi = 300
)

# Save PM2.5 prediction performance visualization
ggsave(
  "data/results/figures/pm25_performance.png",
  plot = pm25_plot,
  width = 9,
  height = 7,
  dpi = 300
)