library(tidyverse)

source("visualize_predictions.R")

# Import episode persistence model performance
episode_results <- read_csv(
  "results/tables/episode_test_results.csv",
  show_col_types = FALSE
)

# Import optimized classification threshold performance
optimized_results <- read_csv(
  "results/tables/episode_optimized_test_results.csv",
  show_col_types = FALSE
)

# Import AQI transition model performance
transition_results <- read_csv(
  "results/tables/transition_test_results.csv",
  show_col_types = FALSE
)

# Import AQI transition classification frequencies
transition_confusion <- read_csv(
  "results/tables/transition_confusion.csv",
  show_col_types = FALSE
)

# Import PM2.5 regression model performance
pm25_results <- read_csv(
  "results/tables/pm25_test_results.csv",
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

# Create tracked figures directory
dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save episode persistence performance visualization
ggsave(
  "results/figures/episode_performance.png",
  plot = episode_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Save classification threshold comparison
ggsave(
  "results/figures/threshold_comparison.png",
  plot = threshold_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Save AQI transition performance visualization
ggsave(
  "results/figures/transition_performance.png",
  plot = transition_plot,
  width = 9,
  height = 5,
  dpi = 300
)

# Save AQI transition prediction confusion matrix
ggsave(
  "results/figures/transition_confusion.png",
  plot = confusion_plot,
  width = 9,
  height = 7,
  dpi = 300
)

# Save PM2.5 prediction performance visualization
ggsave(
  "results/figures/pm25_performance.png",
  plot = pm25_plot,
  width = 9,
  height = 7,
  dpi = 300
)