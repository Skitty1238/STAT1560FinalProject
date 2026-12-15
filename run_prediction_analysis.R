# Run PM2.5 and wind data cleaning
source("run_data_cleaning_pm25_wind.R")

# Run predictive analyses
source("run_predict_aqi.R")
source("run_predict_pm25.R")

# Generate predictive visualizations
source("run_visualize_predictions.R")