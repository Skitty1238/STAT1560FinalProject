## Project Overview

This project investigates air quality patterns across U.S. metropolitan and micropolitan areas from 2010 to 2020 and evaluates whether historical air quality and local wind conditions can be used to predict future pollution patterns.

Using daily air quality and meteorological data from the U.S. Environmental Protection Agency (EPA), the project examines three main areas:

- **Elevated AQI episodes:** Compares national air quality trends and the frequency, duration, and severity of elevated AQI episodes across geographic regions and seasons. Historical probability models and logistic regression models are used to predict whether ongoing episodes will continue into the following day.
- **AQI category transitions:** Examines daily transitions between AQI categories and evaluates whether national, regional, and seasonal transition probabilities can improve next-day AQI category predictions relative to a persistence baseline.
- **Wind and PM2.5 concentrations:** Compares PM2.5 concentrations across wind speeds, wind directions, seasons, and monitoring locations. Linear regression models are used to evaluate whether incorporating wind measurements improves next-day PM2.5 predictions.

The project combines descriptive statistical analyses and visualizations with predictive modeling. Predictive performance is evaluated using chronologically separated training (2010–2017), validation (2018), and testing (2019–2020) datasets.

## Required Packages

The project uses these R packages: `tidyverse` (includes `dplyr`, `tidyr`, `ggplot2`, `readr`, and `stringr`), `lubridate`, and `testthat`.

Install them once:

```r
install.packages(c("tidyverse", "lubridate", "testthat"))
```

The execution and testing scripts load the required packages themselves, so users do not need to load them beforehand.

## Data

The project uses three publicly available datasets from the [EPA AirData website](https://aqs.epa.gov/aqsweb/airdata/download_files.html#Daily). All three datasets cover the years 2010–2020 (inclusive).

The raw and cleaned datasets are **not** included in this repository due to their size.

Download and extract the annual ZIP files for the following datasets:

| Dataset | Annual ZIP filename | Destination folder |
|---|---|---|
| Daily AQI by CBSA | `daily_aqi_by_cbsa_YYYY.zip` | `data/raw_aqi/` |
| PM2.5 FRM/FEM Mass (88101) | `daily_88101_YYYY.zip` | `data/raw_pm25/` |
| Daily Wind | `daily_WIND_YYYY.zip` | `data/raw_wind/` |

Replace `YYYY` with each year from 2010 through 2020. There should be 11 CSV files in each raw data folder (33 files in total).

The data folder should have the following structure:

```text
data/
├── raw_aqi/
├── raw_pm25/
├── raw_wind/
└── cleaned/
```

### Daily AQI Data

The raw AQI files should contain the following columns:

| Column | Description |
|---|---|
| `CBSA` | Core Based Statistical Area name |
| `CBSA Code` | Unique CBSA identifier |
| `Date` | Observation date |
| `AQI` | Daily Air Quality Index |
| `Category` | AQI category |
| `Defining Parameter` | Pollutant determining the reported AQI |
| `Defining Site` | Monitoring site determining the reported AQI |
| `Number of Sites Reporting` | Number of reporting monitoring sites |

The functions in `data_cleaning_aqi.R` combine annual datasets, standardize column names and data types, assign geographic regions, and create additional variables for year, season, and elevated AQI status.

The resulting cleaned dataset is saved to:

```text
data/cleaned/aqi_clean.csv
```

### Daily PM2.5 and Wind Data

Both datasets should contain the following columns:

| Column(s) | Description |
|---|---|
| `CBSA Name` | Associated Core Based Statistical Area |
| `Date Local` | Local observation date |
| `State Code`, `County Code`, `Site Num` | Monitoring site identifiers |
| `POC` | Parameter occurrence code identifying a measurement occurrence at a site |
| `Parameter Code` | Code identifying the measured pollutant or meteorological variable |
| `Sample Duration` | Measurement sampling duration |
| `Event Type` | Exceptional event classification |
| `Observation Percent` | Percentage of expected observations recorded |
| `Arithmetic Mean` | Daily mean measurement |
| `Units of Measure` | Measurement units |

The PM2.5 dataset must additionally contain `State Name`, `County Name`, `Latitude`, and `Longitude` for geographic information.

The functions in `data_cleaning_pm25_wind.R` standardize monitoring site identifiers, filter eligible observations, aggregate measurements by monitoring site and date, and combine PM2.5 and wind observations. California is selected for the regional analysis, and additional geographic, temporal, and wind-related variables are created.

The resulting cleaned dataset is saved to:

```text
data/cleaned/california_pm25_wind.csv
```

### Data Assumptions and Analytical Decisions

**AQI analysis:**

- Elevated AQI is defined as AQI > 50.
- Elevated AQI episodes consist of one or more consecutive elevated days within the same CBSA.
- Missing calendar dates interrupt episodes and are excluded when calculating consecutive-day transitions.
- Episodes are assigned to the year and season in which they begin.
- CBSAs are assigned to U.S. Census regions based on their first listed state abbreviation. Territories are retained but excluded from comparisons between the four Census regions.
- Extreme AQI values are retained, and missing daily observations are not imputed.
- Episode frequencies are normalized per 100 observed CBSA-days to account for differences in observation coverage.
- Comparisons of CBSAs with the longest mean episode durations are restricted to CBSAs with at least 3,000 observed days.

**PM2.5 and wind analysis:**

- PM2.5 and wind measurements must have at least 75% observation completeness and satisfy the applicable parameter, measurement, and exceptional event criteria.
- Wind speeds are converted from knots to meters per second (m/s). Wind directions are aggregated using vector components to account for their circular nature.
- PM2.5 and wind observations are matched by monitoring site and calendar date.
- Elevated PM2.5 concentrations are defined as concentrations exceeding 35 µg/m³.
- Observations without corresponding wind measurements are excluded from wind-related descriptive analyses.
- Wind directions are classified into eight compass directions, and wind speeds are grouped into four ranges: 0–1, 1–2, 2–3, and 3+ m/s (lower bounds inclusive and upper bounds exclusive).
- Monitoring site comparisons use the 10 sites with the greatest number of matched observations and retain site-direction combinations with at least 30 observations.

## Running the Tests

Open the project's main folder in R, then run:

```r
testthat::test_file("tests/test_summarization.R")
testthat::test_file("tests/test_data_cleaning.R")
testthat::test_file("tests/test_predictions.R")
```

These tests use small artificial datasets with known expected outputs. They check that:

- **Summarization:** AQI episodes, category transition probabilities, and PM2.5 summary statistics match manual calculations, including cases involving missing dates, missing observations, and threshold values.
- **Data cleaning:** PM2.5 and wind measurements are correctly filtered, standardized, aggregated, and matched across monitoring sites and dates.
- **Prediction:** Lagged predictors, next-day outcomes, chronological data partitions, prediction probabilities, and performance metrics are correctly calculated.
- **End-to-end AQI analysis:** Data cleaning, summarization, and visualization functions work together on a small artificial dataset.

After running the full analysis, run the additional integration tests:

```r
testthat::test_file("tests/test_pipeline.R")
```

These tests use the actual cleaned datasets and generated outputs to verify data consistency, chronological partitions, expected result files, and predictive performance calculations.
## Running the Analysis

Open the project's main folder in R. After downloading the required datasets and installing the required packages, run:

```r
dir.create("data/cleaned", recursive = TRUE, showWarnings = FALSE)

source("run_data_cleaning.R")
source("run_prediction_analysis.R")
source("run_summarization.R")
```

The execution scripts perform the following tasks:

| Script | Description |
|---|---|
| `run_data_cleaning.R` | Imports and prepares the national AQI dataset |
| `run_data_cleaning_pm25_wind.R` | Imports, prepares, and combines the California PM2.5 and wind datasets |
| `run_summarization.R` | Generates descriptive statistics and exploratory visualizations |
| `run_predict_aqi.R` | Fits and evaluates AQI episode persistence and category transition models |
| `run_predict_pm25.R` | Fits and evaluates next-day PM2.5 regression models |
| `run_visualize_predictions.R` | Generates predictive performance visualizations |

The `run_prediction_analysis.R` script executes the PM2.5 and wind data preparation, AQI prediction, PM2.5 prediction, and predictive visualization scripts in sequence. The cleaned national AQI dataset must be generated beforehand.

The function definition files are separate from the execution scripts, allowing individual functions to be tested and reused without running the full analysis.

## Predictive Modeling Decisions and Assumptions

**Model preparation and evaluation:**

- Observations are partitioned chronologically into training (2010–2017), validation (2018), and testing (2019–2020) datasets.
- Final models are fitted using the combined training and validation datasets and evaluated using the testing dataset.
- Dataset partitions are determined by the date being predicted rather than the date of the predictor observation.
- Previous-day predictors and next-day outcomes are constructed only when observations occur on consecutive calendar dates within the same CBSA or monitoring site.
- Predictions use information available through the current observation date.

**AQI episode persistence:**

- Episode persistence predictions are restricted to observations where current AQI exceeds 50.
- Episode duration is calculated using consecutive elevated days observed through the current date.
- The historical baseline estimates continuation probability using the proportion of historical elevated observations followed by another elevated day.
- The basic logistic regression model uses current AQI, while the expanded model additionally incorporates episode duration, season, region, and defining pollutant.
- Classification thresholds between 0.30 and 0.90 are evaluated using the validation dataset. The threshold maximizing balanced accuracy is selected for testing.
- Model performance is evaluated using accuracy, sensitivity, specificity, balanced accuracy, and Brier scores.

**AQI category transitions:**

- The persistence baseline predicts that the following day's AQI category will equal the current category.
- The national transition model predicts the most probable next-day category based on historical national transition probabilities.
- The regional and seasonal transition model additionally accounts for geographic region and season.
- National transition probabilities and persistence predictions are used as fallbacks when relevant historical transitions are unavailable.
- Model performance is evaluated using classification accuracy and confusion matrices.

**PM2.5 prediction:**

- The persistence baseline predicts that the following day's PM2.5 concentration will equal the current concentration.
- The historical pollution regression model uses current and previous-day PM2.5 concentrations and season.
- The wind-enhanced regression model additionally incorporates current wind speed and northward and eastward wind components.
- Observations with missing required predictors or outcomes are excluded. All models are evaluated using the same observations.
- Model performance is evaluated using mean absolute error (MAE) and root mean squared error (RMSE).

## Output Files

The execution scripts save summary tables and visualizations to:

```text
results/
├── tables/
└── figures/
```

### Summarization Tables

| File | Description |
|---|---|
| `annual_summary.csv` | Annual national AQI statistics |
| `regional_seasonal_summary.csv` | Regional and seasonal AQI statistics |
| `pollutant_seasonal_summary.csv` | Seasonal distributions of defining pollutants |
| `episode_summary.csv` | Individual elevated AQI episode characteristics |
| `regional_episode_summary.csv` | Regional and seasonal episode statistics |
| `cbsa_episode_summary.csv` | CBSA-level episode statistics |
| `aqi_transitions.csv` | National AQI category transition probabilities |
| `regional_transitions.csv` | Regional AQI category transition probabilities |
| `seasonal_transitions.csv` | Seasonal AQI category transition probabilities |
| `wind_speed_summary.csv` | PM2.5 statistics across wind speed ranges |
| `wind_direction_summary.csv` | PM2.5 statistics across wind directions |
| `seasonal_wind_summary.csv` | Seasonal PM2.5 and wind statistics |
| `site_wind_summary.csv` | Monitoring-site PM2.5 and wind statistics |

### Prediction Tables

| File | Description |
|---|---|
| `episode_validation_results.csv` | Episode persistence validation performance |
| `episode_test_results.csv` | Episode persistence testing performance |
| `episode_threshold_results.csv` | Validation performance across classification thresholds |
| `episode_optimized_test_results.csv` | Testing performance using the optimized threshold |
| `transition_validation_results.csv` | AQI category prediction validation performance |
| `transition_test_results.csv` | AQI category prediction testing performance |
| `transition_confusion.csv` | Observed and predicted AQI category counts |
| `pm25_validation_results.csv` | PM2.5 prediction validation performance |
| `pm25_test_results.csv` | PM2.5 prediction testing performance |
| `pm25_wind_improvement.csv` | Percentage reduction in prediction error from incorporating wind predictors |

Individual PM2.5 validation and testing predictions are saved locally in `data/results/` and are not included in the repository.

### Summarization Figures

| File(s) | Description |
|---|---|
| `annual_aqi.png`, `annual_elevated.png` | National annual AQI trends |
| `regional_seasonal.png`, `seasonal_pollutants.png` | Regional and seasonal air quality patterns |
| `episode_duration.png`, `regional_episodes.png`, `cbsa_episodes.png` | Elevated AQI episode characteristics |
| `aqi_transitions.png`, `regional_transitions.png`, `seasonal_transitions.png` | National, regional, and seasonal AQI category transitions |
| `wind_speed.png`, `wind_direction.png` | Relationships between wind conditions and PM2.5 concentrations |
| `seasonal_wind.png`, `site_wind.png` | Seasonal and monitoring-site comparisons of wind conditions and PM2.5 concentrations |

### Prediction Figures

| File | Description |
|---|---|
| `episode_performance.png` | Brier scores across episode persistence models |
| `threshold_comparison.png` | Classification performance using default and optimized thresholds |
| `transition_performance.png` | AQI category prediction accuracy across models |
| `transition_confusion.png` | Confusion matrix for the regional and seasonal transition model |
| `pm25_performance.png` | MAE and RMSE across PM2.5 prediction models |

The summary tables and figures are included in the repository so users can examine the results without downloading the raw datasets or running the full analysis.

## Results and Interpretation

### National AQI Patterns

- The proportion of elevated AQI observations decreased from 42.5% in 2010 to 29.6% in 2020.
- Elevated AQI was most prevalent in summer across three of the four geographic regions. The South experienced the highest proportion of elevated observations in summer (47.8%).
- Elevated AQI episodes had a mean duration of 3.26 days and a median duration of two days.
- AQI category transitions generally occurred between identical or nearby categories, although transition probabilities varied across regions and seasons.

### AQI Episode Persistence

The expanded logistic regression model achieved a Brier score of 0.202, compared with 0.206 for the basic logistic regression model and 0.223 for the historical baseline.
The default classification threshold resulted in high sensitivity but low specificity. Increasing the threshold from 0.50 to 0.69 improved balanced accuracy from 50.8% to 64.0% on the testing dataset, improving the identification of ending episodes at the expense of sensitivity to continuing episodes.

### AQI Category Prediction

The regional and seasonal transition model achieved a testing accuracy of 78.56%, compared with 78.53% for the national transition model and 78.41% for the persistence baseline.
The relatively small improvements over the persistence baseline suggest that current AQI categories provide substantial predictive information. However, prediction performance varied across AQI categories, with the model performing poorly for certain less common categories.

### Wind and PM2.5 Concentrations

Mean PM2.5 concentrations decreased with increasing wind speed across all four seasons. Relationships between wind direction and PM2.5 concentrations varied across monitoring locations.
The wind-enhanced regression model achieved the lowest MAE (3.698 µg/m³) and RMSE (10.645 µg/m³). However, incorporating wind predictors reduced MAE by only 0.336% and RMSE by 0.087% relative to the historical pollution regression model.
These results suggest that although wind conditions are associated with observed PM2.5 concentrations, they provide limited additional predictive information beyond historical pollution concentrations and season under the models considered.

## Limitations

- Missing observations and unequal monitoring coverage may affect geographic comparisons and prediction performance.
- Extreme AQI observations may influence logistic regression estimates.
- Overall classification accuracy may obscure differences in predictive performance across less common AQI categories.
- The regional PM2.5 and wind analysis is restricted to California, limiting the generalizability of these findings.
- Associations between wind conditions and PM2.5 concentrations do not establish causal relationships.
- Additional variables, including temperature, precipitation, wildfire activity, and emissions, may improve predictive performance.


## Acknowledgments

The data used in this project were obtained from the U.S. Environmental Protection Agency's AirData website.