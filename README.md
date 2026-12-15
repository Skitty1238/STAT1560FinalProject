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