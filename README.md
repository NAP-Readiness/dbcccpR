dbcccpR: A Toolbox for Analyzing Climate Projections in Sudan
The dbcccpR package provides a suite of tools for visualizing, analyzing, and comparing the Downscaled and Bias-Corrected Climate Change Projections (DBCCCP) dataset for Sudan. It is designed to empower State-Level Technical Committees, researchers, and decision-makers with actionable insights into future climate trends at the local level.

Features
Spatial Visualization: Plot meteorological stations on a map of Sudan and its individual states.

Time Series Analysis: Generate and visualize descriptive statistics and trends for each station, scenario, and time period.

Statistical Summaries: Perform descriptive statistics (mean, median, standard deviation) for individual or multiple stations.

Scenario Comparison: Compare climate variables across RCP 4.5, RCP 8.5, and the Historical baseline (1971-2000).

Usability: Includes a curated set of functions to streamline data exploration, aggregation, and analysis.

Installation
This package is currently a development version. You can install it directly from GitHub using the devtools package.

# Install devtools if you haven't already
# install.packages("devtools")
devtools::install_github("YourGitHubUsername/dbcccpR")

Setup and Dependencies
To use this package, you must have the following data files:

DBCCCP Dataset: The full dataset of 2,640 CSV files (daily, monthly, annual) organized by state and station as described in the report.

Sudan Shapefile (.shp): A shapefile for Sudan and its states is required for all mapping functionalities. This can be obtained from publicly available sources (e.g., humanitarian data exchange, natural earth data). The package expects the shapefile to be named sudan_states.shp in your working directory.

Usage
1. Visualizing Meteorological Stations
The plot_stations_on_map() function allows you to visualize all 44 meteorological stations on a map of Sudan.

library(dbcccpR)

# Load the Sudan shapefile (replace with your file path)
sudan_sf <- sf::st_read("path/to/sudan_states.shp")

# Plot all stations on the Sudan map
plot_stations_on_map(sudan_sf)

# Plot stations for a specific state (e.g., "North Kordofan")
plot_state_stations(sudan_sf, "North Kordofan")

2. Time Series Plotting
This function plots the monthly time series for a specified station and scenario.

# Example: Plot monthly precipitation for "KSL" station under RCP 8.5, 2061-2080
plot_monthly_ts(
  station_id = "KSL",
  scenario = "RCP_85",
  time_period = "2061_2080",
  variable = "Precipitation_mm"
)

3. Descriptive Statistics
The summarize_station() function provides a quick statistical overview of the data.

# Example: Summarize Tmax for "KRM" station under RCP 4.5, 2021-2040
summary_stats <- summarize_station(
  station_id = "KRM",
  scenario = "RCP_45",
  time_period = "2021_2040",
  variable = "Tmax_C"
)
print(summary_stats)

4. Scenario Comparison
The compare_scenarios() function helps visualize differences between climate scenarios.

# Compare average monthly precipitation between historical and future scenarios for a station
compare_scenarios(
  station_id = "GDF",
  variable = "Precipitation_mm",
  scenarios = c("Historical", "RCP_45", "RCP_85"),
  periods = c("1971_2000", "2021_2040", "2061_2080")
)

Contributing
We welcome contributions! Please feel free to open an issue or submit a pull request with new features or bug fixes.

Citation
Please cite the original dataset report as outlined in the provided documentation when using these tools.
