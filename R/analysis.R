# ==============================================================================
# R/analysis.R - Analysis functions
# ==============================================================================
cat('
#\' DBCCCP Data Summary
#\'
#\' Generate descriptive statistics for DBCCCP climate data.
#\'
#\' @param data Data frame. Climate data from DBCCCP dataset
#\' @param group_by Character vector. Variables to group by for summary statistics
#\'
#\' @return Data frame with summary statistics
#\' @export
#\'
#\' @importFrom dplyr %>% group_by summarise across where
#\' @importFrom lubridate year
dbcccp_summary <- function(data, group_by = c("station_id", "scenario", "period")) {
  
  if (!"date" %in% names(data) && "Date" %in% names(data)) {
    data$date <- data$Date
  }
  
  # Add year column if date exists
  if ("date" %in% names(data)) {
    data$year <- lubridate::year(as.Date(data$date))
  }
  
  # Identify numeric climate variables
  climate_vars <- names(data)[sapply(data, is.numeric)]
  climate_vars <- climate_vars[!climate_vars %in% c("year")]
  
  if (length(climate_vars) == 0) {
    stop("No numeric climate variables found in the data")
  }
  
  # Group and summarize
  summary_data <- data %>%
    dplyr::group_by(across(all_of(group_by))) %>%
    dplyr::summarise(
      across(all_of(climate_vars), 
             list(
               mean = ~mean(.x, na.rm = TRUE),
               min = ~min(.x, na.rm = TRUE),
               max = ~max(.x, na.rm = TRUE),
               sd = ~sd(.x, na.rm = TRUE),
               median = ~median(.x, na.rm = TRUE)
             ),
             .names = "{.col}_{.fn}"),
      count = n(),
      .groups = "drop"
    )
  
  return(summary_data)
}

#\' Compare Climate Scenarios
#\'
#\' Compare climate projections across different scenarios and time periods.
#\'
#\' @param data_list List. Output from load_dbcccp_data()
#\' @param station_ids Character vector. Station IDs to compare
#\' @param variable Character. Climate variable to compare
#\' @param aggregate_by Character. Aggregation level ("annual", "monthly", "seasonal")
#\'
#\' @return Data frame with comparison results
#\' @export
#\'
#\' @importFrom dplyr %>% bind_rows filter mutate group_by summarise
#\' @importFrom lubridate year month
compare_scenarios <- function(data_list, station_ids, variable = "Combined", 
                            aggregate_by = "annual") {
  
  # Extract relevant data
  comparison_data <- list()
  
  for (key in names(data_list)) {
    data <- data_list[[key]]
    if (data$station_id[1] %in% station_ids && data$variable[1] == variable) {
      comparison_data[[key]] <- data
    }
  }
  
  if (length(comparison_data) == 0) {
    stop("No matching data found for the specified criteria")
  }
  
  # Combine all data
  combined_data <- dplyr::bind_rows(comparison_data)
  
  # Ensure date column exists
  if (!"date" %in% names(combined_data) && "Date" %in% names(combined_data)) {
    combined_data$date <- combined_data$Date
  }
  
  if ("date" %in% names(combined_data)) {
    combined_data$date <- as.Date(combined_data$date)
    combined_data$year <- lubridate::year(combined_data$date)
    combined_data$month <- lubridate::month(combined_data$date)
  }
  
  # Aggregate data based on the specified level
  if (aggregate_by == "annual") {
    aggregated_data <- combined_data %>%
      dplyr::group_by(station_id, station_name, state, scenario, period, year) %>%
      dplyr::summarise(
        across(where(is.numeric) & !matches("year|month"), 
               list(mean = ~mean(.x, na.rm = TRUE), sum = ~sum(.x, na.rm = TRUE)),
               .names = "{.col}_{.fn}"),
        .groups = "drop"
      )
  } else if (aggregate_by == "monthly") {
    aggregated_data <- combined_data %>%
      dplyr::group_by(station_id, station_name, state, scenario, period, year, month) %>%
      dplyr::summarise(
        across(where(is.numeric) & !matches("year|month"), 
               list(mean = ~mean(.x, na.rm = TRUE), sum = ~sum(.x, na.rm = TRUE)),
               .names = "{.col}_{.fn}"),
        .groups = "drop"
      )
  } else {
    aggregated_data <- combined_data
  }
  
  return(aggregated_data)
}

#\' Validate DBCCCP Files
#\'
#\' Validate the structure and content of DBCCCP dataset files.
#\'
#\' @param data_path Character. Path to the DBCCCP dataset directory
#\' @param sample_size Integer. Number of files to validate (default: 10)
#\'
#\' @return List with validation results
#\' @export
validate_dbcccp_files <- function(data_path, sample_size = 10) {
  
  validation_results <- list(
    valid_files = 0,
    invalid_files = 0,
    errors = character(),
    warnings = character()
  )
  
  # Get all CSV files
  csv_files <- list.files(data_path, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
  
  if (length(csv_files) == 0) {
    validation_results$errors <- "No CSV files found in the specified directory"
    return(validation_results)
  }
  
  # Sample files for validation
  if (length(csv_files) > sample_size) {
    csv_files <- sample(csv_files, sample_size)
  }
  
  for (file_path in csv_files) {
    tryCatch({
      # Read file
      data <- readr::read_csv(file_path, show_col_types = FALSE)
      
      # Check for required columns
      required_cols <- c("date", "Date")
      if (!any(required_cols %in% names(data))) {
        validation_results$errors <- c(validation_results$errors,
                                     paste("Missing date column in:", basename(file_path)))
        validation_results$invalid_files <- validation_results$invalid_files + 1
        next
      }
      
      # Check data types
      numeric_cols <- names(data)[sapply(data, is.numeric)]
      if (length(numeric_cols) == 0) {
        validation_results$warnings <- c(validation_results$warnings,
                                       paste("No numeric columns in:", basename(file_path)))
      }
      
      # Check for reasonable ranges
      if ("Tmin" %in% names(data)) {
        if (any(data$Tmin < -20 | data$Tmin > 50, na.rm = TRUE)) {
          validation_results$warnings <- c(validation_results$warnings,
                                         paste("Suspicious Tmin values in:", basename(file_path)))
        }
      }
      
      if ("Tmax" %in% names(data)) {
        if (any(data$Tmax < -10 | data$Tmax > 60, na.rm = TRUE)) {
          validation_results$warnings <- c(validation_results$warnings,
                                         paste("Suspicious Tmax values in:", basename(file_path)))
        }
      }
      
      if ("Rainfall" %in% names(data)) {
        if (any(data$Rainfall < 0, na.rm = TRUE)) {
          validation_results$errors <- c(validation_results$errors,
                                       paste("Negative rainfall values in:", basename(file_path)))
          validation_results$invalid_files <- validation_results$invalid_files + 1
          next
        }
      }
      
      validation_results$valid_files <- validation_results$valid_files + 1
      
    }, error = function(e) {
      validation_results$errors <- c(validation_results$errors,
                                   paste("Error reading:", basename(file_path), "-", e$message))
      validation_results$invalid_files <- validation_results$invalid_files + 1
    })
  }
  
  return(validation_results)
}
', file = "R/analysis.R")
