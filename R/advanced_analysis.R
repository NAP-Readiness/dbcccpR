#------------------------------------------------------------------------------#
#' Plot Climate Trends
#'
#' Create time series plots showing climate trends for specified stations, scenarios,
#' and time periods. Supports Historical (1971), mid-term (2021-2050), and 
#' long-term (2051-2080) projections for RCP 4.5 and RCP 8.5 scenarios.
#'
#' @param data Data frame. Climate data with columns: date, station_id, scenario, variable values
#' @param variable Character. Climate variable to plot (e.g., "temperature", "precipitation")
#' @param station_ids Character vector. Station IDs to include (NULL for all stations)
#' @param time_periods Character vector. Time periods to include: "Historical", "Mid-term", "Long-term" (NULL for all)
#' @param scenarios Character vector. Scenarios to include: "Historical", "RCP4.5", "RCP8.5" (NULL for all)
#' @param facet_by Character. Primary faceting variable ("station_id", "scenario", "time_period", "none")
#' @param facet_by2 Character. Secondary faceting variable for grid layout (NULL for single faceting)
#' @param smooth Logical. Whether to add smooth trend line (default: TRUE)
#' @param smooth_method Character. Smoothing method ("loess", "lm", "gam") (default: "loess")
#' @param color_by Character. Variable to color lines by ("scenario", "time_period", "station_id")
#' @param show_points Logical. Whether to show individual data points (default: FALSE)
#'
#' @return ggplot object
#' @export
#'
#' @importFrom ggplot2 ggplot aes geom_line geom_point geom_smooth facet_wrap facet_grid labs theme_minimal scale_color_manual scale_color_viridis_d
#' @importFrom dplyr filter %>% mutate case_when
#' @importFrom stringr str_to_title str_replace_all
#' @importFrom lubridate year
#'
#' @examples
#' # Plot temperature trends for specific stations
#' plot_climate_trends(data, "temperature", station_ids = c("ST001", "ST002"))
#' 
#' # Plot precipitation by scenario and time period
#' plot_climate_trends(data, "precipitation", facet_by = "scenario", facet_by2 = "time_period")
plot_climate_trends <- function(data, 
                                variable,
                                station_id = NULL,
                                period = NULL,
                                scenarios = NULL,
                                facet_by = "scenario", 
                                facet_by2 = NULL,
                                smooth = TRUE,
                                smooth_method = "loess",
                                color_by = "scenario",
                                show_points = FALSE) {
  
  # Input validation
  if (missing(data) || missing(variable)) {
    stop("Both 'data' and 'variable' arguments are required")
  }
  
  if (!is.data.frame(data)) {
    stop("'data' must be a data frame")
  }
  
  # Ensure date column exists and is properly formatted
  if (!"date" %in% names(data) && "Date" %in% names(data)) {
    data$date <- as.Date(data$Date)
  } else if ("date" %in% names(data)) {
    data$date <- as.Date(data$date)
  } else {
    stop("Date column not found in data. Expected 'date' or 'Date' column.")
  }
  
  # Validate required columns
  required_cols <- c("date", "station_id", "scenario", variable)
  missing_cols <- required_cols[!required_cols %in% names(data)]
  if (length(missing_cols) > 0) {
    stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
  }
  
  # Create time_period column if it doesn't exist
  if (!"time_period" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        year = lubridate::year(date),
        time_period = dplyr::case_when(
          scenario == "Historical" & year <= 2000 ~ "Historical",
          year >= 2021 & year <= 2050 ~ "Mid-term",
          year >= 2051 & year <= 2080 ~ "Long-term",
          TRUE ~ "Other"
        )
      )
  }
  
  # Filter data based on parameters
  if (!is.null(station_id)) {
    if (!all(station_id %in% data$station_id)) {
      missing_stations <- station_id[!station_id %in% data$station_id]
      warning(paste("Some station IDs not found in data:", paste(missing_stations, collapse = ", ")))
    }
    data <- data %>% dplyr::filter(station_id %in% station_id)
  }
  
  if (!is.null(period)) {
    valid_periods <- c("Historical", "Mid-term", "Long-term")
    invalid_periods <- period[!period %in% valid_periods]
    if (length(invalid_periods) > 0) {
      stop(paste("Invalid time periods:", paste(invalid_periods, collapse = ", "), 
                 "\nValid periods are:", paste(valid_periods, collapse = ", ")))
    }
    data <- data %>% dplyr::filter(time_period %in% period)
  }
  
  if (!is.null(scenarios)) {
    if (!all(scenarios %in% data$scenario)) {
      missing_scenarios <- scenarios[!scenarios %in% data$scenario]
      warning(paste("Some scenarios not found in data:", paste(missing_scenarios, collapse = ", ")))
    }
    data <- data %>% dplyr::filter(scenario %in% scenarios)
  }
  
  # Check if data is empty after filtering
  if (nrow(data) == 0) {
    stop("No data remaining after filtering. Please check your filter parameters.")
  }
  
  # Validate color_by variable
  if (!color_by %in% names(data)) {
    stop(paste("Color variable", color_by, "not found in data"))
  }
  
  # Create custom color palette
  if (color_by == "scenario") {
    n_scenarios <- length(unique(data$scenario))
    if (n_scenarios <= 3) {
      color_palette <- c("Historical" = "#2E86C1", "RCP4.5" = "#F39C12", "RCP8.5" = "#E74C3C")
    } else {
      color_palette <- NULL
    }
  } else if (color_by == "time_period") {
    color_palette <- c("Historical" = "#2E86C1", "Mid-term" = "#F39C12", "Long-term" = "#E74C3C")
  } else {
    color_palette <- NULL
  }
  
  # Create base plot
  p <- ggplot2::ggplot(data, ggplot2::aes(x = date, y = .data[[variable]], color = .data[[color_by]]))
  
  # Add points if requested
  if (show_points) {
    p <- p + ggplot2::geom_point(alpha = 0.4, size = 0.8)
  }
  
  # Add lines
  p <- p + ggplot2::geom_line(alpha = 0.7, size = 0.6)
  
  # Apply color scale
  if (!is.null(color_palette)) {
    p <- p + ggplot2::scale_color_manual(values = color_palette, name = stringr::str_to_title(stringr::str_replace_all(color_by, "_", " ")))
  } else {
    p <- p + ggplot2::scale_color_viridis_d(name = stringr::str_to_title(stringr::str_replace_all(color_by, "_", " ")))
  }
  
  # Add smooth trend line if requested
  if (smooth) {
    p <- p + ggplot2::geom_smooth(
      method = smooth_method, 
      se = TRUE, 
      alpha = 0.2, 
      size = 1.2,
      span = if(smooth_method == "loess") 0.8 else NULL
    )
  }
  
  # Add labels
  p <- p + ggplot2::labs(
    title = paste("Climate Trends:", stringr::str_to_title(stringr::str_replace_all(variable, "_", " "))),
    subtitle = paste("Stations:", 
                     if(is.null(station_id)) "All" else paste(station_id, collapse = ", "),
                     "| Periods:",
                     if(is.null(period)) "All" else paste(period, collapse = ", ")),
    x = "Date",
    y = stringr::str_to_title(stringr::str_replace_all(variable, "_", " ")),
    caption = paste("Smoothing method:", ifelse(smooth, smooth_method, "None"))
  )
  
  # Apply theme
  p <- p + ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 10, color = "gray60"),
      plot.caption = ggplot2::element_text(size = 8, color = "gray60"),
      strip.text = ggplot2::element_text(face = "bold", size = 10),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
  
  # Add faceting
  if (facet_by != "none" && !is.null(facet_by2)) {
    # Grid faceting
    if (facet_by %in% names(data) && facet_by2 %in% names(data)) {
      p <- p + ggplot2::facet_grid(
        as.formula(paste(facet_by, "~", facet_by2)),
        scales = "free_y",
        labeller = ggplot2::labeller(
          .default = function(x) stringr::str_to_title(stringr::str_replace_all(x, "_", " "))
        )
      )
    }
  } else if (facet_by != "none" && facet_by %in% names(data)) {
    # Single faceting
    facet_labels <- list()
    if (facet_by == "station_id") {
      facet_labels[[facet_by]] <- function(x) paste("Station", x)
    } else {
      facet_labels[[facet_by]] <- function(x) stringr::str_to_title(stringr::str_replace_all(x, "_", " "))
    }
    
    p <- p + ggplot2::facet_wrap(
      as.formula(paste("~", facet_by)), 
      scales = "free_y",
      labeller = do.call(ggplot2::labeller, facet_labels)
    )
  }
  
  return(p)
}

#------------------------------------------------------------------------------#
#' Plot Climate Trends Summary
#'
#' Create a comprehensive summary plot showing trends across multiple dimensions.
#'
#' @param data Data frame. Climate data
#' @param variable Character. Climate variable to plot
#' @param summary_type Character. Type of summary ("by_period", "by_scenario", "by_station")
#'
#' @return ggplot object
#' @export
plot_climate_trends_summary <- function(data, variable, summary_type = "by_period") {
  
  if (summary_type == "by_period") {
    return(plot_climate_trends(data, variable, facet_by = "time_period", facet_by2 = "scenario", color_by = "scenario"))
  } else if (summary_type == "by_scenario") {
    return(plot_climate_trends(data, variable, facet_by = "scenario", facet_by2 = "station_id", color_by = "time_period"))
  } else if (summary_type == "by_station") {
    return(plot_climate_trends(data, variable, facet_by = "station_id", facet_by2 = "time_period", color_by = "scenario"))
  } else {
    stop("Invalid summary_type. Choose from: 'by_period', 'by_scenario', 'by_station'")
  }
}

#------------------------------------------------------------------------------#
#' Plot Climate Change Anomalies
#'
#' Create plots showing climate change anomalies relative to historical baseline.
#'
#' @param data Data frame. Climate data
#' @param variable Character. Climate variable to plot
#' @param baseline_period Character. Baseline period for anomalies ("Historical")
#' @param station_ids Character vector. Station IDs to include (NULL for all)
#'
#' @return ggplot object
#' @export
plot_climate_anomalies <- function(data, variable, baseline_period = "Historical", station_ids = NULL) {
  
  # Filter data if station_ids specified
  if (!is.null(station_ids)) {
    data <- data %>% dplyr::filter(station_id %in% station_ids)
  }
  
  # Create time_period column if needed
  if (!"time_period" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        year = lubridate::year(date),
        time_period = dplyr::case_when(
          scenario == "Historical" & year <= 2000 ~ "Historical",
          year >= 2021 & year <= 2050 ~ "Mid-term",
          year >= 2051 & year <= 2080 ~ "Long-term",
          TRUE ~ "Other"
        )
      )
  }
  
  # Calculate baseline (historical mean by station)
  baseline <- data %>%
    dplyr::filter(time_period == baseline_period) %>%
    dplyr::group_by(station_id) %>%
    dplyr::summarise(baseline_mean = mean(.data[[variable]], na.rm = TRUE), .groups = "drop")
  
  # Calculate anomalies
  data_with_anomalies <- data %>%
    dplyr::left_join(baseline, by = "station_id") %>%
    dplyr::mutate(anomaly = .data[[variable]] - baseline_mean)
  
  # Create plot
  p <- ggplot2::ggplot(data_with_anomalies, ggplot2::aes(x = date, y = anomaly, color = scenario)) +
    ggplot2::geom_line(alpha = 0.7, size = 0.6) +
    ggplot2::geom_smooth(method = "loess", se = TRUE, alpha = 0.2, size = 1.2) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "black", alpha = 0.5) +
    ggplot2::scale_color_manual(values = c("Historical" = "#2E86C1", "RCP4.5" = "#F39C12", "RCP8.5" = "#E74C3C")) +
    ggplot2::labs(
      title = paste("Climate Anomalies:", stringr::str_to_title(stringr::str_replace_all(variable, "_", " "))),
      subtitle = paste("Relative to", baseline_period, "baseline"),
      x = "Date",
      y = paste("Anomaly in", stringr::str_to_title(stringr::str_replace_all(variable, "_", " "))),
      color = "Scenario"
    ) +
    ggplot2::facet_wrap(~time_period, scales = "free_x") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 10, color = "gray60"),
      strip.text = ggplot2::element_text(face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
  
  return(p)
}