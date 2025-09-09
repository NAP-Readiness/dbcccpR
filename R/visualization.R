# ==============================================================================
# R/visualization.R - Visualization functions
# ==============================================================================

#' Plot Station Locations
#'
#' Create an interactive map showing all meteorological stations in Sudan.
#'
#' @param shapefile_path Character. Path to Sudan shapefile (SDN_adm1.shp)
#' @param interactive Logical. Whether to create an interactive map (default: TRUE)
#'
#' @return A leaflet map (interactive) or ggplot object (static)
#' @export
#'
#' @importFrom leaflet leaflet addProviderTiles addPolygons addCircleMarkers
#' @importFrom sf st_read
#' @importFrom ggplot2 ggplot aes geom_sf geom_point labs theme_minimal
plot_station_locations <- function(shapefile_path, interactive = TRUE) {
  
  # Load station information
  stations <- get_station_info()
  
  if (interactive) {
    # Create interactive leaflet map
    if (!is.null(shapefile_path) && file.exists(shapefile_path)) {
      tryCatch({
        sudan_sf <- sf::st_read(shapefile_path, quiet = TRUE)
        
        map <- leaflet::leaflet() %>%
          leaflet::addProviderTiles("OpenStreetMap") %>%
          leaflet::addPolygons(
            data = sudan_sf,
            fillOpacity = 0.1,
            color = "black",
            weight = 1
          )
      }, error = function(e) {
        warning("Could not load shapefile, creating map without boundaries")
        map <- leaflet::leaflet() %>%
          leaflet::addProviderTiles("OpenStreetMap")
      })
    } else {
      map <- leaflet::leaflet() %>%
        leaflet::addProviderTiles("OpenStreetMap")
    }
    
    map <- map %>%
      leaflet::addCircleMarkers(
        data = stations,
        lng = ~longitude,
        lat = ~latitude,
        popup = ~paste("<b>", station_name, "</b><br/>",
                       "State:", state, "<br/>",
                       "Station ID:", station_id, "<br/>",
                       "Coordinates:", paste(latitude, longitude, sep = ", ")),
        radius = 6,
        color = "red",
        fillOpacity = 0.8
      )
    
    return(map)
    
  } else {
    # Create static ggplot map
    p <- ggplot2::ggplot()
    
    if (!is.null(shapefile_path) && file.exists(shapefile_path)) {
      tryCatch({
        sudan_sf <- sf::st_read(shapefile_path, quiet = TRUE)
        p <- p + ggplot2::geom_sf(data = sudan_sf, fill = "lightgray", color = "black", alpha = 0.5)
      }, error = function(e) {
        warning("Could not load shapefile")
      })
    }
    
    p <- p +
      ggplot2::geom_point(data = stations, ggplot2::aes(x = longitude, y = latitude), 
                          color = "red", size = 2) +
      ggplot2::labs(title = "DBCCCP Meteorological Stations in Sudan",
                    x = "Longitude", y = "Latitude") +
      ggplot2::theme_minimal()
    
    return(p)
  }
}

#' Plot Stations by State
#'
#' Create maps showing meteorological stations for each state separately.
#'
#' @param shapefile_path Character. Path to Sudan shapefile (SDN_adm1.shp)
#' @param state_name Character. Specific state to plot (optional)
#' @param interactive Logical. Whether to create interactive maps (default: FALSE)
#'
#' @return List of ggplot objects (one per state) or single plot if state_name specified
#' @export
#'
#' @importFrom ggplot2 ggplot aes geom_sf geom_point labs theme_minimal facet_wrap
#' @importFrom dplyr filter
plot_stations_by_state <- function(shapefile_path, state_name = NULL, interactive = FALSE) {
  
  # Load station information
  stations <- get_station_info()
  
  if (!is.null(state_name)) {
    stations <- dplyr::filter(stations, state == state_name)
    if (nrow(stations) == 0) {
      stop(paste("No stations found for state:", state_name))
    }
  }
  
  # Load shapefile if provided
  sudan_sf <- NULL
  if (!is.null(shapefile_path) && file.exists(shapefile_path)) {
    tryCatch({
      sudan_sf <- sf::st_read(shapefile_path, quiet = TRUE)
    }, error = function(e) {
      warning("Could not load shapefile")
    })
  }
  
  if (!is.null(state_name)) {
    # Single state plot
    p <- ggplot2::ggplot()
    
    if (!is.null(sudan_sf)) {
      state_sf <- dplyr::filter(sudan_sf, NAME_1 == state_name | 
                                  stringr::str_detect(NAME_1, stringr::fixed(state_name)))
      if (nrow(state_sf) > 0) {
        p <- p + ggplot2::geom_sf(data = state_sf, fill = "lightblue", color = "black", alpha = 0.7)
      }
    }
    
    p <- p +
      ggplot2::geom_point(data = stations, ggplot2::aes(x = longitude, y = latitude), 
                          color = "red", size = 3) +
      ggplot2::labs(title = paste("Meteorological Stations in", state_name),
                    x = "Longitude", y = "Latitude") +
      ggplot2::theme_minimal()
    
    return(p)
    
  } else {
    # Multiple states - create faceted plot
    p <- ggplot2::ggplot()
    
    if (!is.null(sudan_sf)) {
      p <- p + ggplot2::geom_sf(data = sudan_sf, fill = "lightgray", color = "black", alpha = 0.5)
    }
    
    p <- p +
      ggplot2::geom_point(data = stations, ggplot2::aes(x = longitude, y = latitude, color = state), 
                          size = 2) +
      ggplot2::facet_wrap(~state, scales = "free") +
      ggplot2::labs(title = "Meteorological Stations by State",
                    x = "Longitude", y = "Latitude") +
      ggplot2::theme_minimal() +
      ggplot2::theme(legend.position = "none")
    
    return(p)
  }
}

#' Plot Climate Trends
#'
#' Create time series plots showing climate trends for specified stations and scenarios.
#'
#' @param data Data frame. Climate data
#' @param variable Character. Climate variable to plot
#' @param facet_by Character. Variable to facet by ("station_id", "scenario", "period")
#' @param smooth Logical. Whether to add smooth trend line (default: TRUE)
#'
#' @return ggplot object
#' @export
#'
#' @importFrom ggplot2 ggplot aes geom_line geom_smooth facet_wrap labs theme_minimal scale_color_viridis_d
#' @importFrom dplyr %>%
plot_climate_trends <- function(data, variable, facet_by = "scenario", smooth = TRUE) {
  
  # Ensure date column exists
  if (!"date" %in% names(data) && "Date" %in% names(data)) {
    data$date <- as.Date(data$Date)
  } else if ("date" %in% names(data)) {
    data$date <- as.Date(data$date)
  }
  
  if (!"date" %in% names(data)) {
    stop("Date column not found in data")
  }
  
  if (!variable %in% names(data)) {
    stop(paste("Variable", variable, "not found in data"))
  }
  
  # Create base plot
  p <- ggplot2::ggplot(data, ggplot2::aes(x = date, y = .data[[variable]], color = scenario)) +
    ggplot2::geom_line(alpha = 0.7, size = 0.5) +
    ggplot2::scale_color_viridis_d(name = "Scenario") +
    ggplot2::labs(
      title = paste("Climate Trends:", stringr::str_to_title(gsub("_", " ", variable))),
      x = "Date",
      y = stringr::str_to_title(gsub("_", " ", variable))
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5),
      strip.text = ggplot2::element_text(face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
  
  # Add smooth trend line if requested
  if (smooth) {
    p <- p + ggplot2::geom_smooth(method = "loess", se = TRUE, alpha = 0.3, size = 1)
  }
  
  # Add faceting based on specified variable
  if (facet_by %in% names(data)) {
    if (facet_by == "station_id") {
      p <- p + ggplot2::facet_wrap(~station_id, scales = "free_y", 
                                   labeller = ggplot2::labeller(station_id = function(x) paste("Station", x)))
    } else if (facet_by == "scenario") {
      p <- p + ggplot2::facet_wrap(~scenario, scales = "free_y")
    } else if (facet_by == "period") {
      p <- p + ggplot2::facet_wrap(~period, scales = "free_y")
    } else {
      p <- p + ggplot2::facet_wrap(as.formula(paste("~", facet_by)), scales = "free_y")
    }
  }
  
  return(p)
}

#' Plot Climate Variable Comparison
#'
#' Create comparison plots between different climate variables or scenarios.
#'
#' @param data Data frame. Climate data
#' @param x_var Character. Variable for x-axis
#' @param y_var Character. Variable for y-axis
#' @param color_by Character. Variable to color points by (default: "scenario")
#' @param facet_by Character. Variable to facet by (optional)
#'
#' @return ggplot object
#' @export
#'
#' @importFrom ggplot2 ggplot aes geom_point geom_smooth labs theme_minimal scale_color_viridis_d
plot_climate_comparison <- function(data, x_var, y_var, color_by = "scenario", facet_by = NULL) {
  
  # Validate variables exist in data
  required_vars <- c(x_var, y_var, color_by)
  missing_vars <- required_vars[!required_vars %in% names(data)]
  
  if (length(missing_vars) > 0) {
    stop(paste("Variables not found in data:", paste(missing_vars, collapse = ", ")))
  }
  
  # Create base plot
  p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[x_var]], y = .data[[y_var]], color = .data[[color_by]])) +
    ggplot2::geom_point(alpha = 0.6, size = 1) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, alpha = 0.3) +
    ggplot2::scale_color_viridis_d(name = stringr::str_to_title(gsub("_", " ", color_by))) +
    ggplot2::labs(
      title = paste("Climate Variable Comparison:", 
                    stringr::str_to_title(gsub("_", " ", y_var)), "vs", 
                    stringr::str_to_title(gsub("_", " ", x_var))),
      x = stringr::str_to_title(gsub("_", " ", x_var)),
      y = stringr::str_to_title(gsub("_", " ", y_var))
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5),
      strip.text = ggplot2::element_text(face = "bold")
    )
  
  # Add faceting if specified
  if (!is.null(facet_by) && facet_by %in% names(data)) {
    p <- p + ggplot2::facet_wrap(as.formula(paste("~", facet_by)), scales = "free")
  }
  
  return(p)
}

#' Create Climate Summary Dashboard
#'
#' Generate a multi-panel dashboard showing various climate summaries.
#'
#' @param data Data frame. Climate data
#' @param variables Character vector. Variables to include in dashboard
#' @param group_by Character. Variable to group summaries by (default: "scenario")
#'
#' @return ggplot object with multiple panels
#' @export
#'
#' @importFrom ggplot2 ggplot aes geom_boxplot geom_violin facet_wrap labs theme_minimal
#' @importFrom dplyr group_by summarise across
#' @importFrom tidyr pivot_longer
plot_climate_dashboard <- function(data, variables, group_by = "scenario") {
  
  # Validate variables exist in data
  missing_vars <- variables[!variables %in% names(data)]
  if (length(missing_vars) > 0) {
    stop(paste("Variables not found in data:", paste(missing_vars, collapse = ", ")))
  }
  
  if (!group_by %in% names(data)) {
    stop(paste("Grouping variable", group_by, "not found in data"))
  }
  
  # Prepare data for plotting
  plot_data <- data %>%
    dplyr::select(dplyr::all_of(c(group_by, variables))) %>%
    tidyr::pivot_longer(cols = dplyr::all_of(variables), 
                        names_to = "variable", 
                        values_to = "value")
  
  # Create dashboard plot
  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = .data[[group_by]], y = value, fill = .data[[group_by]])) +
    ggplot2::geom_violin(alpha = 0.7, scale = "width") +
    ggplot2::geom_boxplot(width = 0.2, alpha = 0.8, outlier.alpha = 0.3) +
    ggplot2::facet_wrap(~variable, scales = "free_y", 
                        labeller = ggplot2::labeller(variable = function(x) stringr::str_to_title(gsub("_", " ", x)))) +
    ggplot2::scale_fill_viridis_d(name = stringr::str_to_title(gsub("_", " ", group_by))) +
    ggplot2::labs(
      title = "Climate Variables Dashboard",
      x = stringr::str_to_title(gsub("_", " ", group_by)),
      y = "Value"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 16, face = "bold"),
      strip.text = ggplot2::element_text(face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      legend.position = "bottom"
    )
  
  return(p)
}