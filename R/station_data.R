# ==============================================================================
# R/station_data.R - Core data loading functions
# ==============================================================================
cat('
#\' Load DBCCCP Dataset
#\'
#\' Load climate projection data from the DBCCCP dataset for specified stations,
#\' scenarios, and time periods.
#\'
#\' @param data_path Character. Path to the DBCCCP dataset directory
#\' @param stations Character vector. Station IDs to load (default: all stations)
#\' @param scenarios Character vector. Scenarios to load ("Historical", "RCP45", "RCP85")
#\' @param periods Character vector. Time periods ("1971-2000", "2021-2050", "2051-2080")
#\' @param variables Character vector. Variables to load ("Tmin", "Tmax", "Rainfall", "Combined")
#\' @param resolution Character. Temporal resolution ("daily", "monthly", "annual")
#\'
#\' @return A list containing the loaded data for each combination
#\' @export
#\'
#\' @examples
#\' \\dontrun{
#\' data <- load_dbcccp_data(
#\'   data_path = "/path/to/dbcccp",
#\'   stations = c("KHA", "PSD"),
#\'   scenarios = c("RCP45", "RCP85"),
#\'   periods = c("2021-2050", "2051-2080")
#\' )
#\' }
load_dbcccp_data <- function(data_path, 
                           stations = NULL, 
                           scenarios = c("Historical", "RCP45", "RCP85"),
                           periods = c("1971-2000", "2021-2050", "2051-2080"),
                           variables = c("Combined"),
                           resolution = "daily") {
  
  # Station metadata
  station_info <- get_station_info()
  
  if (is.null(stations)) {
    stations <- station_info$station_id
  }
  
  # Initialize results list
  results <- list()
  
  for (scenario in scenarios) {
    for (period in periods) {
      # Skip invalid combinations
      if (scenario == "Historical" && period != "1971-2000") next
      if (scenario != "Historical" && period == "1971-2000") next
      
      scenario_dir <- switch(scenario,
        "Historical" = "Historical_1971-2000",
        "RCP45" = paste0("RCP45_", period),
        "RCP85" = paste0("RCP85_", period)
      )
      
      for (station in stations) {
        station_row <- station_info[station_info$station_id == station, ]
        if (nrow(station_row) == 0) next
        
        state_name <- station_row$state
        
        for (variable in variables) {
          file_pattern <- paste0("NAP-Readiness_", gsub(" ", "", state_name), 
                               "_", station, "_", variable, "_",
                               ifelse(scenario == "Historical", "Historical", 
                                     paste0(toupper(gsub("RCP", "", scenario)), "_", period)),
                               "_v1.csv")
          
          file_path <- file.path(data_path, scenario_dir, state_name, file_pattern)
          
          if (file.exists(file_path)) {
            tryCatch({
              data <- readr::read_csv(file_path, show_col_types = FALSE)
              
              # Add metadata
              data$station_id <- station
              data$station_name <- station_row$station_name
              data$state <- state_name
              data$scenario <- scenario
              data$period <- period
              data$variable <- variable
              
              # Store in results
              key <- paste(station, scenario, period, variable, sep = "_")
              results[[key]] <- data
              
            }, error = function(e) {
              warning(paste("Could not load file:", file_path, "Error:", e$message))
            })
          }
        }
      }
    }
  }
  
  return(results)
}

#\' Get Station Information
#\'
#\' Returns metadata for all 44 meteorological stations in the DBCCCP dataset.
#\'
#\' @return A data frame with station metadata
#\' @export
get_station_info <- function() {
  data.frame(
    station_id = c("WHF", "DNG", "KRM", "Marwi", "ABH", "Barber", "ATB", "HDB", "SHN",
                   "PSD", "Sahilia", "KSL", "HLG", "Khashm Elgrba", "GDF", "Subag",
                   "KHA", "SHB", "Khartoum2", "Elrawakeib", "Khartoum1", "Bahri", "WSN",
                   "WMD", "SNR", "UBN", "ABN", "DUM", "KST", "Kenana", "DMZ", "OBD",
                   "NHD", "BNS", "KDG", "RSH", "AbuGibaha", "FSH", "EDN", "Gawazut",
                   "ZNG", "GEN", "NYL", "Nyala Rsearch Center"),
    station_name = c("Wadi Halfa", "Dongola", "Karima", "Marwi", "Abu Hamad", "Barber",
                     "Atbara", "Hudaieba", "Shendi", "Port Sudan", "Sahilia", "Kassala",
                     "Halfa El Gadida", "Khashm Elgrba", "Gedarif", "Subag", "Khartoum",
                     "Shambat", "Khartoum2", "Elrawakeib", "Khartoum1", "University of Bahri",
                     "Wadi Seidna", "Wad Medani", "Sennar", "Um Benein", "Abu Naama",
                     "Ed Duiem", "Kosti", "Kenana", "Ed Damazine", "El Obied", "En Nahoud",
                     "Babanousa", "Kadoglei", "Rashad", "AbuGibaha", "El Fasher", "Ed Daien",
                     "Gawazut", "Zalengie", "El Geniena", "Nyala", "Nyala Rsearch Center"),
    state = c("Northern", "Northern", "Northern", "Northern",
              "River Nile", "River Nile", "River Nile", "River Nile", "River Nile",
              "Red Sea", "Red Sea", "Kassala", "Kassala", "Kassala",
              "Al Qadarif", "Al Qadarif", "Khartoum", "Khartoum", "Khartoum", "Khartoum",
              "Khartoum", "Khartoum", "Khartoum", "Al Jazirah", "Sennar", "Sennar", "Sennar",
              "White Nile", "White Nile", "White Nile", "Blue Nile",
              "North Kurdufan", "West Kurdufan", "West Kurdufan", "South Kurdufan",
              "South Kurdufan", "South Kurdufan", "North Darfur", "East Darfur", "East Darfur",
              "Central Darfur", "West Darfur", "South Darfur", "South Darfur"),
    longitude = c(31.483, 30.483, 31.85, 32.4, 33.317, 33.98, 33.967, 33.56, 33.26,
                  37.217, 37.229, 36.4, 35.6, 35.88, 35.4, 34.8, 32.55, 32.32, 32.55,
                  32.53, 32.55, 33.32, 32.85, 33.483, 33.617, 33.57, 34.133, 32.333,
                  32.667, 32.25, 34.383, 30.233, 28.433, 27.817, 29.717, 31.05, 31.22,
                  25.333, 26.2, 26.45, 23.48, 22.45, 24.883, 25.48),
    latitude = c(21.817, 19.167, 18.55, 18.73, 19.533, 18.03, 17.7, 17.34, 16.42,
                 19.583, 19.605, 15.467, 15.317, 14.93, 14.033, 15.3, 15.6, 15.4, 15.6,
                 15.58, 15.6, 16.25, 16.37, 14.4, 13.55, 13.04, 12.733, 14, 13.167,
                 15.48, 11.783, 13.167, 12.7, 11.333, 11, 11.867, 11.47, 13.617, 11.75,
                 11.47, 11.98, 13.483, 12.05, 12.03),
    stringsAsFactors = FALSE
  )
}

#\' Get Station Data
#\'
#\' Extract data for a specific station from loaded DBCCCP data.
#\'
#\' @param data_list List. Output from load_dbcccp_data()
#\' @param station_id Character. Station ID
#\' @param scenario Character. Climate scenario
#\' @param period Character. Time period
#\' @param variable Character. Climate variable
#\'
#\' @return Data frame with station data
#\' @export
get_station_data <- function(data_list, station_id, scenario = "RCP45", 
                           period = "2021-2050", variable = "Combined") {
  key <- paste(station_id, scenario, period, variable, sep = "_")
  
  if (key %in% names(data_list)) {
    return(data_list[[key]])
  } else {
    warning(paste("Data not found for key:", key))
    return(NULL)
  }
}
', file = "R/station_data.R")