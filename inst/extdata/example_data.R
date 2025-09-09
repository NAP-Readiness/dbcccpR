# ==============================================================================
# inst/extdata/example_data.R - Example data creation script
# ==============================================================================
cat('
# Example data creation for dbcccpR package demonstrations

create_example_data <- function() {
  
  # Create sample climate data for demonstration
  set.seed(123)
  
  # Sample stations
  sample_stations <- c("WMD", "OBD", "GDF")
  
  # Date sequence
  dates <- seq(from = as.Date("2021-01-01"), to = as.Date("2050-12-31"), by = "day")
  
  example_data <- expand.grid(
    date = dates,
    station_id = sample_stations,
    scenario = c("RCP45", "RCP85"),
    stringsAsFactors = FALSE
  )
  
  # Add station metadata
  stations_info <- get_station_info()
  example_data <- merge(example_data, stations_info, by = "station_id")
  
  # Generate synthetic climate data
  example_data$Tmax <- 30 + 10 * sin(2 * pi * as.numeric(format(example_data$date, "%j")) / 365) + 
                      rnorm(nrow(example_data), 0, 3) +
                      ifelse(example_data$scenario == "RCP85", 2, 0)
  
  example_data$Tmin <- example_data$Tmax - 12 + rnorm(nrow(example_data), 0, 2)
  
  # Rainfall with seasonal pattern (more in summer months)
  example_data$month <- as.numeric(format(example_data$date, "%m"))
  rainfall_base <- ifelse(example_data$month %in% 6:9, 5, 0.5)
  example_data$Rainfall <- rpois(nrow(example_data), rainfall_base)
  
  # Add period and variable columns for consistency
  example_data$period <- "2021-2050"
  example_data$variable <- "Combined"
  
  return(example_data)
}

# Save example data
if (!dir.exists("inst/extdata")) {
  dir.create("inst/extdata", recursive = TRUE)
}

example_data <- create_example_data()
write.csv(example_data, "inst/extdata/example_climate_data.csv", row.names = FALSE)

cat("Example data created successfully!\\n")
', file = "inst/extdata/create_example_data.R")