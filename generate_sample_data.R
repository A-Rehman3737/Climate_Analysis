# ============================================================================
# Climate Data Analysis System - Sample Data Generator
# ============================================================================
# Purpose: Generate realistic climate data for testing and demonstration
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(data.table)
library(lubridate)

# Generate comprehensive climate data
generate_climate_data <- function(
    start_date = Sys.Date() - 365 * 5,
    end_date = Sys.Date(),
    stations = 10,
    include_anomalies = TRUE) {

  cat("Generating climate data...\n")
  cat("Period:", as.character(start_date), "to", as.character(end_date), "\n")
  cat("Stations:", stations, "\n")

  # Generate dates
  dates <- seq(start_date, end_date, by = "day")
  n_days <- length(dates)

  # Initialize data frame
  all_data <- data.frame()

  for (station_num in 1:stations) {
    station_id <- paste0("ST", sprintf("%03d", station_num))

    # Station location (random coordinates)
    latitude <- runif(1, min = -60, max = 60)
    longitude <- runif(1, min = -180, max = 180)

    # Base climate parameters (vary by location)
    base_temp <- 15 + (30 - abs(latitude)) * 0.5 # Warmer near equator
    temp_amplitude <- 10 - abs(latitude) * 0.15 # Less seasonal variation near equator

    # Generate temperature with seasonal pattern
    day_of_year <- yday(dates)
    seasonal_pattern <- temp_amplitude * sin((day_of_year - 80) * 2 * pi / 365)

    # Add long-term warming trend (climate change)
    years_elapsed <- as.numeric(difftime(dates, start_date, units = "days")) / 365
    warming_trend <- years_elapsed * 0.02 # 0.02°C per year

    # Temperature with noise
    temperature <- base_temp + seasonal_pattern + warming_trend + rnorm(n_days, 0, 2)

    # Humidity (inversely related to temperature)
    base_humidity <- 60
    humidity <- base_humidity + rnorm(n_days, 0, 10) - (temperature - base_temp) * 0.5
    humidity <- pmax(pmin(humidity, 100), 0) # Constrain to 0-100%

    # Pressure (slightly related to temperature)
    base_pressure <- 1013
    pressure <- base_pressure + rnorm(n_days, 0, 8) - (temperature - base_temp) * 0.3

    # Wind speed (exponential distribution)
    wind_speed <- rexp(n_days, rate = 0.1)
    wind_speed <- pmin(wind_speed, 120) # Cap at 120 km/h

    # Rainfall (mixture of zeros and exponential)
    rain_probability <- 0.3
    rainfall <- ifelse(runif(n_days) < rain_probability, rexp(n_days, rate = 0.1), 0)
    rainfall <- pmin(rainfall, 200) # Cap at 200mm

    # Solar radiation (W/m²)
    solar_radiation <- 500 + 300 * sin((day_of_year - 80) * 2 * pi / 365) + rnorm(n_days, 0, 50)
    solar_radiation <- pmax(solar_radiation, 0)

    # CO2 levels (increasing trend)
    co2_baseline <- 400
    co2_trend <- years_elapsed * 2.5 # 2.5 ppm per year
    co2_levels <- co2_baseline + co2_trend + rnorm(n_days, 0, 5)

    # Create station data
    station_data <- data.frame(
      date = dates,
      station_id = station_id,
      latitude = latitude,
      longitude = longitude,
      temperature = round(temperature, 2),
      humidity = round(humidity, 2),
      pressure = round(pressure, 2),
      wind_speed = round(wind_speed, 2),
      rainfall = round(rainfall, 2),
      solar_radiation = round(solar_radiation, 2),
      co2_levels = round(co2_levels, 2)
    )

    # Add extreme events / anomalies
    if (include_anomalies) {
      # Heat waves (5-10 consecutive days of high temperature)
      n_heatwaves <- rpois(1, lambda = 2)
      for (hw in seq_len(n_heatwaves)) {
        start_idx <- sample(1:(n_days - 10), 1)
        duration <- sample(5:10, 1)
        station_data$temperature[start_idx:(start_idx + duration)] <-
          station_data$temperature[start_idx:(start_idx + duration)] + runif(1, 8, 15)
      }

      # Cold snaps
      n_coldsnaps <- rpois(1, lambda = 2)
      for (cs in seq_len(n_coldsnaps)) {
        start_idx <- sample(1:(n_days - 7), 1)
        duration <- sample(3:7, 1)
        station_data$temperature[start_idx:(start_idx + duration)] <-
          station_data$temperature[start_idx:(start_idx + duration)] - runif(1, 8, 12)
      }

      # Heavy rainfall events
      n_storms <- rpois(1, lambda = 3)
      for (storm in seq_len(n_storms)) {
        storm_idx <- sample(1:n_days, 1)
        station_data$rainfall[storm_idx] <- runif(1, 80, 150)
        station_data$wind_speed[storm_idx] <- runif(1, 50, 100)
      }
    }

    all_data <- rbind(all_data, station_data)
  }

  # Add some missing values (realistic data quality issues)
  missing_rate <- 0.02
  for (col in c("temperature", "humidity", "pressure", "wind_speed")) {
    n_missing <- floor(nrow(all_data) * missing_rate)
    missing_indices <- sample(1:nrow(all_data), n_missing)
    all_data[[col]][missing_indices] <- NA
  }

  cat("Generated", nrow(all_data), "records\n")

  return(all_data)
}

# Generate satellite imagery metadata
generate_satellite_data <- function(n_records = 100) {
  cat("Generating satellite data metadata...\n")

  satellite_data <- data.frame(
    timestamp = seq(Sys.time() - days(n_records), Sys.time(), length.out = n_records),
    satellite_id = sample(paste0("SAT-", 1:5), n_records, replace = TRUE),
    latitude = runif(n_records, -60, 60),
    longitude = runif(n_records, -180, 180),
    cloud_cover = runif(n_records, 0, 100),
    land_surface_temp = rnorm(n_records, 25, 10),
    vegetation_index = runif(n_records, 0, 1),
    snow_cover = rbinom(n_records, 1, 0.1) * runif(n_records, 0, 100),
    sea_surface_temp = rnorm(n_records, 18, 5)
  )

  cat("Generated", n_records, "satellite records\n")
  return(satellite_data)
}

# Generate sensor network data
generate_sensor_data <- function(n_records = 500) {
  cat("Generating IoT sensor data...\n")

  sensor_data <- data.frame(
    timestamp = seq(Sys.time() - hours(n_records), Sys.time(), length.out = n_records),
    sensor_id = sample(paste0("SENSOR-", 1:20), n_records, replace = TRUE),
    temperature = rnorm(n_records, 22, 5),
    humidity = runif(n_records, 30, 90),
    air_quality_index = sample(1:500, n_records, replace = TRUE),
    particulate_matter = rexp(n_records, rate = 0.05),
    battery_level = runif(n_records, 20, 100),
    signal_strength = sample(-90:-30, n_records, replace = TRUE)
  )

  cat("Generated", n_records, "sensor records\n")
  return(sensor_data)
}

# Save generated data
save_sample_data <- function() {
  cat(paste(rep("=", 70), collapse = ""), "\n")
  cat("GENERATING SAMPLE CLIMATE DATA\n")
  cat(paste(rep("=", 70), collapse = ""), "\n\n")

  # Generate main climate data (5 years, 10 stations)
  climate_data <- generate_climate_data(
    start_date = Sys.Date() - 365 * 5,
    end_date = Sys.Date(),
    stations = 10,
    include_anomalies = TRUE
  )

  # Save to CSV
  fwrite(climate_data, "data/raw/historical/climate_data_5years.csv")
  cat("Saved: data/raw/historical/climate_data_5years.csv\n\n")

  # Generate recent data (last year, detailed)
  recent_data <- generate_climate_data(
    start_date = Sys.Date() - 365,
    end_date = Sys.Date(),
    stations = 15,
    include_anomalies = TRUE
  )

  fwrite(recent_data, "data/raw/weather_stations/recent_weather_data.csv")
  cat("Saved: data/raw/weather_stations/recent_weather_data.csv\n\n")

  # Generate satellite data
  satellite_data <- generate_satellite_data(n_records = 200)
  fwrite(satellite_data, "data/raw/satellite/satellite_observations.csv")
  cat("Saved: data/raw/satellite/satellite_observations.csv\n\n")

  # Generate sensor data
  sensor_data <- generate_sensor_data(n_records = 1000)
  fwrite(sensor_data, "data/raw/sensors/iot_sensor_data.csv")
  cat("Saved: data/raw/sensors/iot_sensor_data.csv\n\n")

  # Generate summary
  cat(paste(rep("=", 70), collapse = ""), "\n")
  cat("DATA GENERATION SUMMARY\n")
  cat(paste(rep("=", 70), collapse = ""), "\n")
  cat("Main Climate Data:", nrow(climate_data), "records\n")
  cat("Recent Weather Data:", nrow(recent_data), "records\n")
  cat("Satellite Data:", nrow(satellite_data), "records\n")
  cat("Sensor Data:", nrow(sensor_data), "records\n")
  cat("Total:", nrow(climate_data) + nrow(recent_data) + nrow(satellite_data) + nrow(sensor_data), "records\n")
  cat(paste(rep("=", 70), collapse = ""), "\n\n")

  cat("Sample data generation completed successfully!\n")
}

# Run if executed directly
if (!interactive()) {
  save_sample_data()
}

cat("Sample data generator loaded successfully.\n")
cat("Run save_sample_data() to generate sample datasets.\n")
