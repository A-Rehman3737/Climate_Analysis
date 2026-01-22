# ============================================================================
# Climate Data Analysis System - Data Processing Module
# ============================================================================
# Purpose: Process and analyze climate data using parallel processing
# Supports: MapReduce-style operations, data transformation, aggregation
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(data.table)
library(parallel)
library(dplyr)
library(tidyr)
library(lubridate)

# Initialize parallel processing
init_parallel_processing <- function(cores = NULL) {
  if (is.null(cores)) {
    cores <- max(1, detectCores() - 1)
  }

  cat("Initializing parallel processing with", cores, "cores\n")
  return(cores)
}

# MapReduce-style data processing
climate_map_reduce <- function(data, map_func, reduce_func, num_cores = NULL) {
  if (is.null(num_cores)) {
    num_cores <- init_parallel_processing()
  }

  cat("Starting MapReduce processing with", num_cores, "cores\n")

  # Split data into chunks for parallel processing
  data_chunks <- split(data, cut(seq_nrow(data), num_cores, labels = FALSE))

  # Map phase - parallel processing
  cl <- makeCluster(num_cores)
  clusterExport(cl, varlist = c("map_func"), envir = environment())

  map_results <- parLapply(cl, data_chunks, map_func)

  stopCluster(cl)

  # Reduce phase - combine results
  final_result <- reduce_func(map_results)

  cat("MapReduce processing completed\n")
  return(final_result)
}

# Clean and preprocess climate data
clean_climate_data <- function(data) {
  cat("Cleaning climate data...\n")

  original_rows <- nrow(data)

  # Convert date columns
  if ("date" %in% names(data) && !inherits(data$date, "Date")) {
    data$date <- as.Date(data$date)
  }

  # Handle missing values
  numeric_cols <- names(data)[sapply(data, is.numeric)]

  for (col in numeric_cols) {
    # Replace missing with median
    median_val <- median(data[[col]], na.rm = TRUE)
    data[[col]][is.na(data[[col]])] <- median_val
  }

  # Remove duplicate rows
  data <- unique(data)

  # Remove outliers (values beyond 3 standard deviations)
  for (col in numeric_cols) {
    mean_val <- mean(data[[col]], na.rm = TRUE)
    sd_val <- sd(data[[col]], na.rm = TRUE)

    data[[col]][data[[col]] < (mean_val - 3 * sd_val)] <- mean_val - 3 * sd_val
    data[[col]][data[[col]] > (mean_val + 3 * sd_val)] <- mean_val + 3 * sd_val
  }

  cleaned_rows <- nrow(data)
  cat("Cleaning completed:", original_rows, "->", cleaned_rows, "rows\n")

  return(data)
}

# Aggregate climate data by time period
aggregate_by_period <- function(data, period = "month", metrics = c("temperature", "humidity", "pressure")) {
  cat("Aggregating data by", period, "\n")

  if (!"date" %in% names(data)) {
    stop("Data must contain a 'date' column")
  }

  # Add period column
  data$period <- switch(period,
    "day" = as.Date(data$date),
    "week" = floor_date(data$date, "week"),
    "month" = floor_date(data$date, "month"),
    "quarter" = floor_date(data$date, "quarter"),
    "year" = floor_date(data$date, "year"),
    as.Date(data$date)
  )

  # Aggregate metrics
  aggregated <- data %>%
    group_by(period) %>%
    summarise(
      across(all_of(metrics), list(
        mean = ~ mean(.x, na.rm = TRUE),
        min = ~ min(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE)
      ), .names = "{.col}_{.fn}"),
      records_count = n(),
      .groups = "drop"
    )

  cat("Aggregation completed:", nrow(aggregated), "periods\n")
  return(as.data.frame(aggregated))
}

# Calculate climate anomalies
calculate_anomalies <- function(data, baseline_years = 30) {
  cat("Calculating climate anomalies with", baseline_years, "year baseline\n")

  if (!"date" %in% names(data) || !"temperature" %in% names(data)) {
    stop("Data must contain 'date' and 'temperature' columns")
  }

  data$year <- year(data$date)
  data$month <- month(data$date)

  # Calculate baseline (historical average)
  baseline_end <- max(data$year) - baseline_years
  baseline_data <- data[data$year <= baseline_end, ]

  baseline_avg <- baseline_data %>%
    group_by(month) %>%
    summarise(
      temp_baseline = mean(temperature, na.rm = TRUE),
      .groups = "drop"
    )

  # Merge baseline with data
  data <- data %>%
    left_join(baseline_avg, by = "month") %>%
    mutate(
      temperature_anomaly = temperature - temp_baseline
    )

  cat("Anomalies calculated successfully\n")
  return(as.data.frame(data))
}

# Identify climate patterns
identify_patterns <- function(data, window_size = 30) {
  cat("Identifying climate patterns with window size", window_size, "\n")

  if (!"date" %in% names(data)) {
    stop("Data must contain 'date' column")
  }

  # Sort by date
  data <- data[order(data$date), ]

  # Calculate moving averages
  if ("temperature" %in% names(data)) {
    data$temp_ma <- frollmean(data$temperature, window_size, align = "right")
  }

  if ("humidity" %in% names(data)) {
    data$humidity_ma <- frollmean(data$humidity, window_size, align = "right")
  }

  if ("pressure" %in% names(data)) {
    data$pressure_ma <- frollmean(data$pressure, window_size, align = "right")
  }

  # Identify trends
  if ("temperature" %in% names(data) && nrow(data) > window_size) {
    data$temp_trend <- c(
      rep(NA, window_size),
      diff(data$temp_ma, lag = window_size)
    )

    # Classify trend
    data$trend_category <- cut(
      data$temp_trend,
      breaks = c(-Inf, -0.5, 0.5, Inf),
      labels = c("Cooling", "Stable", "Warming")
    )
  }

  cat("Pattern identification completed\n")
  return(data)
}

# Detect extreme weather events
detect_extreme_events <- function(data, threshold_percentile = 0.95) {
  cat("Detecting extreme weather events at", threshold_percentile * 100, "percentile\n")

  extreme_events <- data.frame()

  # Temperature extremes
  if ("temperature" %in% names(data)) {
    temp_threshold_high <- quantile(data$temperature, threshold_percentile, na.rm = TRUE)
    temp_threshold_low <- quantile(data$temperature, 1 - threshold_percentile, na.rm = TRUE)

    extreme_temp <- data[
      data$temperature >= temp_threshold_high | data$temperature <= temp_threshold_low,
    ]
    extreme_temp$event_type <- ifelse(
      extreme_temp$temperature >= temp_threshold_high,
      "Extreme Heat", "Extreme Cold"
    )

    extreme_events <- rbind(extreme_events, extreme_temp)
  }

  # Rainfall extremes
  if ("rainfall" %in% names(data)) {
    rainfall_threshold <- quantile(data$rainfall, threshold_percentile, na.rm = TRUE)
    extreme_rain <- data[data$rainfall >= rainfall_threshold, ]
    extreme_rain$event_type <- "Heavy Rainfall"

    extreme_events <- rbind(extreme_events, extreme_rain)
  }

  # Wind extremes
  if ("wind_speed" %in% names(data)) {
    wind_threshold <- quantile(data$wind_speed, threshold_percentile, na.rm = TRUE)
    extreme_wind <- data[data$wind_speed >= wind_threshold, ]
    extreme_wind$event_type <- "High Wind"

    extreme_events <- rbind(extreme_events, extreme_wind)
  }

  cat("Detected", nrow(extreme_events), "extreme events\n")
  return(unique(extreme_events))
}

# Calculate climate indices
calculate_climate_indices <- function(data) {
  cat("Calculating climate indices\n")

  indices <- data.frame()

  if (all(c("date", "temperature") %in% names(data))) {
    # Heat Index calculation (simplified)
    if ("humidity" %in% names(data)) {
      data$heat_index <- data$temperature + 0.5555 * (6.11 * exp(5417.7530 * ((1 / 273.16) - (1 / (273.15 + data$temperature)))) * data$humidity / 100 - 10)
    }

    # Degree Days
    data$heating_degree_days <- pmax(18 - data$temperature, 0)
    data$cooling_degree_days <- pmax(data$temperature - 18, 0)

    # Monthly aggregation
    data$year_month <- floor_date(data$date, "month")

    indices <- data %>%
      group_by(year_month) %>%
      summarise(
        avg_temperature = mean(temperature, na.rm = TRUE),
        avg_humidity = mean(humidity, na.rm = TRUE),
        total_heating_dd = sum(heating_degree_days, na.rm = TRUE),
        total_cooling_dd = sum(cooling_degree_days, na.rm = TRUE),
        temp_range = max(temperature, na.rm = TRUE) - min(temperature, na.rm = TRUE),
        .groups = "drop"
      )
  }

  cat("Climate indices calculated\n")
  return(as.data.frame(indices))
}

# Spatial aggregation by region
aggregate_by_region <- function(data, region_col = "station_id") {
  cat("Aggregating data by region\n")

  if (!region_col %in% names(data)) {
    stop(paste("Column", region_col, "not found in data"))
  }

  regional_summary <- data %>%
    group_by(across(all_of(region_col))) %>%
    summarise(
      records = n(),
      avg_temperature = mean(temperature, na.rm = TRUE),
      avg_humidity = mean(humidity, na.rm = TRUE),
      avg_pressure = mean(pressure, na.rm = TRUE),
      temperature_variability = sd(temperature, na.rm = TRUE),
      .groups = "drop"
    )

  cat("Regional aggregation completed:", nrow(regional_summary), "regions\n")
  return(as.data.frame(regional_summary))
}

# Time series decomposition
decompose_climate_series <- function(data, frequency = 12) {
  cat("Decomposing climate time series\n")

  if (!"temperature" %in% names(data)) {
    stop("Data must contain 'temperature' column")
  }

  # Create time series object
  ts_data <- ts(data$temperature, frequency = frequency)

  # Decompose
  decomposed <- decompose(ts_data, type = "additive")

  result <- list(
    original = as.numeric(ts_data),
    trend = as.numeric(decomposed$trend),
    seasonal = as.numeric(decomposed$seasonal),
    random = as.numeric(decomposed$random)
  )

  cat("Time series decomposition completed\n")
  return(result)
}

# Correlation analysis
analyze_correlations <- function(data) {
  cat("Analyzing correlations between climate variables\n")

  numeric_cols <- names(data)[sapply(data, is.numeric)]
  numeric_data <- data[, numeric_cols, drop = FALSE]

  # Remove columns with no variation
  numeric_data <- numeric_data[, sapply(numeric_data, function(x) sd(x, na.rm = TRUE) > 0), drop = FALSE]

  if (ncol(numeric_data) < 2) {
    cat("Not enough numeric columns for correlation analysis\n")
    return(NULL)
  }

  correlation_matrix <- cor(numeric_data, use = "pairwise.complete.obs")

  cat("Correlation analysis completed\n")
  return(correlation_matrix)
}

# Export processed data
export_processed_data <- function(data, filename, output_dir = "data/processed") {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  output_path <- file.path(output_dir, filename)
  fwrite(data, output_path)

  cat("Data exported to:", output_path, "\n")
  return(output_path)
}

cat("Data processing module loaded successfully.\n")
