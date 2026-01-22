# ============================================================================
# Climate Data Analysis System - Visualization Module
# ============================================================================
# Purpose: Create interactive visualizations and dashboards
# Libraries: ggplot2, plotly, leaflet for maps
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(ggplot2)
library(plotly)
library(leaflet)
library(dplyr)
library(tidyr)
library(lubridate)
library(RColorBrewer)
library(gridExtra)

# Initialize visualization settings
init_visualization <- function() {
  # Set default theme
  theme_set(theme_minimal())

  # Create output directory
  if (!dir.exists("output/visualizations")) {
    dir.create("output/visualizations", recursive = TRUE)
  }

  cat("Visualization module initialized.\n")
}

# Temperature time series plot
plot_temperature_timeseries <- function(data, interactive = TRUE) {
  cat("Creating temperature time series plot\n")

  if (!all(c("date", "temperature") %in% names(data))) {
    stop("Data must contain 'date' and 'temperature' columns")
  }

  # Base plot
  p <- ggplot(data, aes(x = date, y = temperature)) +
    geom_line(color = "#E74C3C", size = 0.8) +
    geom_smooth(method = "loess", color = "#3498DB", se = TRUE, alpha = 0.2) +
    labs(
      title = "Temperature Time Series Analysis",
      subtitle = paste("Period:", min(data$date), "to", max(data$date)),
      x = "Date",
      y = "Temperature (°C)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 12)
    )

  if (interactive) {
    p <- ggplotly(p, tooltip = c("x", "y"))
  }

  return(p)
}

# Climate anomaly heatmap
plot_anomaly_heatmap <- function(data) {
  cat("Creating climate anomaly heatmap\n")

  if (!all(c("date", "temperature_anomaly") %in% names(data))) {
    stop("Data must contain 'date' and 'temperature_anomaly' columns")
  }

  # Prepare data
  data$year <- year(data$date)
  data$month <- month(data$date, label = TRUE)

  heatmap_data <- data %>%
    group_by(year, month) %>%
    summarise(avg_anomaly = mean(temperature_anomaly, na.rm = TRUE), .groups = "drop")

  # Create heatmap
  p <- ggplot(heatmap_data, aes(x = month, y = as.factor(year), fill = avg_anomaly)) +
    geom_tile(color = "white") +
    scale_fill_gradient2(
      low = "#3498DB",
      mid = "white",
      high = "#E74C3C",
      midpoint = 0,
      name = "Anomaly (°C)"
    ) +
    labs(
      title = "Temperature Anomaly Heatmap",
      subtitle = "Monthly temperature deviations from baseline",
      x = "Month",
      y = "Year"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )

  return(p)
}

# Multi-variable comparison plot
plot_multi_variable <- function(data) {
  cat("Creating multi-variable comparison plot\n")

  if (!all(c("date", "temperature", "humidity", "pressure") %in% names(data))) {
    stop("Data must contain date, temperature, humidity, and pressure columns")
  }

  # Normalize variables for comparison
  data_normalized <- data %>%
    mutate(
      temp_norm = (temperature - mean(temperature, na.rm = TRUE)) / sd(temperature, na.rm = TRUE),
      humidity_norm = (humidity - mean(humidity, na.rm = TRUE)) / sd(humidity, na.rm = TRUE),
      pressure_norm = (pressure - mean(pressure, na.rm = TRUE)) / sd(pressure, na.rm = TRUE)
    )

  # Reshape for plotting
  plot_data <- data_normalized %>%
    select(date, temp_norm, humidity_norm, pressure_norm) %>%
    pivot_longer(
      cols = -date,
      names_to = "variable",
      values_to = "normalized_value"
    )

  # Create plot
  p <- ggplot(plot_data, aes(x = date, y = normalized_value, color = variable)) +
    geom_line(size = 0.7) +
    scale_color_manual(
      values = c("#E74C3C", "#3498DB", "#2ECC71"),
      labels = c("Temperature", "Humidity", "Pressure")
    ) +
    labs(
      title = "Multi-Variable Climate Analysis",
      subtitle = "Normalized values for comparison",
      x = "Date",
      y = "Normalized Value",
      color = "Variable"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "bottom"
    )

  return(ggplotly(p))
}

# Extreme events visualization
plot_extreme_events <- function(data, event_data) {
  cat("Creating extreme events visualization\n")

  p <- ggplot() +
    geom_line(data = data, aes(x = date, y = temperature), color = "gray70", size = 0.5) +
    geom_point(
      data = event_data,
      aes(x = date, y = temperature, color = event_type, shape = event_type),
      size = 3,
      alpha = 0.7
    ) +
    scale_color_manual(
      values = c(
        "Extreme Heat" = "#E74C3C",
        "Extreme Cold" = "#3498DB",
        "Heavy Rainfall" = "#9B59B6"
      )
    ) +
    labs(
      title = "Extreme Weather Events Detection",
      subtitle = "Identified anomalous climate events",
      x = "Date",
      y = "Temperature (°C)",
      color = "Event Type",
      shape = "Event Type"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "bottom"
    )

  return(ggplotly(p))
}

# Climate trend visualization with confidence intervals
plot_climate_trend <- function(data, trend_predictions) {
  cat("Creating climate trend visualization\n")

  p <- ggplot() +
    geom_line(data = data, aes(x = date, y = temperature), color = "gray60", alpha = 0.5) +
    geom_smooth(data = data, aes(x = date, y = temperature), method = "lm", color = "#E74C3C", se = TRUE) +
    labs(
      title = "Long-term Climate Trend Analysis",
      subtitle = "Historical temperature data with linear trend",
      x = "Date",
      y = "Temperature (°C)"
    ) +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 16))

  return(p)
}

# Seasonal pattern plot
plot_seasonal_patterns <- function(data) {
  cat("Creating seasonal pattern visualization\n")

  if (!"month" %in% names(data)) {
    data$month <- month(data$date, label = TRUE)
  }

  seasonal_summary <- data %>%
    group_by(month) %>%
    summarise(
      mean_temp = mean(temperature, na.rm = TRUE),
      sd_temp = sd(temperature, na.rm = TRUE),
      min_temp = min(temperature, na.rm = TRUE),
      max_temp = max(temperature, na.rm = TRUE),
      .groups = "drop"
    )

  p <- ggplot(seasonal_summary, aes(x = month)) +
    geom_ribbon(aes(ymin = min_temp, ymax = max_temp), fill = "#3498DB", alpha = 0.2) +
    geom_ribbon(aes(ymin = mean_temp - sd_temp, ymax = mean_temp + sd_temp), fill = "#3498DB", alpha = 0.4) +
    geom_line(aes(y = mean_temp, group = 1), color = "#E74C3C", size = 1.2) +
    geom_point(aes(y = mean_temp), color = "#E74C3C", size = 3) +
    labs(
      title = "Seasonal Temperature Patterns",
      subtitle = "Monthly averages with variability ranges",
      x = "Month",
      y = "Temperature (°C)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )

  return(p)
}

# Distribution plots
plot_distributions <- function(data) {
  cat("Creating distribution plots\n")

  # Temperature distribution
  p1 <- ggplot(data, aes(x = temperature)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "#E74C3C", alpha = 0.7) +
    geom_density(color = "#2C3E50", size = 1) +
    labs(title = "Temperature Distribution", x = "Temperature (°C)", y = "Density") +
    theme_minimal()

  # Humidity distribution
  p2 <- ggplot(data, aes(x = humidity)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "#3498DB", alpha = 0.7) +
    geom_density(color = "#2C3E50", size = 1) +
    labs(title = "Humidity Distribution", x = "Humidity (%)", y = "Density") +
    theme_minimal()

  # Pressure distribution
  p3 <- ggplot(data, aes(x = pressure)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "#2ECC71", alpha = 0.7) +
    geom_density(color = "#2C3E50", size = 1) +
    labs(title = "Pressure Distribution", x = "Pressure (hPa)", y = "Density") +
    theme_minimal()

  # Combine plots
  combined <- grid.arrange(p1, p2, p3, ncol = 2)

  return(combined)
}

# Correlation heatmap
plot_correlation_heatmap <- function(correlation_matrix) {
  cat("Creating correlation heatmap\n")

  # Convert matrix to long format
  cor_data <- as.data.frame(as.table(correlation_matrix))
  names(cor_data) <- c("Var1", "Var2", "Correlation")

  p <- ggplot(cor_data, aes(x = Var1, y = Var2, fill = Correlation)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(Correlation, 2)), size = 3) +
    scale_fill_gradient2(
      low = "#3498DB",
      mid = "white",
      high = "#E74C3C",
      midpoint = 0,
      limit = c(-1, 1)
    ) +
    labs(
      title = "Climate Variables Correlation Matrix",
      x = "",
      y = ""
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )

  return(p)
}

# Forecast visualization
plot_forecast <- function(actual_data, forecast_data) {
  cat("Creating forecast visualization\n")

  # Combine actual and forecast
  plot_data <- data.frame(
    date = c(actual_data$date, forecast_data$date),
    value = c(actual_data$temperature, forecast_data$forecast),
    type = c(rep("Actual", nrow(actual_data)), rep("Forecast", nrow(forecast_data))),
    lower = c(rep(NA, nrow(actual_data)), forecast_data$lower),
    upper = c(rep(NA, nrow(actual_data)), forecast_data$upper)
  )

  p <- ggplot(plot_data, aes(x = date, y = value, color = type)) +
    geom_line(size = 1) +
    geom_ribbon(
      aes(ymin = lower, ymax = upper),
      alpha = 0.2,
      fill = "#3498DB",
      color = NA
    ) +
    scale_color_manual(values = c("Actual" = "#2C3E50", "Forecast" = "#E74C3C")) +
    labs(
      title = "Temperature Forecast",
      subtitle = "Actual values and future predictions with confidence intervals",
      x = "Date",
      y = "Temperature (°C)",
      color = ""
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      legend.position = "bottom"
    )

  return(ggplotly(p))
}

# Geographic map visualization
plot_geographic_map <- function(station_data) {
  cat("Creating geographic map\n")

  if (!all(c("latitude", "longitude", "avg_temperature") %in% names(station_data))) {
    stop("Data must contain latitude, longitude, and avg_temperature columns")
  }

  # Create color palette
  pal <- colorNumeric(
    palette = c("#3498DB", "#F39C12", "#E74C3C"),
    domain = station_data$avg_temperature
  )

  # Create leaflet map
  map <- leaflet(station_data) %>%
    addTiles() %>%
    addCircleMarkers(
      lng = ~longitude,
      lat = ~latitude,
      radius = 8,
      color = ~pal(avg_temperature),
      fillOpacity = 0.8,
      popup = ~paste0(
        "<b>Station:</b> ", station_id, "<br>",
        "<b>Temperature:</b> ", round(avg_temperature, 2), "°C<br>",
        "<b>Humidity:</b> ", round(avg_humidity, 2), "%"
      )
    ) %>%
    addLegend(
      position = "bottomright",
      pal = pal,
      values = ~avg_temperature,
      title = "Avg Temperature (°C)"
    )

  return(map)
}

# Dashboard summary statistics
create_summary_dashboard <- function(data) {
  cat("Creating summary statistics dashboard\n")

  summary_stats <- data.frame(
    Metric = c(
      "Total Records",
      "Date Range",
      "Avg Temperature",
      "Max Temperature",
      "Min Temperature",
      "Avg Humidity",
      "Avg Pressure"
    ),
    Value = c(
      nrow(data),
      paste(min(data$date), "to", max(data$date)),
      paste(round(mean(data$temperature, na.rm = TRUE), 2), "°C"),
      paste(round(max(data$temperature, na.rm = TRUE), 2), "°C"),
      paste(round(min(data$temperature, na.rm = TRUE), 2), "°C"),
      paste(round(mean(data$humidity, na.rm = TRUE), 2), "%"),
      paste(round(mean(data$pressure, na.rm = TRUE), 2), "hPa")
    )
  )

  return(summary_stats)
}

# Export visualization
save_visualization <- function(plot, filename, width = 10, height = 6) {
  output_path <- file.path("output/visualizations", filename)

  ggsave(output_path, plot, width = width, height = height, dpi = 300)

  cat("Visualization saved to:", output_path, "\n")
}

# Create comprehensive dashboard
create_comprehensive_dashboard <- function(data) {
  cat("Creating comprehensive climate dashboard\n")

  # Multiple visualizations
  plots <- list()

  plots$timeseries <- plot_temperature_timeseries(data, interactive = FALSE)
  plots$seasonal <- plot_seasonal_patterns(data)
  plots$distributions <- plot_distributions(data)

  # Combine into dashboard
  dashboard <- grid.arrange(
    plots$timeseries,
    plots$seasonal,
    ncol = 1
  )

  return(dashboard)
}

cat("Visualization module loaded successfully.\n")
