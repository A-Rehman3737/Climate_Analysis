# ============================================================================
# Climate Data Analysis System - Alert and Notification System
# ============================================================================
# Purpose: Monitor climate data and send alerts for anomalies
# Notifications: Email, Log files, Real-time alerts
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(data.table)
library(dplyr)
library(lubridate)

# Initialize alert system
init_alert_system <- function() {
  # Create alerts directory
  if (!dir.exists("logs/alerts")) {
    dir.create("logs/alerts", recursive = TRUE)
  }

  # Create alert configuration file
  alert_config <- list(
    temperature_high_threshold = 35,
    temperature_low_threshold = -10,
    humidity_high_threshold = 90,
    humidity_low_threshold = 20,
    pressure_high_threshold = 1040,
    pressure_low_threshold = 980,
    wind_speed_high_threshold = 60,
    rainfall_high_threshold = 100,
    alert_cooldown_hours = 1 # Prevent duplicate alerts
  )

  saveRDS(alert_config, "logs/alerts/alert_config.rds")

  cat("Alert system initialized with thresholds:\n")
  print(alert_config)

  return(alert_config)
}

# Load alert configuration
load_alert_config <- function() {
  config_file <- "logs/alerts/alert_config.rds"

  if (file.exists(config_file)) {
    return(readRDS(config_file))
  } else {
    return(init_alert_system())
  }
}

# Update alert thresholds
update_alert_thresholds <- function(parameter, value) {
  config <- load_alert_config()
  config[[parameter]] <- value
  saveRDS(config, "logs/alerts/alert_config.rds")

  cat("Alert threshold updated:", parameter, "=", value, "\n")
  return(config)
}

# Check for temperature alerts
check_temperature_alerts <- function(data, config = NULL) {
  if (is.null(config)) {
    config <- load_alert_config()
  }

  if (!"temperature" %in% names(data)) {
    return(data.frame())
  }

  alerts <- data.frame()

  # High temperature alerts
  high_temp <- data[data$temperature >= config$temperature_high_threshold, ]
  if (nrow(high_temp) > 0) {
    high_temp$alert_type <- "HIGH_TEMPERATURE"
    high_temp$alert_message <- paste0(
      "High temperature detected: ", round(high_temp$temperature, 2),
      "°C (Threshold: ", config$temperature_high_threshold, "°C)"
    )
    high_temp$severity <- "HIGH"
    alerts <- rbind(alerts, high_temp)
  }

  # Low temperature alerts
  low_temp <- data[data$temperature <= config$temperature_low_threshold, ]
  if (nrow(low_temp) > 0) {
    low_temp$alert_type <- "LOW_TEMPERATURE"
    low_temp$alert_message <- paste0(
      "Low temperature detected: ", round(low_temp$temperature, 2),
      "°C (Threshold: ", config$temperature_low_threshold, "°C)"
    )
    low_temp$severity <- "HIGH"
    alerts <- rbind(alerts, low_temp)
  }

  return(alerts)
}

# Check for humidity alerts
check_humidity_alerts <- function(data, config = NULL) {
  if (is.null(config)) {
    config <- load_alert_config()
  }

  if (!"humidity" %in% names(data)) {
    return(data.frame())
  }

  alerts <- data.frame()

  # High humidity alerts
  high_humidity <- data[data$humidity >= config$humidity_high_threshold, ]
  if (nrow(high_humidity) > 0) {
    high_humidity$alert_type <- "HIGH_HUMIDITY"
    high_humidity$alert_message <- paste0(
      "High humidity detected: ", round(high_humidity$humidity, 2),
      "% (Threshold: ", config$humidity_high_threshold, "%)"
    )
    high_humidity$severity <- "MEDIUM"
    alerts <- rbind(alerts, high_humidity)
  }

  # Low humidity alerts
  low_humidity <- data[data$humidity <= config$humidity_low_threshold, ]
  if (nrow(low_humidity) > 0) {
    low_humidity$alert_type <- "LOW_HUMIDITY"
    low_humidity$alert_message <- paste0(
      "Low humidity detected: ", round(low_humidity$humidity, 2),
      "% (Threshold: ", config$humidity_low_threshold, "%)"
    )
    low_humidity$severity <- "MEDIUM"
    alerts <- rbind(alerts, low_humidity)
  }

  return(alerts)
}

# Check for pressure alerts
check_pressure_alerts <- function(data, config = NULL) {
  if (is.null(config)) {
    config <- load_alert_config()
  }

  if (!"pressure" %in% names(data)) {
    return(data.frame())
  }

  alerts <- data.frame()

  # High pressure alerts
  high_pressure <- data[data$pressure >= config$pressure_high_threshold, ]
  if (nrow(high_pressure) > 0) {
    high_pressure$alert_type <- "HIGH_PRESSURE"
    high_pressure$alert_message <- paste0(
      "High pressure detected: ", round(high_pressure$pressure, 2),
      " hPa (Threshold: ", config$pressure_high_threshold, " hPa)"
    )
    high_pressure$severity <- "LOW"
    alerts <- rbind(alerts, high_pressure)
  }

  # Low pressure alerts
  low_pressure <- data[data$pressure <= config$pressure_low_threshold, ]
  if (nrow(low_pressure) > 0) {
    low_pressure$alert_type <- "LOW_PRESSURE"
    low_pressure$alert_message <- paste0(
      "Low pressure detected: ", round(low_pressure$pressure, 2),
      " hPa (Threshold: ", config$pressure_low_threshold, " hPa)"
    )
    low_pressure$severity <- "MEDIUM"
    alerts <- rbind(alerts, low_pressure)
  }

  return(alerts)
}

# Check for wind speed alerts
check_wind_alerts <- function(data, config = NULL) {
  if (is.null(config)) {
    config <- load_alert_config()
  }

  if (!"wind_speed" %in% names(data)) {
    return(data.frame())
  }

  alerts <- data.frame()

  # High wind speed alerts
  high_wind <- data[data$wind_speed >= config$wind_speed_high_threshold, ]
  if (nrow(high_wind) > 0) {
    high_wind$alert_type <- "HIGH_WIND_SPEED"
    high_wind$alert_message <- paste0(
      "High wind speed detected: ", round(high_wind$wind_speed, 2),
      " km/h (Threshold: ", config$wind_speed_high_threshold, " km/h)"
    )
    high_wind$severity <- "HIGH"
    alerts <- rbind(alerts, high_wind)
  }

  return(alerts)
}

# Check for rainfall alerts
check_rainfall_alerts <- function(data, config = NULL) {
  if (is.null(config)) {
    config <- load_alert_config()
  }

  if (!"rainfall" %in% names(data)) {
    return(data.frame())
  }

  alerts <- data.frame()

  # Heavy rainfall alerts
  heavy_rain <- data[data$rainfall >= config$rainfall_high_threshold, ]
  if (nrow(heavy_rain) > 0) {
    heavy_rain$alert_type <- "HEAVY_RAINFALL"
    heavy_rain$alert_message <- paste0(
      "Heavy rainfall detected: ", round(heavy_rain$rainfall, 2),
      " mm (Threshold: ", config$rainfall_high_threshold, " mm)"
    )
    heavy_rain$severity <- "HIGH"
    alerts <- rbind(alerts, heavy_rain)
  }

  return(alerts)
}

# Comprehensive alert check
check_all_alerts <- function(data) {
  cat("Checking all alert conditions...\n")

  config <- load_alert_config()

  all_alerts <- data.frame()

  # Check each alert type
  temp_alerts <- check_temperature_alerts(data, config)
  humidity_alerts <- check_humidity_alerts(data, config)
  pressure_alerts <- check_pressure_alerts(data, config)
  wind_alerts <- check_wind_alerts(data, config)
  rainfall_alerts <- check_rainfall_alerts(data, config)

  # Combine all alerts
  all_alerts <- rbind(
    temp_alerts,
    humidity_alerts,
    pressure_alerts,
    wind_alerts,
    rainfall_alerts
  )

  if (nrow(all_alerts) > 0) {
    all_alerts$alert_timestamp <- Sys.time()
    all_alerts$alert_id <- paste0("ALT", 1:nrow(all_alerts))

    cat("Found", nrow(all_alerts), "alerts\n")
    return(all_alerts)
  } else {
    cat("No alerts detected\n")
    return(data.frame())
  }
}

# Log alert to file
log_alert <- function(alert_data) {
  alert_log_file <- "logs/alerts/alert_log.csv"

  # Create header if file doesn't exist
  if (!file.exists(alert_log_file)) {
    header <- c(
      "alert_id", "alert_timestamp", "alert_type", "severity",
      "alert_message", "station_id", "temperature", "humidity",
      "pressure", "wind_speed", "rainfall"
    )
    write.csv(
      data.frame(matrix(ncol = length(header), nrow = 0)),
      alert_log_file,
      row.names = FALSE
    )
  }

  # Append alert
  fwrite(alert_data, alert_log_file, append = TRUE)

  cat("Alert logged to file\n")
}

# Send email notification (simulated)
send_email_alert <- function(alert_data, recipient = "admin@earthscape.org") {
  cat("=" %r% 60, "\n")
  cat("EMAIL ALERT NOTIFICATION\n")
  cat("=" %r% 60, "\n")
  cat("To:", recipient, "\n")
  cat("Subject: Climate Alert -", alert_data$alert_type[1], "\n")
  cat("Time:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
  cat("\nAlert Details:\n")
  cat("Type:", alert_data$alert_type[1], "\n")
  cat("Severity:", alert_data$severity[1], "\n")
  cat("Message:", alert_data$alert_message[1], "\n")

  if ("station_id" %in% names(alert_data)) {
    cat("Station:", alert_data$station_id[1], "\n")
  }

  cat("\nRecommended Action: Review and respond accordingly\n")
  cat("=" %r% 60, "\n\n")

  # Save to email log
  email_log <- "logs/alerts/email_alerts.log"
  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "|",
    alert_data$alert_type[1], "|",
    alert_data$severity[1], "|",
    recipient, "\n",
    file = email_log,
    append = TRUE
  )

  return(TRUE)
}

# Process and dispatch alerts
process_alerts <- function(data, send_email = TRUE) {
  cat("Processing alerts for climate data...\n")

  # Check for alerts
  alerts <- check_all_alerts(data)

  if (nrow(alerts) == 0) {
    cat("No alerts to process\n")
    return(NULL)
  }

  # Log all alerts
  log_alert(alerts)

  # Send email for high severity alerts
  if (send_email) {
    high_severity <- alerts[alerts$severity == "HIGH", ]

    if (nrow(high_severity) > 0) {
      for (i in 1:nrow(high_severity)) {
        send_email_alert(high_severity[i, ])
      }
    }
  }

  # Generate alert summary
  alert_summary <- alerts %>%
    group_by(alert_type, severity) %>%
    summarise(count = n(), .groups = "drop") %>%
    arrange(desc(count))

  cat("\nAlert Summary:\n")
  print(alert_summary)

  return(list(
    alerts = alerts,
    summary = alert_summary
  ))
}

# Get alert history
get_alert_history <- function(days = 7) {
  alert_log_file <- "logs/alerts/alert_log.csv"

  if (!file.exists(alert_log_file)) {
    cat("No alert history found\n")
    return(data.frame())
  }

  alerts <- fread(alert_log_file)

  if ("alert_timestamp" %in% names(alerts)) {
    alerts$alert_timestamp <- as.POSIXct(alerts$alert_timestamp)

    cutoff_date <- Sys.time() - days(days)
    recent_alerts <- alerts[alerts$alert_timestamp >= cutoff_date, ]

    cat("Retrieved", nrow(recent_alerts), "alerts from last", days, "days\n")
    return(recent_alerts)
  }

  return(alerts)
}

# Generate alert report
generate_alert_report <- function(days = 30) {
  cat("Generating alert report for last", days, "days\n")

  alerts <- get_alert_history(days)

  if (nrow(alerts) == 0) {
    cat("No alerts in the specified period\n")
    return(NULL)
  }

  report <- list()

  # Summary by type
  report$by_type <- alerts %>%
    group_by(alert_type) %>%
    summarise(count = n(), .groups = "drop") %>%
    arrange(desc(count))

  # Summary by severity
  report$by_severity <- alerts %>%
    group_by(severity) %>%
    summarise(count = n(), .groups = "drop") %>%
    arrange(desc(count))

  # Daily trend
  alerts$date <- as.Date(alerts$alert_timestamp)
  report$daily_trend <- alerts %>%
    group_by(date) %>%
    summarise(count = n(), .groups = "drop")

  # Save report
  output_file <- paste0("output/alert_report_", format(Sys.time(), "%Y%m%d"), ".txt")

  sink(output_file)
  cat("=" %r% 70, "\n")
  cat("CLIMATE ALERT SYSTEM REPORT\n")
  cat("Period:", days, "days\n")
  cat("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
  cat("=" %r% 70, "\n\n")

  cat("Total Alerts:", nrow(alerts), "\n\n")

  cat("Alerts by Type:\n")
  print(report$by_type)
  cat("\n")

  cat("Alerts by Severity:\n")
  print(report$by_severity)
  cat("\n")

  sink()

  cat("Alert report saved to:", output_file, "\n")

  return(report)
}

# Real-time monitoring (simulated)
start_realtime_monitoring <- function(data_stream, check_interval = 300) {
  cat("Starting real-time alert monitoring...\n")
  cat("Check interval:", check_interval, "seconds\n")
  cat("Press Ctrl+C to stop\n\n")

  while (TRUE) {
    cat("Checking alerts at", format(Sys.time(), "%H:%M:%S"), "\n")

    # In real implementation, this would fetch live data
    # For now, we'll simulate with sample data
    process_alerts(data_stream, send_email = TRUE)

    Sys.sleep(check_interval)
  }
}

# Cleanup old alerts
cleanup_old_alerts <- function(days_to_keep = 90) {
  alert_log_file <- "logs/alerts/alert_log.csv"

  if (!file.exists(alert_log_file)) {
    cat("No alert log to clean\n")
    return(0)
  }

  alerts <- fread(alert_log_file)
  alerts$alert_timestamp <- as.POSIXct(alerts$alert_timestamp)

  cutoff_date <- Sys.time() - days(days_to_keep)
  recent_alerts <- alerts[alerts$alert_timestamp >= cutoff_date, ]

  removed_count <- nrow(alerts) - nrow(recent_alerts)

  fwrite(recent_alerts, alert_log_file)

  cat("Cleaned", removed_count, "old alerts\n")
  return(removed_count)
}

cat("Alert and notification system loaded successfully.\n")
