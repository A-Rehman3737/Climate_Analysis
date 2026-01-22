# ============================================================================
# Climate Data Analysis System - Data Ingestion Module
# ============================================================================
# Purpose: Ingest climate data from multiple sources
# Supports: CSV, JSON, XML, Real-time streams, Satellite data
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(data.table)
library(jsonlite)
library(XML)
library(lubridate)
library(httr)

# Initialize data ingestion system
init_data_ingestion <- function() {
  # Create necessary directories
  dirs <- c(
    "data/raw/weather_stations",
    "data/raw/satellite",
    "data/raw/sensors",
    "data/raw/historical",
    "data/processed",
    "logs"
  )

  for (dir in dirs) {
    if (!dir.exists(dir)) {
      dir.create(dir, recursive = TRUE)
    }
  }

  cat("Data ingestion system initialized.\n")
}

# Ingest CSV data from weather stations
ingest_csv_data <- function(file_path, source_type = "weather_station") {
  tryCatch({
    cat("Ingesting CSV data from:", file_path, "\n")

    data <- fread(file_path)

    # Add metadata
    data$source_type <- source_type
    data$ingestion_time <- Sys.time()
    data$file_source <- basename(file_path)

    # Validate required columns
    required_cols <- c("date", "temperature", "humidity", "pressure")
    missing_cols <- setdiff(required_cols, names(data))

    if (length(missing_cols) > 0) {
      warning("Missing columns: ", paste(missing_cols, collapse = ", "))
    }

    # Save to processed directory
    output_file <- file.path(
      "data/processed",
      paste0(source_type, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    )
    fwrite(data, output_file)

    log_ingestion(file_path, nrow(data), "CSV", "SUCCESS")

    cat("Data ingested successfully:", nrow(data), "records\n")
    return(list(success = TRUE, data = data, records = nrow(data)))
  }, error = function(e) {
    log_ingestion(file_path, 0, "CSV", paste("ERROR:", e$message))
    cat("Error ingesting CSV:", e$message, "\n")
    return(list(success = FALSE, error = e$message))
  })
}

# Ingest JSON data
ingest_json_data <- function(file_path, source_type = "satellite") {
  tryCatch({
    cat("Ingesting JSON data from:", file_path, "\n")

    data <- fromJSON(file_path, flatten = TRUE)

    # Convert to data frame if needed
    if (is.list(data) && !is.data.frame(data)) {
      data <- as.data.frame(data)
    }

    # Add metadata
    data$source_type <- source_type
    data$ingestion_time <- Sys.time()
    data$file_source <- basename(file_path)

    # Save to processed directory
    output_file <- file.path(
      "data/processed",
      paste0(source_type, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    )
    fwrite(data, output_file)

    log_ingestion(file_path, nrow(data), "JSON", "SUCCESS")

    cat("JSON data ingested successfully:", nrow(data), "records\n")
    return(list(success = TRUE, data = data, records = nrow(data)))
  }, error = function(e) {
    log_ingestion(file_path, 0, "JSON", paste("ERROR:", e$message))
    cat("Error ingesting JSON:", e$message, "\n")
    return(list(success = FALSE, error = e$message))
  })
}

# Ingest XML data
ingest_xml_data <- function(file_path, source_type = "sensor") {
  tryCatch({
    cat("Ingesting XML data from:", file_path, "\n")

    xml_data <- xmlParse(file_path)
    xml_list <- xmlToList(xml_data)

    # Convert to data frame
    data <- as.data.frame(do.call(rbind, xml_list))

    # Add metadata
    data$source_type <- source_type
    data$ingestion_time <- Sys.time()
    data$file_source <- basename(file_path)

    # Save to processed directory
    output_file <- file.path(
      "data/processed",
      paste0(source_type, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    )
    fwrite(data, output_file)

    log_ingestion(file_path, nrow(data), "XML", "SUCCESS")

    cat("XML data ingested successfully:", nrow(data), "records\n")
    return(list(success = TRUE, data = data, records = nrow(data)))
  }, error = function(e) {
    log_ingestion(file_path, 0, "XML", paste("ERROR:", e$message))
    cat("Error ingesting XML:", e$message, "\n")
    return(list(success = FALSE, error = e$message))
  })
}

# Simulate real-time data stream ingestion
ingest_realtime_stream <- function(duration_seconds = 60, interval_seconds = 5) {
  cat("Starting real-time data stream ingestion for", duration_seconds, "seconds\n")

  stream_data <- data.frame()
  start_time <- Sys.time()

  while (difftime(Sys.time(), start_time, units = "secs") < duration_seconds) {
    # Simulate receiving data
    new_data <- data.frame(
      timestamp = Sys.time(),
      station_id = paste0("ST", sample(1:10, 1)),
      temperature = round(rnorm(1, 25, 5), 2),
      humidity = round(runif(1, 30, 90), 2),
      pressure = round(rnorm(1, 1013, 10), 2),
      wind_speed = round(runif(1, 0, 30), 2),
      rainfall = round(rexp(1, 0.1), 2),
      source_type = "realtime_stream"
    )

    stream_data <- rbind(stream_data, new_data)

    cat("Stream data received at", format(Sys.time(), "%H:%M:%S"), "\n")

    Sys.sleep(interval_seconds)
  }

  # Save collected stream data
  output_file <- file.path(
    "data/processed",
    paste0("realtime_stream_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
  )
  fwrite(stream_data, output_file)

  log_ingestion("realtime_stream", nrow(stream_data), "STREAM", "SUCCESS")

  cat("Real-time stream ingestion completed:", nrow(stream_data), "records\n")
  return(list(success = TRUE, data = stream_data, records = nrow(stream_data)))
}

# Batch ingest multiple files
batch_ingest <- function(directory_path, file_pattern = "*.csv", source_type = "batch") {
  cat("Starting batch ingestion from:", directory_path, "\n")

  files <- list.files(directory_path, pattern = file_pattern, full.names = TRUE)

  if (length(files) == 0) {
    cat("No files found matching pattern:", file_pattern, "\n")
    return(list(success = FALSE, message = "No files found"))
  }

  results <- list()
  total_records <- 0

  for (file in files) {
    result <- ingest_csv_data(file, source_type)
    results[[file]] <- result

    if (result$success) {
      total_records <- total_records + result$records
    }
  }

  cat("Batch ingestion completed:", length(files), "files,", total_records, "total records\n")

  return(list(
    success = TRUE,
    files_processed = length(files),
    total_records = total_records,
    results = results
  ))
}

# Validate data quality
validate_data_quality <- function(data) {
  validation_report <- list()

  # Check for missing values
  missing_counts <- colSums(is.na(data))
  validation_report$missing_values <- missing_counts[missing_counts > 0]

  # Check for duplicates
  validation_report$duplicate_rows <- sum(duplicated(data))

  # Check data types
  validation_report$column_types <- sapply(data, class)

  # Check date ranges
  if ("date" %in% names(data)) {
    validation_report$date_range <- range(data$date, na.rm = TRUE)
  }

  # Check for outliers in numeric columns
  numeric_cols <- names(data)[sapply(data, is.numeric)]
  outliers <- list()

  for (col in numeric_cols) {
    q1 <- quantile(data[[col]], 0.25, na.rm = TRUE)
    q3 <- quantile(data[[col]], 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    outlier_count <- sum(data[[col]] < (q1 - 1.5 * iqr) | data[[col]] > (q3 + 1.5 * iqr), na.rm = TRUE)
    if (outlier_count > 0) {
      outliers[[col]] <- outlier_count
    }
  }
  validation_report$outliers <- outliers

  return(validation_report)
}

# Log ingestion activity
log_ingestion <- function(source, records, data_type, status) {
  log_file <- "logs/data_ingestion.log"

  log_entry <- paste(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "|", data_type,
    "|", source,
    "|", records, "records",
    "|", status,
    "\n"
  )

  cat(log_entry, file = log_file, append = TRUE)
}

# Get ingestion statistics
get_ingestion_stats <- function() {
  log_file <- "logs/data_ingestion.log"

  if (!file.exists(log_file)) {
    return(list(message = "No ingestion logs found"))
  }

  logs <- readLines(log_file)

  stats <- list(
    total_ingestions = length(logs),
    successful_ingestions = sum(grepl("SUCCESS", logs)),
    failed_ingestions = sum(grepl("ERROR", logs)),
    last_ingestion = tail(logs, 1)
  )

  return(stats)
}

# Clean old processed files
clean_old_files <- function(days_old = 30, directory = "data/processed") {
  files <- list.files(directory, full.names = TRUE)

  if (length(files) == 0) {
    cat("No files to clean.\n")
    return(0)
  }

  cutoff_date <- Sys.time() - days(days_old)
  old_files <- files[file.mtime(files) < cutoff_date]

  if (length(old_files) > 0) {
    file.remove(old_files)
    cat("Cleaned", length(old_files), "old files.\n")
    return(length(old_files))
  } else {
    cat("No old files to clean.\n")
    return(0)
  }
}

cat("Data ingestion module loaded successfully.\n")
