# ============================================================================
# Climate Data Analysis System - Main Script
# ============================================================================
# Purpose: Initialize and run the complete climate data analysis system
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("           CLIMATE DATA ANALYSIS SYSTEM\n")
cat("           EarthScape Climate Agency\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n")

# Set working directory
cat("Setting working directory...\n")
setwd(dirname(sys.frame(1)$ofile))

# Check and load required packages
cat("\nChecking required packages...\n")

required_packages <- c(
  "shiny", "shinydashboard", "shinyWidgets",
  "data.table", "dplyr", "tidyr", "lubridate",
  "ggplot2", "plotly", "leaflet", "RColorBrewer", "gridExtra",
  "DBI", "RSQLite", "jsonlite", "XML", "httr",
  "forecast", "randomForest", "e1071", "caret",
  "digest", "DT", "parallel"
)

missing_packages <- required_packages[!required_packages %in% installed.packages()[,"Package"]]

if (length(missing_packages) > 0) {
  cat("\n✗ Missing packages detected:", paste(missing_packages, collapse = ", "), "\n")
  cat("Please run: source('install_packages.R')\n\n")
  stop("Missing required packages")
} else {
  cat("✓ All required packages are installed\n")
}

# Load all modules
cat("\nLoading system modules...\n")

modules <- c(
  "src/auth/authentication.R",
  "src/ingestion/data_ingestion.R",
  "src/processing/data_processing.R",
  "src/ml_models/climate_ml_models.R",
  "src/visualization/climate_visualizations.R",
  "src/alerts/alert_system.R"
)

for (module in modules) {
  tryCatch({
    source(module)
    cat("  ✓ Loaded:", module, "\n")
  }, error = function(e) {
    cat("  ✗ Error loading", module, ":", e$message, "\n")
    stop(paste("Failed to load module:", module))
  })
}

# Initialize all systems
cat("\nInitializing systems...\n")

tryCatch({
  # Initialize authentication
  if (!file.exists("data/users.db")) {
    cat("  Initializing authentication database...\n")
    init_auth_db()
    create_default_users()
    cat("  ✓ Authentication system initialized\n")
  } else {
    cat("  ✓ Authentication database exists\n")
  }

  # Initialize data ingestion
  init_data_ingestion()
  cat("  ✓ Data ingestion system initialized\n")

  # Initialize ML environment
  init_ml_environment()
  cat("  ✓ Machine learning environment initialized\n")

  # Initialize visualization
  init_visualization()
  cat("  ✓ Visualization system initialized\n")

  # Initialize alert system
  init_alert_system()
  cat("  ✓ Alert system initialized\n")

}, error = function(e) {
  cat("  ✗ Initialization error:", e$message, "\n")
  stop("System initialization failed")
})

# Check for sample data
cat("\nChecking for sample data...\n")

sample_data_files <- c(
  "data/raw/historical/climate_data_5years.csv",
  "data/raw/weather_stations/recent_weather_data.csv"
)

if (!all(file.exists(sample_data_files))) {
  cat("  ⚠ Sample data not found\n")
  cat("  Would you like to generate sample data? (y/n): ")

  response <- readline()

  if (tolower(response) == "y") {
    cat("  Generating sample data...\n")
    source("generate_sample_data.R")
    save_sample_data()
    cat("  ✓ Sample data generated\n")
  } else {
    cat("  ⚠ Running without sample data\n")
    cat("  Note: Upload your own data via Data Ingestion tab\n")
  }
} else {
  cat("  ✓ Sample data exists\n")
}

# Display system information
cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("SYSTEM INFORMATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("R Version:", R.version.string, "\n")
cat("Platform:", R.version$platform, "\n")
cat("Working Directory:", getwd(), "\n")
cat("Database Status: Connected\n")
cat("Alert System: Active\n")
cat("ML Models: Available\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n")

# Display default credentials
cat("DEFAULT LOGIN CREDENTIALS\n")
cat(paste(rep("-", 80), collapse = ""), "\n")
cat("Administrator:\n")
cat("  Username: admin\n")
cat("  Password: admin123\n\n")
cat("Analyst:\n")
cat("  Username: analyst1\n")
cat("  Password: analyst123\n\n")
cat("Viewer:\n")
cat("  Username: viewer1\n")
cat("  Password: viewer123\n")
cat(paste(rep("-", 80), collapse = ""), "\n\n")

cat("⚠ IMPORTANT: Change default passwords after first login!\n\n")

# Launch application
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("LAUNCHING APPLICATION\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n")

cat("Starting Shiny application...\n")
cat("The application will open in your default web browser.\n")
cat("URL: http://localhost:3838\n\n")
cat("Press Ctrl+C to stop the application.\n\n")

# Run the Shiny app
library(shiny)
runApp(".", port = 3838, launch.browser = TRUE)
