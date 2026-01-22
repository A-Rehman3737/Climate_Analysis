# ============================================================================
# Climate Data Analysis System - Package Installer
# ============================================================================
# Purpose: Install all required R packages for the system
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("           CLIMATE DATA ANALYSIS SYSTEM\n")
cat("           Package Installation Script\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n")

# Set CRAN mirror
cat("Setting CRAN mirror...\n")
options(repos = c(CRAN = "https://cloud.r-project.org"))

# List of required packages
required_packages <- list(
  core = c(
    "shiny",
    "shinydashboard",
    "shinyWidgets",
    "data.table",
    "dplyr",
    "tidyr",
    "lubridate"
  ),
  visualization = c(
    "ggplot2",
    "plotly",
    "leaflet",
    "RColorBrewer",
    "gridExtra"
  ),
  data_handling = c(
    "DBI",
    "RSQLite",
    "jsonlite",
    "XML",
    "httr"
  ),
  machine_learning = c(
    "forecast",
    "randomForest",
    "e1071",
    "caret"
  ),
  utilities = c(
    "digest",
    "DT",
    "parallel"
  )
)

# Flatten the list
all_packages <- unlist(required_packages, use.names = FALSE)

cat("\nTotal packages to check/install:", length(all_packages), "\n\n")

# Check which packages are already installed
installed <- installed.packages()[, "Package"]
missing <- all_packages[!all_packages %in% installed]

if (length(missing) == 0) {
  cat("✓ All required packages are already installed!\n\n")
  cat("Package Summary:\n")
  for (category in names(required_packages)) {
    cat("  ", category, ":", length(required_packages[[category]]), "packages\n")
  }
  cat("\nYou can now run the application using: source('main.R')\n\n")
} else {
  cat("Found", length(missing), "packages to install:\n")
  cat(paste("  -", missing), sep = "\n")
  cat("\n")

  # Ask for confirmation
  cat("Do you want to install these packages? (y/n): ")
  response <- readline()

  if (tolower(response) == "y") {
    cat("\nStarting installation...\n")
    cat("This may take 10-30 minutes depending on your internet connection.\n\n")

    # Install packages by category
    for (category in names(required_packages)) {
      cat("\n")
      cat(paste(rep("=", 60), collapse = ""), "\n")
      cat("Installing", category, "packages\n")
      cat(paste(rep("=", 60), collapse = ""), "\n")

      category_packages <- required_packages[[category]]
      missing_in_category <- category_packages[!category_packages %in% installed]

      if (length(missing_in_category) > 0) {
        for (pkg in missing_in_category) {
          cat("\nInstalling:", pkg, "...\n")

          tryCatch({
            install.packages(pkg, dependencies = TRUE, quiet = FALSE)
            cat("✓", pkg, "installed successfully\n")
          }, error = function(e) {
            cat("✗ Error installing", pkg, ":", e$message, "\n")
            cat("  You may need to install this package manually\n")
          })
        }
      } else {
        cat("✓ All", category, "packages already installed\n")
      }
    }

    # Final verification
    cat("\n")
    cat(paste(rep("=", 80), collapse = ""), "\n")
    cat("INSTALLATION COMPLETE - VERIFICATION\n")
    cat(paste(rep("=", 80), collapse = ""), "\n\n")

    installed_now <- installed.packages()[, "Package"]
    still_missing <- all_packages[!all_packages %in% installed_now]

    if (length(still_missing) == 0) {
      cat("✓ SUCCESS! All packages installed successfully.\n\n")

      cat("Package Installation Summary:\n")
      cat(paste(rep("-", 80), collapse = ""), "\n")
      for (category in names(required_packages)) {
        cat(sprintf("%-20s : %2d packages\n",
          category,
          length(required_packages[[category]])
        ))
      }
      cat(paste(rep("-", 80), collapse = ""), "\n")
      cat(sprintf("%-20s : %2d packages\n", "TOTAL", length(all_packages)))
      cat("\n")

      cat("Next Steps:\n")
      cat("1. Run: source('main.R') to start the application\n")
      cat("2. Or run: source('generate_sample_data.R') to generate sample data first\n\n")
    } else {
      cat("⚠ WARNING: Some packages failed to install:\n")
      cat(paste("  -", still_missing), sep = "\n")
      cat("\n")
      cat("Please try installing these manually:\n")
      cat("install.packages(c(", paste(paste0('"', still_missing, '"'), collapse = ", "), "))\n\n")
    }
  } else {
    cat("\nInstallation cancelled.\n")
    cat("Note: The application requires all packages to run properly.\n\n")
  }
}

# Test loading key packages
cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("TESTING PACKAGE LOADING\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n")

test_packages <- c("shiny", "data.table", "ggplot2", "forecast")

cat("Testing critical packages:\n")
for (pkg in test_packages) {
  test_result <- tryCatch({
    library(pkg, character.only = TRUE, quietly = TRUE)
    TRUE
  }, error = function(e) {
    FALSE
  })

  if (test_result) {
    cat("  ✓", pkg, "loads successfully\n")
  } else {
    cat("  ✗", pkg, "failed to load\n")
  }
}

cat("\n")
cat(paste(rep("=", 80), collapse = ""), "\n")
cat("Package installation script completed.\n")
cat(paste(rep("=", 80), collapse = ""), "\n\n")
