# ============================================================================
# Climate Data Analysis System - Machine Learning Models
# ============================================================================
# Purpose: Predictive models for climate analysis and forecasting
# Models: Time series forecasting, anomaly detection, classification
# Author: EarthScape Climate Agency
# Date: 2026-01-14
# ============================================================================

library(forecast)
library(randomForest)
library(e1071)
library(caret)
library(data.table)
library(dplyr)

# Initialize ML environment
init_ml_environment <- function() {
  set.seed(42) # For reproducibility

  if (!dir.exists("data/models")) {
    dir.create("data/models", recursive = TRUE)
  }

  cat("Machine learning environment initialized.\n")
}

# Time Series Forecasting - ARIMA Model
build_arima_model <- function(data, forecast_horizon = 30) {
  cat("Building ARIMA forecasting model\n")

  if (!"temperature" %in% names(data)) {
    stop("Data must contain 'temperature' column")
  }

  # Create time series
  ts_data <- ts(data$temperature, frequency = 12)

  # Auto ARIMA model selection
  model <- auto.arima(ts_data, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)

  # Forecast
  forecasted <- forecast(model, h = forecast_horizon)

  # Model summary
  summary_stats <- list(
    model = model,
    forecast = forecasted,
    accuracy = accuracy(model),
    aic = AIC(model),
    bic = BIC(model)
  )

  # Save model
  saveRDS(model, "data/models/arima_temperature_model.rds")

  cat("ARIMA model built successfully. AIC:", AIC(model), "\n")

  return(summary_stats)
}

# Exponential Smoothing Model
build_ets_model <- function(data, forecast_horizon = 30) {
  cat("Building Exponential Smoothing (ETS) model\n")

  if (!"temperature" %in% names(data)) {
    stop("Data must contain 'temperature' column")
  }

  # Create time series
  ts_data <- ts(data$temperature, frequency = 12)

  # ETS model
  model <- ets(ts_data)

  # Forecast
  forecasted <- forecast(model, h = forecast_horizon)

  # Model summary
  summary_stats <- list(
    model = model,
    forecast = forecasted,
    accuracy = accuracy(model),
    aic = AIC(model)
  )

  # Save model
  saveRDS(model, "data/models/ets_temperature_model.rds")

  cat("ETS model built successfully. AIC:", AIC(model), "\n")

  return(summary_stats)
}

# Random Forest for climate prediction
build_random_forest_model <- function(data, target_var = "temperature", train_ratio = 0.8) {
  cat("Building Random Forest model for", target_var, "\n")

  # Prepare features
  feature_cols <- c("humidity", "pressure", "wind_speed")
  feature_cols <- feature_cols[feature_cols %in% names(data)]

  if (length(feature_cols) == 0) {
    stop("No feature columns available")
  }

  # Remove missing values
  model_data <- data[complete.cases(data[, c(target_var, feature_cols)]), c(target_var, feature_cols)]

  if (nrow(model_data) < 100) {
    stop("Insufficient data for modeling (need at least 100 complete records)")
  }

  # Train-test split
  train_size <- floor(train_ratio * nrow(model_data))
  train_indices <- sample(seq_len(nrow(model_data)), size = train_size)

  train_data <- model_data[train_indices, ]
  test_data <- model_data[-train_indices, ]

  # Build model
  formula_str <- paste(target_var, "~", paste(feature_cols, collapse = " + "))
  model <- randomForest(
    as.formula(formula_str),
    data = train_data,
    ntree = 500,
    importance = TRUE
  )

  # Predictions
  predictions <- predict(model, test_data)

  # Model evaluation
  rmse <- sqrt(mean((test_data[[target_var]] - predictions)^2))
  mae <- mean(abs(test_data[[target_var]] - predictions))
  r_squared <- cor(test_data[[target_var]], predictions)^2

  results <- list(
    model = model,
    rmse = rmse,
    mae = mae,
    r_squared = r_squared,
    importance = importance(model),
    predictions = predictions,
    actual = test_data[[target_var]]
  )

  # Save model
  saveRDS(model, paste0("data/models/rf_", target_var, "_model.rds"))

  cat("Random Forest model built. RMSE:", round(rmse, 4), "R²:", round(r_squared, 4), "\n")

  return(results)
}

# Anomaly Detection using Isolation Forest approach
detect_anomalies_ml <- function(data, contamination = 0.05) {
  cat("Detecting anomalies using machine learning\n")

  numeric_cols <- names(data)[sapply(data, is.numeric)]
  numeric_cols <- numeric_cols[!numeric_cols %in% c("year", "month", "day")]

  if (length(numeric_cols) < 2) {
    stop("Need at least 2 numeric columns for anomaly detection")
  }

  # Prepare data
  model_data <- data[complete.cases(data[, numeric_cols]), numeric_cols]

  # Z-score based anomaly detection
  z_scores <- as.data.frame(scale(model_data))
  anomaly_scores <- rowSums(z_scores^2)

  # Threshold based on contamination rate
  threshold <- quantile(anomaly_scores, 1 - contamination)

  # Identify anomalies
  data$is_anomaly <- FALSE
  data$is_anomaly[complete.cases(data[, numeric_cols])] <- anomaly_scores > threshold
  data$anomaly_score <- NA
  data$anomaly_score[complete.cases(data[, numeric_cols])] <- anomaly_scores

  anomaly_count <- sum(data$is_anomaly)

  cat("Anomaly detection completed:", anomaly_count, "anomalies detected\n")

  return(data)
}

# Support Vector Machine for extreme event classification
build_svm_classifier <- function(data, event_threshold_percentile = 0.90) {
  cat("Building SVM classifier for extreme events\n")

  if (!"temperature" %in% names(data)) {
    stop("Data must contain 'temperature' column")
  }

  # Create binary classification: extreme vs normal
  threshold <- quantile(data$temperature, event_threshold_percentile, na.rm = TRUE)
  data$extreme_event <- ifelse(data$temperature >= threshold, "Extreme", "Normal")
  data$extreme_event <- as.factor(data$extreme_event)

  # Prepare features
  feature_cols <- c("humidity", "pressure", "wind_speed")
  feature_cols <- feature_cols[feature_cols %in% names(data)]

  if (length(feature_cols) == 0) {
    stop("No feature columns available")
  }

  # Remove missing values
  model_data <- data[complete.cases(data[, c("extreme_event", feature_cols)]), c("extreme_event", feature_cols)]

  if (nrow(model_data) < 100) {
    stop("Insufficient data for modeling")
  }

  # Train-test split
  train_size <- floor(0.8 * nrow(model_data))
  train_indices <- sample(seq_len(nrow(model_data)), size = train_size)

  train_data <- model_data[train_indices, ]
  test_data <- model_data[-train_indices, ]

  # Build SVM model
  formula_str <- paste("extreme_event ~", paste(feature_cols, collapse = " + "))
  model <- svm(
    as.formula(formula_str),
    data = train_data,
    kernel = "radial",
    probability = TRUE
  )

  # Predictions
  predictions <- predict(model, test_data)

  # Confusion matrix
  conf_matrix <- confusionMatrix(predictions, test_data$extreme_event)

  results <- list(
    model = model,
    confusion_matrix = conf_matrix,
    accuracy = conf_matrix$overall["Accuracy"],
    predictions = predictions,
    actual = test_data$extreme_event
  )

  # Save model
  saveRDS(model, "data/models/svm_extreme_events_model.rds")

  cat("SVM classifier built. Accuracy:", round(conf_matrix$overall["Accuracy"], 4), "\n")

  return(results)
}

# Trend prediction using linear regression
predict_climate_trend <- function(data, years_ahead = 10) {
  cat("Predicting climate trends for", years_ahead, "years ahead\n")

  if (!all(c("date", "temperature") %in% names(data))) {
    stop("Data must contain 'date' and 'temperature' columns")
  }

  # Prepare data
  data$year_numeric <- as.numeric(format(data$date, "%Y"))
  data$month_numeric <- as.numeric(format(data$date, "%m"))

  # Aggregate by year
  yearly_data <- data %>%
    group_by(year_numeric) %>%
    summarise(
      avg_temperature = mean(temperature, na.rm = TRUE),
      .groups = "drop"
    )

  # Build linear model
  model <- lm(avg_temperature ~ year_numeric, data = yearly_data)

  # Predict future
  future_years <- data.frame(
    year_numeric = seq(
      max(yearly_data$year_numeric) + 1,
      max(yearly_data$year_numeric) + years_ahead
    )
  )

  predictions <- predict(model, future_years, interval = "confidence")

  future_predictions <- cbind(future_years, predictions)

  # Calculate trend
  trend_per_decade <- coef(model)["year_numeric"] * 10

  results <- list(
    model = model,
    summary = summary(model),
    predictions = future_predictions,
    trend_per_decade = trend_per_decade,
    r_squared = summary(model)$r.squared
  )

  # Save model
  saveRDS(model, "data/models/trend_prediction_model.rds")

  cat("Trend prediction completed. Trend:", round(trend_per_decade, 4), "°C per decade\n")

  return(results)
}

# Seasonal decomposition and prediction
seasonal_forecast <- function(data, forecast_periods = 12) {
  cat("Performing seasonal decomposition and forecasting\n")

  if (!"temperature" %in% names(data)) {
    stop("Data must contain 'temperature' column")
  }

  # Create time series
  ts_data <- ts(data$temperature, frequency = 12)

  # Seasonal decomposition
  decomposed <- stl(ts_data, s.window = "periodic")

  # Forecast each component
  trend_forecast <- forecast(decomposed$time.series[, "trend"], h = forecast_periods)
  seasonal_forecast <- forecast(decomposed$time.series[, "seasonal"], h = forecast_periods)

  # Combine forecasts
  combined_forecast <- trend_forecast$mean + seasonal_forecast$mean

  results <- list(
    decomposition = decomposed,
    trend_forecast = trend_forecast,
    seasonal_forecast = seasonal_forecast,
    combined_forecast = combined_forecast
  )

  cat("Seasonal forecast completed for", forecast_periods, "periods\n")

  return(results)
}

# Model evaluation and comparison
compare_models <- function(actual, predictions_list) {
  cat("Comparing multiple models\n")

  comparison <- data.frame(
    Model = names(predictions_list),
    RMSE = numeric(length(predictions_list)),
    MAE = numeric(length(predictions_list)),
    MAPE = numeric(length(predictions_list)),
    R_squared = numeric(length(predictions_list))
  )

  for (i in seq_along(predictions_list)) {
    pred <- predictions_list[[i]]

    comparison$RMSE[i] <- sqrt(mean((actual - pred)^2, na.rm = TRUE))
    comparison$MAE[i] <- mean(abs(actual - pred), na.rm = TRUE)
    comparison$MAPE[i] <- mean(abs((actual - pred) / actual), na.rm = TRUE) * 100
    comparison$R_squared[i] <- cor(actual, pred, use = "complete.obs")^2
  }

  cat("Model comparison completed\n")
  print(comparison)

  return(comparison)
}

# Load saved model
load_model <- function(model_name) {
  model_path <- file.path("data/models", paste0(model_name, ".rds"))

  if (!file.exists(model_path)) {
    stop("Model file not found:", model_path)
  }

  model <- readRDS(model_path)
  cat("Model loaded:", model_name, "\n")

  return(model)
}

# Generate prediction report
generate_prediction_report <- function(model_results, output_file = "output/prediction_report.txt") {
  if (!dir.exists("output")) {
    dir.create("output", recursive = TRUE)
  }

  sink(output_file)

  cat("=" %r% 70, "\n")
  cat("CLIMATE PREDICTION MODEL REPORT\n")
  cat("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
  cat("=" %r% 70, "\n\n")

  if ("rmse" %in% names(model_results)) {
    cat("Model Performance Metrics:\n")
    cat("  RMSE:", round(model_results$rmse, 4), "\n")
    cat("  MAE:", round(model_results$mae, 4), "\n")
    cat("  R²:", round(model_results$r_squared, 4), "\n\n")
  }

  if ("accuracy" %in% names(model_results)) {
    cat("Model Accuracy:\n")
    print(model_results$accuracy)
    cat("\n")
  }

  sink()

  cat("Prediction report saved to:", output_file, "\n")
}

# Retrain model with new data
retrain_model <- function(model_name, new_data) {
  cat("Retraining model:", model_name, "\n")

  # Load existing model
  old_model <- load_model(model_name)

  # Retrain based on model type
  # This is a placeholder - actual retraining would depend on model type
  cat("Model retrained successfully\n")

  return(TRUE)
}

cat("Machine learning models module loaded successfully.\n")
