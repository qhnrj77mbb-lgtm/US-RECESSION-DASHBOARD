# ============================================================
# PRE-COMPUTE RECESSION MODELS
# Run this script ONCE locally to generate the data files
# Then upload the .rds files to your Shiny app
# ============================================================

library(fredr)
library(dplyr)
library(tidyr)
library(lubridate)
library(pROC)
library(ranger)
library(xgboost)
library(tibble)

set.seed(123)

# Set your FRED API key
fredr_set_key("FRED-KEY-HERE")

# ── Function to train all models for a given horizon ──────
compute_models <- function(n_ahead, horizon_name) {
  
  cat("\n=== Computing models for", horizon_name, "===\n")
  
  # Fetch FRED data
  series_list <- c("USREC", "T10Y2Y", "T10Y3M", "UNRATE", "FEDFUNDS", "CPIAUCSL", "INDPRO")
  
  raw_data <- lapply(series_list, function(sid) {
    cat("Fetching", sid, "...\n")
    
    # Retry logic for API errors
    max_attempts <- 3
    attempt <- 1
    result <- NULL
    
    while(attempt <= max_attempts && is.null(result)) {
      result <- tryCatch({
        fredr(series_id = sid) |>
          select(date, value) |>
          mutate(series = sid)
      }, error = function(e) {
        cat("  Error on attempt", attempt, ":", e$message, "\n")
        if (attempt < max_attempts) {
          cat("  Retrying in 2 seconds...\n")
          Sys.sleep(2)
        }
        NULL
      })
      attempt <- attempt + 1
    }
    
    if (is.null(result)) {
      stop(paste("Failed to fetch", sid, "after", max_attempts, "attempts"))
    }
    
    # Small delay between requests to avoid rate limiting
    Sys.sleep(0.5)
    
    return(result)
  }) |> bind_rows()
  
  monthly_data <- raw_data |>
    mutate(month = floor_date(date, "month")) |>
    group_by(month, series) |>
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
    pivot_wider(names_from = series, values_from = value) |>
    arrange(month)
  
  df_features <- monthly_data |>
    mutate(
      inflation_yoy     = 100 * (log(CPIAUCSL) - log(lag(CPIAUCSL, 12))),
      indpro_growth_yoy = 100 * (log(INDPRO) - log(lag(INDPRO, 12))),
      recession_ahead   = lead(USREC, n_ahead)
    )
  
  predictors <- c("T10Y2Y", "T10Y3M", "UNRATE", "FEDFUNDS", "inflation_yoy", "indpro_growth_yoy")
  
  df_model <- df_features |>
    filter(
      !is.na(recession_ahead),
      if_all(all_of(predictors), ~ !is.na(.))
    ) |>
    mutate(recession_ahead = as.numeric(recession_ahead)) |>
    filter(month >= as.Date("1970-01-01"))
  
  latest_data <- df_features |>
    filter(if_all(all_of(predictors), ~ !is.na(.))) |>
    slice_tail(n = 1)
  
  # Expanding-window validation from 1990
  start_forecast_date <- as.Date("1990-01-01")
  forecast_dates <- df_model |>
    filter(month >= start_forecast_date) |>
    pull(month)
  
  rolling_predictions <- data.frame()
  
  cat("Running expanding window validation...\n")
  pb <- txtProgressBar(min = 0, max = length(forecast_dates), style = 3)
  
  for (i in seq_along(forecast_dates)) {
    current_date <- forecast_dates[i]
    
    train_data <- df_model |> filter(month < current_date)
    test_data  <- df_model |> filter(month == current_date)
    
    if (nrow(train_data) < 100) next
    if (length(unique(train_data$recession_ahead)) < 2) next
    
    # Logit
    model_logit <- tryCatch({
      glm(recession_ahead ~ T10Y2Y + T10Y3M + UNRATE + FEDFUNDS + inflation_yoy + indpro_growth_yoy,
          data = train_data, family = binomial(link = "logit"))
    }, error = function(e) NULL)
    prob_logit <- if (!is.null(model_logit)) predict(model_logit, newdata = test_data, type = "response") else NA
    
    # Probit
    model_probit <- tryCatch({
      glm(recession_ahead ~ T10Y2Y + T10Y3M + UNRATE + FEDFUNDS + inflation_yoy + indpro_growth_yoy,
          data = train_data, family = binomial(link = "probit"))
    }, error = function(e) NULL)
    prob_probit <- if (!is.null(model_probit)) predict(model_probit, newdata = test_data, type = "response") else NA
    
    # Random Forest
    rf_train <- train_data |>
      select(all_of(predictors), recession_ahead) |>
      mutate(recession_ahead = factor(recession_ahead, levels = c(0, 1)))
    rf_test <- test_data |>
      select(all_of(predictors), recession_ahead) |>
      mutate(recession_ahead = factor(recession_ahead, levels = c(0, 1)))
    
    model_rf <- tryCatch({
      ranger(recession_ahead ~ ., data = rf_train, probability = TRUE,
             num.trees = 500, mtry = 3, min.node.size = 10, seed = 123)
    }, error = function(e) NULL)
    prob_rf <- if (!is.null(model_rf)) predict(model_rf, data = rf_test)$predictions[, "1"] else NA
    
    # XGBoost
    prob_xgb <- tryCatch({
      x_train <- as.matrix(train_data[, predictors])
      y_train <- train_data$recession_ahead
      x_test  <- as.matrix(test_data[, predictors])
      
      dtrain <- xgb.DMatrix(data = x_train, label = y_train)
      dtest  <- xgb.DMatrix(data = x_test)
      
      scale_pos_weight <- sum(y_train == 0) / sum(y_train == 1)
      
      params_xgb <- list(
        objective = "binary:logistic", eval_metric = "auc", max_depth = 2,
        eta = 0.03, subsample = 0.8, colsample_bytree = 0.8,
        min_child_weight = 5, scale_pos_weight = scale_pos_weight
      )
      
      model_xgb <- xgb.train(params = params_xgb, data = dtrain, nrounds = 300, verbose = 0)
      predict(model_xgb, newdata = dtest)
    }, error = function(e) NA)
    
    rolling_predictions <- bind_rows(
      rolling_predictions,
      data.frame(
        month = current_date, actual = test_data$recession_ahead,
        prob_logit = prob_logit, prob_probit = prob_probit,
        prob_rf = prob_rf, prob_xgb = prob_xgb
      )
    )
    
    setTxtProgressBar(pb, i)
  }
  close(pb)
  
  # Train final models on full dataset
  cat("\nTraining final models on full dataset...\n")
  
  final_logit <- tryCatch({
    glm(recession_ahead ~ T10Y2Y + T10Y3M + UNRATE + FEDFUNDS + inflation_yoy + indpro_growth_yoy,
        data = df_model, family = binomial(link = "logit"))
  }, error = function(e) NULL)
  
  final_probit <- tryCatch({
    glm(recession_ahead ~ T10Y2Y + T10Y3M + UNRATE + FEDFUNDS + inflation_yoy + indpro_growth_yoy,
        data = df_model, family = binomial(link = "probit"))
  }, error = function(e) NULL)
  
  rf_full <- df_model |>
    select(all_of(predictors), recession_ahead) |>
    mutate(recession_ahead = factor(recession_ahead, levels = c(0, 1)))
  
  final_rf <- tryCatch({
    ranger(recession_ahead ~ ., data = rf_full, probability = TRUE,
           num.trees = 1000, mtry = 3, min.node.size = 10, seed = 123)
  }, error = function(e) NULL)
  
  final_xgb <- tryCatch({
    x_full <- as.matrix(df_model[, predictors])
    y_full <- df_model$recession_ahead
    dfull  <- xgb.DMatrix(data = x_full, label = y_full)
    
    scale_pos_weight_full <- sum(y_full == 0) / sum(y_full == 1)
    
    params_xgb_full <- list(
      objective = "binary:logistic", eval_metric = "auc", max_depth = 2,
      eta = 0.03, subsample = 0.8, colsample_bytree = 0.8,
      min_child_weight = 5, scale_pos_weight = scale_pos_weight_full
    )
    
    xgb.train(params = params_xgb_full, data = dfull, nrounds = 500, verbose = 0)
  }, error = function(e) NULL)
  
  # Latest forecast
  latest_x <- as.matrix(latest_data[, predictors])
  latest_dmatrix <- xgb.DMatrix(latest_x)
  
  latest_probs <- tibble(
    model = c("Logit", "Probit", "Random Forest", "XGBoost"),
    information_month = latest_data$month,
    forecasted_recession_month = latest_data$month %m+% months(n_ahead),
    recession_probability = c(
      if (!is.null(final_logit)) predict(final_logit, newdata = latest_data, type = "response") else NA,
      if (!is.null(final_probit)) predict(final_probit, newdata = latest_data, type = "response") else NA,
      if (!is.null(final_rf)) predict(final_rf, data = latest_data[, predictors])$predictions[, "1"] else NA,
      if (!is.null(final_xgb)) predict(final_xgb, newdata = latest_dmatrix) else NA
    )
  )
  
  # Performance metrics
  evaluate_model <- function(actual, prob, model_name) {
    if (all(is.na(prob))) {
      return(tibble(Model = model_name, AUC = NA, Brier = NA, 
                    Mean_Probability = NA, Max_Probability = NA, Min_Probability = NA))
    }
    roc_obj <- roc(actual, prob, quiet = TRUE)
    tibble(
      Model = model_name,
      AUC = round(as.numeric(auc(roc_obj)), 4),
      Brier = round(mean((actual - prob)^2, na.rm = TRUE), 4),
      Mean_Probability = round(mean(prob, na.rm = TRUE), 4),
      Max_Probability = round(max(prob, na.rm = TRUE), 4),
      Min_Probability = round(min(prob, na.rm = TRUE), 4)
    )
  }
  
  metrics <- bind_rows(
    evaluate_model(rolling_predictions$actual, rolling_predictions$prob_logit, "Logit"),
    evaluate_model(rolling_predictions$actual, rolling_predictions$prob_probit, "Probit"),
    evaluate_model(rolling_predictions$actual, rolling_predictions$prob_rf, "Random Forest"),
    evaluate_model(rolling_predictions$actual, rolling_predictions$prob_xgb, "XGBoost")
  ) |> arrange(desc(AUC))
  
  cat("\nPerformance Metrics:\n")
  print(metrics)
  
  list(
    rolling_predictions = rolling_predictions,
    latest_probs = latest_probs,
    metrics = metrics,
    horizon = horizon_name
  )
}

# ── Compute all three horizons ────────────────────────────
cat("\n============================================================\n")
cat("STARTING PRE-COMPUTATION OF ALL MODELS\n")
cat("============================================================\n")

results_3m  <- compute_models(3, "3m")
results_6m  <- compute_models(6, "6m")
results_12m <- compute_models(12, "12m")

# ── Save to RDS files ─────────────────────────────────────
cat("\n\nSaving results to RDS files...\n")

saveRDS(results_3m, "recession_models_3m.rds")
saveRDS(results_6m, "recession_models_6m.rds")
saveRDS(results_12m, "recession_models_12m.rds")

cat("\n✓ Done! Files saved:\n")
cat("  - recession_models_3m.rds\n")
cat("  - recession_models_6m.rds\n")
cat("  - recession_models_12m.rds\n")
cat("\nUpload these files to your Shiny app directory.\n")
