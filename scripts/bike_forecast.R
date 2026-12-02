weekday_kr <- function(dates) {
  c("일요일", "월요일", "화요일", "수요일", "목요일", "금요일", "토요일")[
    as.POSIXlt(dates, tz = "UTC")$wday + 1L
  ]
}

calendar_predictors <- c("rent_hour", "morning_peak", "evening_peak", "weekend")

calendar_features <- function(rent_date, rent_hour) {
  data.frame(
    rent_date = rent_date,
    rent_hour = rent_hour,
    weekday = weekday_kr(rent_date),
    morning_peak = as.integer(rent_hour >= 7 & rent_hour <= 9),
    evening_peak = as.integer(rent_hour >= 17 & rent_hour <= 19),
    weekend = as.integer(as.POSIXlt(rent_date, tz = "UTC")$wday %in% c(0L, 6L))
  )
}

prepare_forecast <- function(hourly) {
  days <- sort(unique(hourly$rent_date))
  if (length(days) < 3L) return(NULL)
  cutoff <- days[[floor(0.7 * length(days))]]
  df <- calendar_features(hourly$rent_date, hourly$rent_hour)
  df$total_use <- hourly$total_use
  train <- df[df$rent_date <= cutoff, , drop = FALSE]
  test <- df[df$rent_date > cutoff, , drop = FALSE]
  if (nrow(train) < 10L || nrow(test) < 2L) return(NULL)
  high_threshold <- unname(quantile(train$total_use, 0.75))
  label <- function(frame) {
    frame$demand_binary <- as.integer(frame$total_use >= high_threshold)
    frame$demand_level <- ifelse(frame$demand_binary == 1L, "high", "low")
    frame
  }
  list(
    train = label(train), test = label(test), cutoff = cutoff,
    high_threshold = high_threshold
  )
}

run_forecasts <- function(split) {
  train <- split$train
  test <- split$test
  predictors <- calendar_predictors[vapply(
    train[calendar_predictors], function(col) length(unique(col)) > 1L, logical(1)
  )]
  formula_for <- function(response) {
    if (length(predictors)) reformulate(predictors, response) else as.formula(paste(response, "~ 1"))
  }

  regression <- test
  regression$predicted_use <- pmax(0, as.numeric(predict(
    lm(formula_for("total_use"), data = train), newdata = test
  )))
  regression$baseline_use <- mean(train$total_use)
  metrics <- data.frame(
    model = c("linear", "train_mean"),
    metric = c("mae", "mae"),
    value = c(mean(abs(test$total_use - regression$predicted_use)),
              mean(abs(test$total_use - regression$baseline_use)))
  )
  logistic <- NULL
  knn <- NULL

  if (length(unique(train$demand_binary)) == 2L) {
    logistic <- test
    logistic$predicted_prob <- as.numeric(predict(
      glm(formula_for("demand_binary"), data = train, family = binomial()),
      newdata = test, type = "response"
    ))
    logistic$predicted_class <- ifelse(logistic$predicted_prob >= 0.5, "high", "low")
    metrics <- rbind(metrics, data.frame(
      model = "logistic", metric = "accuracy",
      value = mean(logistic$predicted_class == test$demand_level)
    ))
    if (length(predictors)) {
      train_x <- scale(train[predictors])
      test_x <- scale(test[predictors], center = attr(train_x, "scaled:center"),
                      scale = attr(train_x, "scaled:scale"))
      k <- min(23L, nrow(train))
      if (k %% 2L == 0L) k <- k - 1L
      knn <- test
      predicted <- class::knn(
        train = train_x, test = test_x, cl = factor(train$demand_level), k = k, prob = TRUE
      )
      knn$predicted_class <- as.character(predicted)
      votes <- attr(predicted, "prob")
      knn$predicted_prob <- ifelse(knn$predicted_class == "high", votes, 1 - votes)
      metrics <- rbind(metrics, data.frame(
        model = "knn", metric = "accuracy", value = mean(knn$predicted_class == test$demand_level)
      ))
    }
  }

  metrics$train_last_date <- split$cutoff
  metrics$test_first_date <- min(test$rent_date)
  metrics$train_hours <- nrow(train)
  metrics$test_hours <- nrow(test)
  metrics$high_threshold <- split$high_threshold
  list(regression = regression, logistic = logistic, knn = knn, metrics = metrics)
}
