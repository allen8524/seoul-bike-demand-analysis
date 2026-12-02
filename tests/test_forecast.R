source("scripts/bike_forecast.R")

saturday <- as.Date("2025-12-06")
monday <- as.Date("2025-12-08")
stopifnot(identical(weekday_kr(c(saturday, monday)), c("토요일", "월요일")))
stopifnot(identical(calendar_features(c(saturday, monday), c(8, 8))$weekend, c(1L, 0L)))
stopifnot(is.null(prepare_forecast(data.frame(rent_date = saturday, rent_hour = 0, total_use = 100))))

hours <- expand.grid(rent_hour = 0:23, rent_date = seq(as.Date("2025-12-01"), by = "day", length.out = 14))
hours$total_use <- 15 + hours$rent_hour * 2 + (as.integer(hours$rent_date) %% 6) * 8
hours$distance_m <- seq_len(nrow(hours))
hours$use_time_min <- seq_len(nrow(hours))
split <- prepare_forecast(hours)
stopifnot(max(split$train$rent_date) < min(split$test$rent_date))
stopifnot(isTRUE(all.equal(split$high_threshold, unname(quantile(split$train$total_use, 0.75)))))
stopifnot(!any(c("distance_m", "use_time_min") %in% names(split$train)))
set.seed(2026)
first <- run_forecasts(split)

hours$total_use[hours$rent_date > split$cutoff] <- hours$total_use[hours$rent_date > split$cutoff] + 1000
shifted <- prepare_forecast(hours)
set.seed(2026)
second <- run_forecasts(shifted)
stopifnot(identical(split$train, shifted$train), identical(split$high_threshold, shifted$high_threshold))
stopifnot(isTRUE(all.equal(first$regression$predicted_use, second$regression$predicted_use)))
stopifnot(isTRUE(all.equal(first$logistic$predicted_prob, second$logistic$predicted_prob)))
stopifnot(isTRUE(all.equal(first$knn$predicted_prob, second$knn$predicted_prob)))
stopifnot(is.finite(first$metrics$value[1]), all(is.finite(first$metrics$value)))
cat("Passed: Korean weekdays, chronological split, prediction independence, train-only threshold, finite metrics\n")
