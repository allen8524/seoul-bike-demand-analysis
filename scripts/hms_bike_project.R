# Seoul Public Bike Demand Analysis
# 서울 공공자전거 이용 패턴 기반 수요 예측 및 이용자 유형 분석

library(dplyr)
library(ggplot2)
source("scripts/bike_forecast.R")

set.seed(2026)

raw_path <- Sys.getenv("BIKE_INPUT", "data/raw/hms_bike_hourly_202512.csv")
sample_path <- "data/sample/hms_bike_hourly_202512_sample.csv"
if (!file.exists(raw_path) && !nzchar(Sys.getenv("BIKE_INPUT"))) {
  raw_path <- sample_path
}
if (!file.exists(raw_path)) stop("입력 CSV가 없습니다: ", raw_path)
sample_mode <- identical(normalizePath(raw_path), normalizePath(sample_path))
out_dir <- Sys.getenv("BIKE_OUTPUT_DIR", file.path("artifacts", if (sample_mode) "sample" else "full"))
processed_path <- file.path(out_dir, "data", "hms_bike_hourly_final.csv")
results_dir <- file.path(out_dir, "results")
figures_dir <- file.path(out_dir, "figures")

for (dir in c(dirname(processed_path), results_dir, figures_dir)) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
}
if (sample_mode) message("번들 샘플 모드: 전체 월을 대표하지 않습니다.")
csv_encoding <- Sys.getenv("BIKE_INPUT_ENCODING", if (sample_mode) "UTF-8-BOM" else "CP949")
bike_hourly <- read.csv(raw_path, fileEncoding = csv_encoding)
if (ncol(bike_hourly) != 12L) stop("입력 CSV는 12개 열이 필요합니다.")

colnames(bike_hourly) <- c(
  "rent_date", "rent_hour", "station_id", "station_name", "ticket_type",
  "gender", "age_group", "use_count", "exercise", "carbon",
  "distance_m", "use_time_min"
)

bike_valid <- bike_hourly %>%
  select(-gender) %>%
  mutate(
    rent_date = as.Date(rent_date),
    rent_hour = as.numeric(rent_hour),
    station_id = as.numeric(station_id),
    ticket_type = ifelse(ticket_type == "" | is.na(ticket_type), "unknown", ticket_type),
    age_group = ifelse(age_group == "" | is.na(age_group), "unknown", age_group),
    use_count = as.numeric(use_count),
    exercise = suppressWarnings(as.numeric(gsub(",", "", exercise))),
    carbon = suppressWarnings(as.numeric(gsub(",", "", carbon))),
    distance_m = suppressWarnings(as.numeric(gsub(",", "", distance_m))),
    use_time_min = suppressWarnings(as.numeric(gsub(",", "", use_time_min))),
    weekday = weekday_kr(rent_date),
    weekend = as.POSIXlt(rent_date, tz = "UTC")$wday %in% c(0L, 6L)
  ) %>%
  filter(!is.na(rent_date), !is.na(rent_hour), rent_hour %in% 0:23,
         is.finite(use_count), use_count >= 0)
if (!nrow(bike_valid)) stop("날짜, 시간과 이용건수가 유효한 행이 없습니다.")

bike_final <- bike_valid %>%
  filter(
    is.finite(exercise), is.finite(carbon), is.finite(distance_m), is.finite(use_time_min),
    !is.na(distance_m), !is.na(use_time_min),
    distance_m > 0, use_time_min > 0,
    distance_m <= 30000, use_time_min <= 240
  )

if (!nrow(bike_final)) stop("이용 요약에 필요한 유효한 이동 기록이 없습니다.")

avg_use_count <- mean(bike_final$use_count, na.rm = TRUE)

bike_final <- bike_final %>%
  mutate(demand_level = ifelse(use_count >= avg_use_count, "high", "low"))

write.csv(bike_final, processed_path, row.names = FALSE, fileEncoding = "CP949")

# 2. 기초 시각화 및 요약 ---------------------------------------------------
hour_summary <- bike_final %>%
  group_by(rent_hour) %>%
  summarise(total_use = sum(use_count, na.rm = TRUE), .groups = "drop") %>%
  arrange(rent_hour)
write.csv(hour_summary, file.path(results_dir, "hms_hour_summary.csv"), row.names = FALSE, fileEncoding = "CP949")

hour_plot <- ggplot(hour_summary, aes(x = rent_hour, y = total_use)) +
  geom_col() +
  labs(title = "시간대별 공공자전거 이용건수", x = "대여시간", y = "총 이용건수") +
  theme_minimal()
ggsave(file.path(figures_dir, "hourly_usage.png"), hour_plot, width = 10, height = 5, dpi = 150)

daily_summary <- bike_final %>%
  group_by(rent_date, weekday) %>%
  summarise(daily_use = sum(use_count, na.rm = TRUE), .groups = "drop")

weekday_avg_summary <- daily_summary %>%
  group_by(weekday) %>%
  summarise(avg_daily_use = mean(daily_use, na.rm = TRUE), .groups = "drop")

weekday_avg_summary$weekday <- factor(
  weekday_avg_summary$weekday,
  levels = c("월요일", "화요일", "수요일", "목요일", "금요일", "토요일", "일요일")
)
write.csv(weekday_avg_summary, file.path(results_dir, "hms_weekday_avg_summary.csv"), row.names = FALSE, fileEncoding = "CP949")

weekday_avg_plot <- ggplot(weekday_avg_summary, aes(x = weekday, y = avg_daily_use)) +
  geom_col() +
  labs(title = "요일별 하루 평균 공공자전거 이용건수", x = "요일", y = "하루 평균 이용건수") +
  theme_minimal()
ggsave(file.path(figures_dir, "weekday_average_usage.png"), weekday_avg_plot, width = 8, height = 5, dpi = 150)

age_summary <- bike_final %>%
  group_by(age_group) %>%
  summarise(total_use = sum(use_count, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_use))
write.csv(age_summary, file.path(results_dir, "hms_age_summary.csv"), row.names = FALSE, fileEncoding = "CP949")

age_plot <- ggplot(age_summary, aes(x = reorder(age_group, -total_use), y = total_use)) +
  geom_col() +
  labs(title = "연령대별 공공자전거 이용건수", x = "연령대", y = "총 이용건수") +
  theme_minimal()
ggsave(file.path(figures_dir, "age_group_usage.png"), age_plot, width = 8, height = 5, dpi = 150)

ticket_summary <- bike_final %>%
  group_by(ticket_type) %>%
  summarise(total_use = sum(use_count, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_use))
write.csv(ticket_summary, file.path(results_dir, "hms_ticket_summary.csv"), row.names = FALSE, fileEncoding = "CP949")

ticket_plot <- ggplot(ticket_summary, aes(x = reorder(ticket_type, -total_use), y = total_use)) +
  geom_col() +
  labs(title = "대여구분별 공공자전거 이용건수", x = "대여구분", y = "총 이용건수") +
  theme_minimal()
ggsave(file.path(figures_dir, "ticket_type_usage.png"), ticket_plot, width = 9, height = 5, dpi = 150)

# 3. 시간순 예측 검증
hourly <- bike_valid %>%
  group_by(rent_date, rent_hour) %>%
  summarise(total_use = sum(use_count), .groups = "drop") %>%
  arrange(rent_date, rent_hour)
split <- prepare_forecast(hourly)
file_names <- c("hms_regression_result.csv", "hms_logistic_result.csv",
                "hms_knn_result.csv", "hms_forecast_metrics.csv")
figure_names <- c("regression_actual_vs_predicted.png",
                  "logistic_prediction_probability.png", "knn_prediction_probability.png")
status_path <- file.path(results_dir, "forecast_status.txt")
unlink(c(file.path(results_dir, file_names), file.path(figures_dir, figure_names)))

if (is.null(split)) {
  message("예측 평가 생략: 날짜가 다른 관측과 충분한 시간 자료가 필요합니다.")
  writeLines("SKIPPED: insufficient distinct days or hourly observations", status_path)
} else {
  evaluated <- run_forecasts(split)
  write.csv(evaluated$metrics, file.path(results_dir, "hms_forecast_metrics.csv"), row.names = FALSE)
  writeLines(c("EVALUATED: chronological holdout",
               paste("Logistic:", if (is.null(evaluated$logistic)) "SKIPPED: one training class" else "EVALUATED"),
               paste("KNN:", if (is.null(evaluated$knn)) "SKIPPED: no class or predictor variation" else "EVALUATED")),
             status_path)
  write.csv(evaluated$regression, file.path(results_dir, file_names[[1]]),
            row.names = FALSE, fileEncoding = "CP949")
  prediction_plot <- ggplot(evaluated$regression, aes(x = total_use, y = predicted_use)) +
    geom_point(alpha = 0.5) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
    labs(title = "평가 기간 실제 이용건수와 예측 이용건수", x = "실제 총 이용건수", y = "예측 총 이용건수") +
    theme_minimal()
  ggsave(file.path(figures_dir, figure_names[[1]]), prediction_plot, width = 7, height = 6, dpi = 150)

  save_classification <- function(result, csv_name, figure_name, title) {
    if (is.null(result)) return(invisible(NULL))
    write.csv(result, file.path(results_dir, csv_name), row.names = FALSE, fileEncoding = "CP949")
    figure <- ggplot(result, aes(x = total_use, y = predicted_prob)) +
      geom_point(alpha = 0.6) +
      labs(title = title, x = "실제 총 이용건수", y = "고수요 예측 확률") +
      theme_minimal()
    ggsave(file.path(figures_dir, figure_name), figure, width = 8, height = 5, dpi = 150)
  }
  save_classification(evaluated$logistic, file_names[[2]], figure_names[[2]], "로지스틱 회귀 평가")
  save_classification(evaluated$knn, file_names[[3]], figure_names[[3]], "KNN 평가")
}

# 5. K-means 군집분석 ------------------------------------------------------
station_summary <- bike_final %>%
  group_by(station_id, station_name) %>%
  summarise(
    total_use = sum(use_count, na.rm = TRUE),
    avg_distance = mean(distance_m, na.rm = TRUE),
    avg_use_time = mean(use_time_min, na.rm = TRUE),
    morning_use = sum(use_count[rent_hour >= 7 & rent_hour <= 9], na.rm = TRUE),
    evening_use = sum(use_count[rent_hour >= 17 & rent_hour <= 19], na.rm = TRUE),
    weekend_use = sum(use_count[weekend], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    morning_ratio = morning_use / total_use,
    evening_ratio = evening_use / total_use,
    weekend_ratio = weekend_use / total_use,
    log_total_use = log1p(total_use)
  ) %>%
  filter(
    total_use >= 50,
    !is.na(avg_distance), !is.na(avg_use_time),
    !is.na(morning_ratio), !is.na(evening_ratio), !is.na(weekend_ratio)
  )

cluster_data <- station_summary %>%
  select(log_total_use, avg_distance, avg_use_time, morning_ratio, evening_ratio, weekend_ratio)

cluster_vars <- vapply(cluster_data, function(x) length(unique(x)) > 1L, logical(1))
unique_stations <- nrow(unique(cluster_data[cluster_vars]))
cluster_files <- c("hms_kmeans_station_cluster.csv", "hms_kmeans_cluster_summary.csv")
cluster_figures <- c("kmeans_station_cluster.png", "kmeans_cluster_avg_usage.png")
unlink(c(file.path(results_dir, cluster_files), file.path(figures_dir, cluster_figures)))
if (sample_mode || nrow(cluster_data) < 4L || !any(cluster_vars) || unique_stations < 3L) {
  message("군집 평가 생략: 전체 기간의 서로 다른 대여소 기록이 필요합니다.")
  writeLines("SKIPPED: sample run or insufficient distinct stations",
             file.path(results_dir, "cluster_status.txt"))
} else {
  writeLines("EVALUATED: descriptive station clusters", file.path(results_dir, "cluster_status.txt"))
  cluster_scaled <- scale(cluster_data[cluster_vars])
  kmeans_model <- kmeans(cluster_scaled, centers = 3, nstart = 25)

  station_cluster <- station_summary %>%
    mutate(cluster = as.factor(kmeans_model$cluster))

  cluster_summary <- station_cluster %>%
    group_by(cluster) %>%
    summarise(
      station_count = n(),
      avg_total_use = mean(total_use, na.rm = TRUE),
      avg_distance = mean(avg_distance, na.rm = TRUE),
      avg_use_time = mean(avg_use_time, na.rm = TRUE),
      avg_morning_ratio = mean(morning_ratio, na.rm = TRUE),
      avg_evening_ratio = mean(evening_ratio, na.rm = TRUE),
      avg_weekend_ratio = mean(weekend_ratio, na.rm = TRUE),
      .groups = "drop"
    )

  write.csv(station_cluster, file.path(results_dir, "hms_kmeans_station_cluster.csv"), row.names = FALSE, fileEncoding = "CP949")
  write.csv(cluster_summary, file.path(results_dir, "hms_kmeans_cluster_summary.csv"), row.names = FALSE, fileEncoding = "CP949")

  cluster_plot <- ggplot(station_cluster, aes(x = avg_distance, y = avg_use_time, size = total_use, shape = cluster)) +
    geom_point(alpha = 0.6) +
    labs(title = "대여소별 K-means 군집분석 결과", x = "평균 이동거리(m)", y = "평균 이용시간(분)", size = "총 이용건수", shape = "군집") +
    theme_minimal()
  ggsave(file.path(figures_dir, "kmeans_station_cluster.png"), cluster_plot, width = 8, height = 6, dpi = 150)

  cluster_bar_plot <- ggplot(cluster_summary, aes(x = cluster, y = avg_total_use)) +
    geom_col() +
    labs(title = "군집별 평균 이용건수", x = "군집", y = "평균 이용건수") +
    theme_minimal()
  ggsave(file.path(figures_dir, "kmeans_cluster_avg_usage.png"), cluster_bar_plot, width = 7, height = 5, dpi = 150)
}

message("분석 결과: ", out_dir)
