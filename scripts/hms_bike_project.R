# Seoul Public Bike Demand Analysis
# 서울 공공자전거 이용 패턴 기반 수요 예측 및 이용자 유형 분석

library(dplyr)
library(ggplot2)
library(class)

set.seed(2026)

# 실행 위치: 프로젝트 루트 기준
raw_path <- "data/raw/hms_bike_hourly_202512.csv"
processed_path <- "data/processed/hms_bike_hourly_final.csv"
results_dir <- "results"
figures_dir <- "figures"

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(raw_path)) {
  stop("원본 데이터가 없습니다. data/raw/hms_bike_hourly_202512.csv 파일을 추가한 뒤 실행하세요.")
}

# 1. 데이터 전처리 ---------------------------------------------------------
bike_hourly <- read.csv(raw_path, fileEncoding = "CP949")

colnames(bike_hourly) <- c(
  "rent_date", "rent_hour", "station_id", "station_name", "ticket_type",
  "gender", "age_group", "use_count", "exercise", "carbon",
  "distance_m", "use_time_min"
)

bike_final <- bike_hourly %>%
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
    weekday = weekdays(rent_date)
  ) %>%
  filter(
    !is.na(use_count), !is.na(exercise), !is.na(carbon),
    !is.na(distance_m), !is.na(use_time_min),
    distance_m > 0, use_time_min > 0,
    distance_m <= 30000, use_time_min <= 240
  )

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

# 3. 다중선형회귀 ----------------------------------------------------------
regression_data <- bike_final %>%
  group_by(rent_date, rent_hour, weekday) %>%
  summarise(
    total_use = sum(use_count, na.rm = TRUE),
    avg_distance = mean(distance_m, na.rm = TRUE),
    avg_use_time = mean(use_time_min, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    morning_peak = ifelse(rent_hour >= 7 & rent_hour <= 9, 1, 0),
    evening_peak = ifelse(rent_hour >= 17 & rent_hour <= 19, 1, 0),
    weekend = ifelse(weekday %in% c("토요일", "일요일"), 1, 0)
  )

regression_model <- lm(
  total_use ~ rent_hour + morning_peak + evening_peak + weekend + avg_distance + avg_use_time,
  data = regression_data
)

regression_data$predicted_use <- predict(regression_model, newdata = regression_data)
write.csv(regression_data, file.path(results_dir, "hms_regression_result.csv"), row.names = FALSE, fileEncoding = "CP949")

prediction_plot <- ggplot(regression_data, aes(x = total_use, y = predicted_use)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "실제 이용건수와 예측 이용건수 비교", x = "실제 총 이용건수", y = "예측 총 이용건수") +
  theme_minimal()
ggsave(file.path(figures_dir, "regression_actual_vs_predicted.png"), prediction_plot, width = 7, height = 6, dpi = 150)

# 4. 로지스틱 회귀 ---------------------------------------------------------
logistic_data <- regression_data %>%
  select(rent_date, rent_hour, weekday, total_use, avg_distance, avg_use_time, morning_peak, evening_peak, weekend)

high_standard <- quantile(logistic_data$total_use, 0.75, na.rm = TRUE)

logistic_data <- logistic_data %>%
  mutate(
    demand_level = ifelse(total_use >= high_standard, "high", "low"),
    demand_binary = ifelse(demand_level == "high", 1, 0),
    row_id = row_number()
  )

train_data <- logistic_data %>%
  group_by(demand_level) %>%
  sample_frac(0.7) %>%
  ungroup()

test_data <- logistic_data %>%
  filter(!(row_id %in% train_data$row_id))

logistic_model <- glm(
  demand_binary ~ rent_hour + morning_peak + evening_peak + weekend + avg_distance + avg_use_time,
  data = train_data,
  family = binomial
)

test_data$predicted_prob <- predict(logistic_model, newdata = test_data, type = "response")
test_data$predicted_class <- ifelse(test_data$predicted_prob >= 0.5, "high", "low")
write.csv(test_data, file.path(results_dir, "hms_logistic_result.csv"), row.names = FALSE, fileEncoding = "CP949")

logistic_plot <- ggplot(test_data, aes(x = total_use, y = predicted_prob)) +
  geom_point(alpha = 0.6) +
  labs(title = "로지스틱 회귀분석: 총 이용건수와 고수요 예측 확률", x = "총 이용건수", y = "고수요 예측 확률") +
  theme_minimal()
ggsave(file.path(figures_dir, "logistic_prediction_probability.png"), logistic_plot, width = 8, height = 5, dpi = 150)

# 5. K-means 군집분석 ------------------------------------------------------
station_summary <- bike_final %>%
  group_by(station_id, station_name) %>%
  summarise(
    total_use = sum(use_count, na.rm = TRUE),
    avg_distance = mean(distance_m, na.rm = TRUE),
    avg_use_time = mean(use_time_min, na.rm = TRUE),
    morning_use = sum(use_count[rent_hour >= 7 & rent_hour <= 9], na.rm = TRUE),
    evening_use = sum(use_count[rent_hour >= 17 & rent_hour <= 19], na.rm = TRUE),
    weekend_use = sum(use_count[weekday %in% c("토요일", "일요일")], na.rm = TRUE),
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

cluster_scaled <- scale(cluster_data)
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

# 6. KNN 분류 --------------------------------------------------------------
knn_data <- logistic_data %>%
  mutate(demand_level = as.factor(demand_level))

train_data <- knn_data %>%
  group_by(demand_level) %>%
  sample_frac(0.7) %>%
  ungroup()

test_data <- knn_data %>%
  filter(!(row_id %in% train_data$row_id))

knn_features <- c("rent_hour", "morning_peak", "evening_peak", "weekend", "avg_distance", "avg_use_time")

train_x <- train_data %>% select(all_of(knn_features))
test_x <- test_data %>% select(all_of(knn_features))
train_y <- train_data$demand_level
test_y <- test_data$demand_level

train_scaled <- scale(train_x)
test_scaled <- scale(test_x, center = attr(train_scaled, "scaled:center"), scale = attr(train_scaled, "scaled:scale"))

k_value <- 23
knn_pred <- knn(train = train_scaled, test = test_scaled, cl = train_y, k = k_value, prob = TRUE)

test_data$predicted_class <- knn_pred
knn_prob <- attr(knn_pred, "prob")
test_data$predicted_prob <- ifelse(test_data$predicted_class == "high", knn_prob, 1 - knn_prob)
write.csv(test_data, file.path(results_dir, "hms_knn_result.csv"), row.names = FALSE, fileEncoding = "CP949")

knn_result_plot <- ggplot(test_data, aes(x = total_use, y = predicted_prob)) +
  geom_point(alpha = 0.6) +
  labs(title = "KNN 분류분석: 총 이용건수와 고수요 예측 확률", x = "총 이용건수", y = "고수요 예측 확률") +
  theme_minimal()
ggsave(file.path(figures_dir, "knn_prediction_probability.png"), knn_result_plot, width = 8, height = 5, dpi = 150)

print("분석이 완료되었습니다. results/와 figures/ 폴더를 확인하세요.")
