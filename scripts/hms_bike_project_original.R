# 코드 1: 시간대별 공공자전거 데이터 전처리 및 분석용 데이터 생성

library(dplyr)
library(ggplot2)
library(class)

bike_hourly <- read.csv("hms_bike_hourly_202512.csv", fileEncoding = "CP949")

colnames(bike_hourly) <- c(
  "rent_date",
  "rent_hour",
  "station_id",
  "station_name",
  "ticket_type",
  "gender",
  "age_group",
  "use_count",
  "exercise",
  "carbon",
  "distance_m",
  "use_time_min"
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
    !is.na(use_count),
    !is.na(exercise),
    !is.na(carbon),
    !is.na(distance_m),
    !is.na(use_time_min),
    distance_m > 0,
    use_time_min > 0,
    distance_m <= 30000,
    use_time_min <= 240
  )

avg_use_count <- mean(bike_final$use_count, na.rm = TRUE)

bike_final <- bike_final %>%
  mutate(
    demand_level = ifelse(use_count >= avg_use_count, "high", "low")
  )

head(bike_final)
str(bike_final)
summary(bike_final)

write.csv(
  bike_final,
  "hms_bike_hourly_final.csv",
  row.names = FALSE,
  fileEncoding = "CP949"
)


# 코드 2: 공공자전거 이용 패턴 기초 시각화

table(bike_final$demand_level)
prop.table(table(bike_final$demand_level))

hour_summary <- bike_final %>%
  group_by(rent_hour) %>%
  summarise(total_use = sum(use_count, na.rm = TRUE), .groups = "drop") %>%
  arrange(rent_hour)

hour_plot <- ggplot(hour_summary, aes(x = rent_hour, y = total_use)) +
  geom_col() +
  labs(
    title = "시간대별 공공자전거 이용건수",
    x = "대여시간",
    y = "총 이용건수"
  ) +
  theme_minimal()

print(hour_plot)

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

weekday_avg_plot <- ggplot(weekday_avg_summary, aes(x = weekday, y = avg_daily_use)) +
  geom_col() +
  labs(
    title = "요일별 하루 평균 공공자전거 이용건수",
    x = "요일",
    y = "하루 평균 이용건수"
  ) +
  theme_minimal()

print(weekday_avg_plot)

age_summary <- bike_final %>%
  group_by(age_group) %>%
  summarise(total_use = sum(use_count, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_use))

age_plot <- ggplot(age_summary, aes(x = reorder(age_group, -total_use), y = total_use)) +
  geom_col() +
  labs(
    title = "연령대별 공공자전거 이용건수",
    x = "연령대",
    y = "총 이용건수"
  ) +
  theme_minimal()

print(age_plot)

ticket_summary <- bike_final %>%
  group_by(ticket_type) %>%
  summarise(total_use = sum(use_count, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total_use))

ticket_plot <- ggplot(ticket_summary, aes(x = reorder(ticket_type, -total_use), y = total_use)) +
  geom_col() +
  labs(
    title = "대여구분별 공공자전거 이용건수",
    x = "대여구분",
    y = "총 이용건수"
  ) +
  theme_minimal()

print(ticket_plot)

set.seed(2026)

scatter_data <- bike_final %>%
  sample_n(min(10000, nrow(bike_final)))

distance_time_plot <- ggplot(scatter_data, aes(x = distance_m, y = use_time_min)) +
  geom_point(alpha = 0.3) +
  labs(
    title = "이동거리와 이용시간의 관계",
    x = "이동거리(m)",
    y = "이용시간(분)"
  ) +
  theme_minimal()

print(distance_time_plot)


# 코드 3: 다중선형회귀 분석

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

summary(regression_model)

model_coef <- coef(regression_model)

regression_equation <- sprintf(
  "total_use = %.2f + (%.2f * rent_hour) + (%.2f * morning_peak) + (%.2f * evening_peak) + (%.2f * weekend) + (%.4f * avg_distance) + (%.2f * avg_use_time)",
  model_coef["(Intercept)"],
  model_coef["rent_hour"],
  model_coef["morning_peak"],
  model_coef["evening_peak"],
  model_coef["weekend"],
  model_coef["avg_distance"],
  model_coef["avg_use_time"]
)

print(regression_equation)

regression_data$predicted_use <- predict(regression_model, newdata = regression_data)

prediction_plot <- ggplot(regression_data, aes(x = total_use, y = predicted_use)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "실제 이용건수와 예측 이용건수 비교",
    x = "실제 총 이용건수",
    y = "예측 총 이용건수"
  ) +
  theme_minimal()

print(prediction_plot)


# 코드 4: 로지스틱 회귀분석

logistic_data <- regression_data %>%
  select(rent_date, rent_hour, weekday, total_use, avg_distance, avg_use_time, morning_peak, evening_peak, weekend)

high_standard <- quantile(logistic_data$total_use, 0.75, na.rm = TRUE)

logistic_data <- logistic_data %>%
  mutate(
    demand_level = ifelse(total_use >= high_standard, "high", "low"),
    demand_binary = ifelse(demand_level == "high", 1, 0),
    row_id = row_number()
  )

table(logistic_data$demand_level)
prop.table(table(logistic_data$demand_level))

set.seed(2026)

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

summary(logistic_model)

test_data$predicted_prob <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

test_data$predicted_class <- ifelse(test_data$predicted_prob >= 0.5, "high", "low")

logistic_matrix <- table(
  Actual = test_data$demand_level,
  Predicted = test_data$predicted_class
)

print(logistic_matrix)

logistic_accuracy <- mean(test_data$demand_level == test_data$predicted_class)

print(paste("Logistic Accuracy:", round(logistic_accuracy, 4)))

logistic_plot <- ggplot(test_data, aes(x = total_use, y = predicted_prob)) +
  geom_point(alpha = 0.6) +
  labs(
    title = "로지스틱 회귀분석: 총 이용건수와 고수요 예측 확률",
    x = "총 이용건수",
    y = "고수요 예측 확률"
  ) +
  theme_minimal()

print(logistic_plot)


# 코드 5: K-means 군집분석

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
    !is.na(avg_distance),
    !is.na(avg_use_time),
    !is.na(morning_ratio),
    !is.na(evening_ratio),
    !is.na(weekend_ratio)
  )

cluster_data <- station_summary %>%
  select(
    log_total_use,
    avg_distance,
    avg_use_time,
    morning_ratio,
    evening_ratio,
    weekend_ratio
  )

cluster_scaled <- scale(cluster_data)

set.seed(2026)

kmeans_model <- kmeans(
  cluster_scaled,
  centers = 3,
  nstart = 25
)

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

print(cluster_summary)

cluster_plot <- ggplot(
  station_cluster,
  aes(x = avg_distance, y = avg_use_time, size = total_use, shape = cluster)
) +
  geom_point(alpha = 0.6) +
  labs(
    title = "대여소별 K-means 군집분석 결과",
    x = "평균 이동거리(m)",
    y = "평균 이용시간(분)",
    size = "총 이용건수",
    shape = "군집"
  ) +
  theme_minimal()

print(cluster_plot)

cluster_bar_plot <- ggplot(cluster_summary, aes(x = cluster, y = avg_total_use)) +
  geom_col() +
  labs(
    title = "군집별 평균 이용건수",
    x = "군집",
    y = "평균 이용건수"
  ) +
  theme_minimal()

print(cluster_bar_plot)


# 코드 6: KNN 분류분석

knn_data <- logistic_data %>%
  mutate(demand_level = as.factor(demand_level))

set.seed(2026)

train_data <- knn_data %>%
  group_by(demand_level) %>%
  sample_frac(0.7) %>%
  ungroup()

test_data <- knn_data %>%
  filter(!(row_id %in% train_data$row_id))

knn_features <- c(
  "rent_hour",
  "morning_peak",
  "evening_peak",
  "weekend",
  "avg_distance",
  "avg_use_time"
)

train_x <- train_data %>%
  select(all_of(knn_features))

test_x <- test_data %>%
  select(all_of(knn_features))

train_y <- train_data$demand_level
test_y <- test_data$demand_level

train_scaled <- scale(train_x)

test_scaled <- scale(
  test_x,
  center = attr(train_scaled, "scaled:center"),
  scale = attr(train_scaled, "scaled:scale")
)

k_value <- 23

knn_pred <- knn(
  train = train_scaled,
  test = test_scaled,
  cl = train_y,
  k = k_value,
  prob = TRUE
)

test_data$predicted_class <- knn_pred

knn_prob <- attr(knn_pred, "prob")

test_data$predicted_prob <- ifelse(
  test_data$predicted_class == "high",
  knn_prob,
  1 - knn_prob
)

knn_matrix <- table(
  Actual = test_y,
  Predicted = test_data$predicted_class
)

print(knn_matrix)

knn_accuracy <- mean(test_y == test_data$predicted_class)

print(paste("K value:", k_value))
print(paste("KNN Accuracy:", round(knn_accuracy, 4)))

knn_result_plot <- ggplot(test_data, aes(x = total_use, y = predicted_prob)) +
  geom_point(alpha = 0.6) +
  labs(
    title = "KNN 분류분석: 총 이용건수와 고수요 예측 확률",
    x = "총 이용건수",
    y = "고수요 예측 확률"
  ) +
  theme_minimal()

print(knn_result_plot)

knn_class_plot <- ggplot(test_data, aes(x = demand_level, fill = predicted_class)) +
  geom_bar(position = "dodge") +
  labs(
    title = "KNN 분류분석: 실제 수요 등급과 예측 수요 등급",
    x = "실제 수요 등급",
    y = "데이터 수",
    fill = "예측 수요 등급"
  ) +
  theme_minimal()

print(knn_class_plot)