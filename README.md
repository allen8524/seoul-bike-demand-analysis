# 서울 공공자전거 이용 패턴 기반 수요 예측 및 이용자 유형 분석

2025년 12월 서울특별시 공공자전거 시간대별 이용정보를 활용하여 시간대별 수요를 예측하고, 대여소별 이용 유형을 군집화한 빅데이터 분석 프로젝트입니다.

## 프로젝트 개요

이 프로젝트는 공공자전거 이용 데이터를 전처리한 뒤 기초 시각화, 다중선형회귀, 로지스틱 회귀, K-means 군집분석, KNN 분류분석을 적용했습니다. 분석 목표는 공공자전거 수요가 집중되는 시간대와 이용자 특성을 파악하고, 고수요 여부를 예측하는 것입니다.

## 사용 데이터

- 데이터명: 서울특별시 공공자전거 이용정보(시간대별)_202512.csv
- 출처: 공공데이터포털(data.go.kr)
- 분석 기간: 2025년 12월
- 전처리 후 데이터: 1,808,648행
- 대여소 수: 2,770개

전체 원본 CSV는 저장소에 포함하지 않았습니다. 번들 샘플은 2025-12-01 00시 기록 1,000행이라 전체 월을 대표하지 않습니다. 저장소의 `results/`, `figures/`, 발표자료는 원래 분석의 보관본입니다. 현재 실행 결과는 별도 `artifacts/`에 저장됩니다.

## 분석 방법

1. 데이터 전처리
   - 성별 컬럼 제거
   - 결측치 및 숫자형 변환 불가 값 제거
   - 이동거리 30km 초과 데이터 제거
   - 이용시간 240분 초과 데이터 제거
   - 요일 변수와 수요 등급 변수 생성

2. 기초 시각화
   - 시간대별 이용건수
   - 요일별 하루 평균 이용건수
   - 연령대별 이용건수
   - 대여구분별 이용건수
   - 이동거리와 이용시간 관계

3. 예측 및 분류 분석
   - 다중선형회귀: 시간대별 총 이용건수 예측
   - 로지스틱 회귀: 고수요 여부 예측
   - KNN: 고수요·저수요 분류
   - 관측 날짜의 앞 70%로 학습하고 더 늦은 날짜에서 평가
   - 시간·출퇴근 시간대·주말처럼 예측 시 이미 아는 달력 변수만 사용
   - 고수요 기준(학습 시간대 수요의 상위 25%)과 KNN 정규화는 학습 데이터에서만 계산

4. 군집분석
   - K-means 기반 대여소 유형 분류
   - 평균 이동거리, 평균 이용시간, 출근·퇴근·주말 이용 비율 활용

## 주요 결과

| 항목 | 결과 |
|---|---|
| 최고 이용 시간대 | 오전 8시 |
| 퇴근 피크 | 오후 17시~18시 |
| 최다 이용 연령대 | 30대 |
| 최다 대여구분 | 정기권 |
| 주요 군집 | 퇴근형 고수요 대여소 |

위 표는 기존 자료의 이용 패턴을 정리한 것으로, 재설계한 예측 시험의 성능을 뜻하지 않습니다. 새 스크립트는 전체 데이터로 실행 시 평가 기간의 MAE(학습 평균 기준값 포함), 분류 정확도, 학습·평가 날짜 범위와 고수요 임계값을 리포트합니다.

## 핵심 해석

공공자전거 이용량은 오전 8시와 오후 17~18시에 집중되었습니다. 이는 따릉이가 단순 여가 목적뿐 아니라 평일 출퇴근·통학 목적의 생활 교통수단으로 사용되고 있음을 보여줍니다.

연령대는 20~40대 중심이었고, 대여구분은 정기권 이용이 압도적으로 높았습니다. K-means 군집분석에서는 대여소를 출근형 단거리형, 장거리·장시간형, 퇴근형 고수요형으로 구분할 수 있었습니다.

## 시각화 예시

### 시간대별 이용건수

![시간대별 이용건수](figures/hourly_usage.png)

### 연령대별 이용건수

![연령대별 이용건수](figures/age_group_usage.png)

### K-means 군집분석

![K-means 군집분석](figures/kmeans_station_cluster.png)

## 프로젝트 구조

```text
seoul-bike-demand-analysis/
├── README.md
├── .gitignore
├── data/
│   ├── README.md
│   ├── raw/
│   │   └── hms_bike_hourly_202512.csv        # 사용자가 직접 추가
│   ├── processed/
│   │   └── hms_bike_hourly_final.csv         # 실행 후 생성
│   └── sample/
│       ├── hms_bike_hourly_202512_sample.csv
│       └── hms_bike_hourly_final_sample.csv
├── scripts/
│   ├── install_packages.R
│   ├── hms_bike_project.R
│   └── hms_bike_project_original.R
├── results/
│   ├── hms_hour_summary.csv
│   ├── hms_age_summary.csv
│   ├── hms_ticket_summary.csv
│   ├── hms_weekday_avg_summary.csv
│   ├── hms_regression_result.csv
│   ├── hms_logistic_result.csv
│   ├── hms_kmeans_cluster_summary.csv
│   ├── hms_kmeans_station_cluster.csv
│   └── hms_knn_result.csv
├── figures/
│   └── 분석 결과 이미지
├── presentation/
│   └── seoul_bike_demand_analysis_presentation.pptx
└── docs/
    ├── github_description.txt
    └── portfolio_project_card.md
```

## 실행 방법

R 또는 RStudio에서 프로젝트 루트를 작업 디렉터리로 설정한 뒤 실행합니다.

```r
source("scripts/install_packages.R")
source("scripts/hms_bike_project.R")
```

원본이 없으면 자동으로 번들 샘플(UTF-8)을 읽고 `artifacts/sample/`에 요약을 생성합니다. 기간이 한 시간뿐이므로 예측 검증과 기간 단위 군집은 생략했다고 표시합니다.

전체 분석을 다시 실행하려면 원본 CSV(CP949)를 아래 경로에 넣습니다. 결과는 `artifacts/full/`에 생성됩니다. 기존 `results/`와 `figures/`는 덮어쓰지 않습니다.

```text
data/raw/hms_bike_hourly_202512.csv
```

입력 파일이나 인코딩을 바꾸려면 `BIKE_INPUT`, `BIKE_INPUT_ENCODING`을 지정할 수 있습니다. 예측 검증 테스트는 `Rscript tests/test_forecast.R`로 실행합니다.

## 사용 기술

- R
- dplyr
- ggplot2
- class
- 다중선형회귀
- 로지스틱 회귀
- K-means 군집분석
- KNN 분류분석

## 생성형 AI 사용

ChatGPT를 주제 선정, 분석 흐름 정리, README 구성 보조에 활용했습니다. 분석 결과 해석과 최종 검토는 프로젝트 데이터를 기준으로 확인했습니다.
