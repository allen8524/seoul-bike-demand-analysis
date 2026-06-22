# 데이터 안내

GitHub 일반 업로드 제한을 고려하여 전체 원본 CSV와 전체 전처리 CSV는 저장소에 포함하지 않았습니다.

## 원본 데이터
- 데이터명: 서울특별시 공공자전거 이용정보(시간대별)_202512.csv
- 출처: 공공데이터포털(data.go.kr)
- 실행 시 필요한 위치: `data/raw/hms_bike_hourly_202512.csv`

## 포함 파일
- `sample/hms_bike_hourly_202512_sample.csv`: 원본 데이터 샘플 1,000행
- `sample/hms_bike_hourly_final_sample.csv`: 전처리 결과 샘플 1,000행

## 제외한 대용량 파일
- `hms_bike_hourly_202512.csv`
- `hms_bike_hourly_final.csv`
- `hms_bike_daily_202512.csv`

대용량 파일은 GitHub에 직접 올리지 말고, 필요하면 Google Drive, 공공데이터포털 링크, Git LFS 등을 사용하세요.
