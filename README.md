<div align="center">

# 자동차 사출성형 불량 원인 규명: 공정 변수의 문제인가, 구조의 문제인가

**같은 설비에서 만드는 두 부품의 불량률이 4.4배 차이 난다. 공정을 고치면 될까, 설계를 봐야 할까?**

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![caret](https://img.shields.io/badge/caret-grey)
![rpart](https://img.shields.io/badge/rpart-grey)
![randomForest](https://img.shields.io/badge/randomForest-grey)

단국대학교 데이터마이닝및실습 수업 프로젝트 · 4인 팀 · **주제 선정 · 발표** · 2026.04 – 05

</div>

## 누구를 위한 분석인가

**사출성형 공장의 품질 담당자**는 불량이 늘면 온도나 압력 같은 공정 변수부터 손보기 쉬워요. 그런데 불량의 진짜 원인이 금형이나 부품 구조에 있다면, 공정을 아무리 바꿔도 비용만 들고 불량은 줄지 않아요.

그래서 이 분석은 **"불량을 잘 맞히는 모델 만들기"가 아니라 "모델이 불량을 맞힐 수 있는지 자체를 진단 도구로 쓰기"**를 목표로 했어요. 같은 알고리즘과 전처리를 두 제품에 똑같이 적용하고, 성능 차이로 불량 원인의 성격을 추론했어요.

## 데이터

[KAMP(한국제조데이터센터)](https://www.kamp-ai.kr) 자동차 사출성형 공정 데이터예요. 재배포를 피하려고 레포에는 넣지 않았어요.

| | CN7 (아반떼) | RG3 (제네시스) |
|---|---|---|
| 생산 설비 | 650톤 우진2호기 (같은 설비) | 650톤 우진2호기 (같은 설비) |
| 전체 shot | 6,736 | 1,256 |
| 불량 | 39건 (0.58%) | 32건 (2.55%) |

shot마다 공정 변수 36개(시간·압력·온도·위치/속도)가 기록돼 있어요.

## 데이터에서 먼저 확인한 3가지

1. **클래스 불균형**: 모두 양품이라고 찍어도 정확도가 99.42%예요. 그래서 정확도 대신 Recall, F1, AUC를 보고, 불량을 놓치는 비용을 더 크게 주는 Cost-Sensitive 가중치를 썼어요.
2. **제품 간 공정 조건 차이**: 사출 시간이 CN7 9.58초, RG3 1.06초로 9배 차이가 나요. 함께 표준화하면 RG3의 정상값이 이상치가 되기 때문에 제품별로 따로 표준화했어요.
3. **시계열 구조**: 앞 shot이 다음 shot에 영향을 줘요 (Filling_Time lag-1 자기상관 CN7 0.77, RG3 0.86). 시간순 분할이 이상적이지만 불량이 너무 적어서 층화 랜덤 분할을 쓰고, 이 점을 한계로 남겼어요.

## 결과

| 항목 | CN7 | RG3 |
|---|---|---|
| Decision Tree F1 | 0.64 | 0.06 |
| Random Forest AUC | **0.9888** | **0.5798** (랜덤 수준) |
| Random Forest Recall (threshold 0.3) | 0.5455 | 0 |
| 핵심 변수 | Plasticizing_Position | 일관된 변수 없음 |
| 결론 | **공정 최적화로 개선 가능** | **구조적 요인 재검토 필요** |

- **CN7**: 공정 변수만으로 불량을 구분할 수 있었어요. Plasticizing_Position, Hopper_Temperature 같은 변수를 관리하면 불량률을 낮출 수 있어요.
- **RG3**: OOB, 테스트, AUC, t-test 모든 단계에서 불량을 설명하는 패턴이 나오지 않았어요. RG3의 주요 불량 사유는 가스(22건)인데, 지금 수집하는 공정 변수 바깥(금형 벤트, 이형제 등)을 봐야 한다는 결론이에요.

## 코드 구성 (`injection_defect_analysis.R`)

| 단계 | 내용 |
|---|---|
| STEP 1 | 제품별 불량 현황 |
| STEP 2 | EDA, 자기상관(ACF) |
| STEP 3 | 제품별 표준화, 층화 분할, 불량 가중치 |
| STEP 4 | Cost-Sensitive Decision Tree (rpart) |
| STEP 5.1 | CN7: Random Forest, 상위 변수 로지스틱 회귀, Boxplot, t-test |
| STEP 5.2 | RG3: 같은 절차로 "패턴 없음" 검증 |

```r
# labeled_data.csv(KAMP 원본)를 같은 폴더에 두고 실행
install.packages(c("tidyverse", "caret", "rpart", "rpart.plot", "gridExtra", "pROC", "randomForest"))
source("injection_defect_analysis.R")
```

## 📄 자료

| 파일 | 내용 |
|---|---|
| [발표자료_사출성형_불량원인.pdf](docs/발표자료_사출성형_불량원인.pdf) | 2026.04.29 수업 발표 자료 |
| [최종보고서_사출성형_불량원인.pdf](docs/최종보고서_사출성형_불량원인.pdf) | 데이터마이닝및실습 최종 보고서 (학번은 가렸어요) |
