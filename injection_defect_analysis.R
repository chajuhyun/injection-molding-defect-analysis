library(tidyverse)
library(caret)
library(rpart)
library(rpart.plot)
library(gridExtra)

set.seed(42)

# 데이터 불러오기
df_raw <- read.csv("labeled_data.csv",
                   stringsAsFactors = FALSE)

# 제품 구분
df_raw$Product <- case_when(
  grepl("CN7", df_raw$PART_NAME) ~ "CN7",
  grepl("RG3", df_raw$PART_NAME) ~ "RG3",
  TRUE ~ "Other"
)

df <- df_raw %>%
  filter(Product %in% c("CN7", "RG3")) %>%
  mutate(TimeStamp = as.POSIXct(TimeStamp)) %>%
  arrange(TimeStamp)


# ── STEP 1. 기본 현황 ──────────────────────────────────────────

nrow(df)  # 7992건

defect_summary <- df %>%
  group_by(Product) %>%
  summarise(
    전체 = n(),
    불량 = sum(PassOrFail == "N"),
    양품 = sum(PassOrFail == "Y"),
    불량률 = paste0(round(불량 / 전체 * 100, 2), "%")
  )
defect_summary

# 공정변수 36개
PROCESS_COLS <- c(
  "Injection_Time", "Filling_Time", "Plasticizing_Time", "Cycle_Time",
  "Clamp_Close_Time", "Cushion_Position", "Switch_Over_Position",
  "Plasticizing_Position", "Clamp_Open_Position", "Max_Injection_Speed",
  "Max_Screw_RPM", "Average_Screw_RPM", "Max_Injection_Pressure",
  "Max_Switch_Over_Pressure", "Max_Back_Pressure", "Average_Back_Pressure",
  "Barrel_Temperature_1", "Barrel_Temperature_2", "Barrel_Temperature_3",
  "Barrel_Temperature_4", "Barrel_Temperature_5", "Barrel_Temperature_6",
  "Barrel_Temperature_7", "Hopper_Temperature",
  "Mold_Temperature_1", "Mold_Temperature_2", "Mold_Temperature_3",
  "Mold_Temperature_4", "Mold_Temperature_5", "Mold_Temperature_6",
  "Mold_Temperature_7", "Mold_Temperature_8", "Mold_Temperature_9",
  "Mold_Temperature_10", "Mold_Temperature_11", "Mold_Temperature_12"
)
length(PROCESS_COLS)  # 36


# ── STEP 2. EDA ────────────────────────────────────────────────

# 불량률 비교
p_defect <- ggplot(defect_summary, aes(x = Product, y = 불량/전체*100, fill = Product)) +
  geom_col(width = 0.45, show.legend = FALSE) +
  geom_text(aes(label = paste0(round(불량/전체*100, 2), "%\n(",
                               불량, "건 / ", 전체, "건)")),
            vjust = -0.3, fontface = "bold", size = 4.5) +
  geom_hline(yintercept = 1.0, linetype = "dashed", color = "gray50", linewidth = 0.8) +
  annotate("text", x = 1.5, y = 3.3,
           label = "4.4배 격차", color = "red", fontface = "bold", size = 5) +
  scale_fill_manual(values = c("CN7" = "#1f77b4", "RG3" = "#ff7f0e")) +
  scale_y_continuous(limits = c(0, 4.5)) +
  labs(title = "CN7 vs RG3 불량률 비교",
       subtitle = "점선: 업계 일반 기준 1%",
       x = "제품군", y = "불량률 (%)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

# 공정조건 평균 비교
process_compare <- df %>%
  group_by(Product) %>%
  summarise(
    Injection_Time    = round(mean(Injection_Time), 2),
    Filling_Time      = round(mean(Filling_Time), 2),
    Cycle_Time        = round(mean(Cycle_Time), 2),
    Max_Back_Pressure = round(mean(Max_Back_Pressure), 2)
  )
process_compare

# 통합 표준화하면 RG3 정상값이 이상치로 왜곡되는 문제 확인
inj_mean <- mean(df$Injection_Time)
inj_sd   <- sd(df$Injection_Time)

(9.58 - inj_mean) / inj_sd   # CN7 정상값 → Z = 0.43
(1.06 - inj_mean) / inj_sd   # RG3 정상값 → Z = -2.31 (이상치 판정!)

# Injection_Time 분포 → 9배 차이, 분리 필요성 확인
p_injection <- ggplot(df, aes(x = Injection_Time, fill = Product)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 60, alpha = 0.6, position = "identity") +
  geom_vline(data = process_compare,
             aes(xintercept = Injection_Time, color = Product),
             linetype = "dashed", linewidth = 1.2) +
  scale_fill_manual(values  = c("CN7" = "#1f77b4", "RG3" = "#ff7f0e")) +
  scale_color_manual(values = c("CN7" = "#1f77b4", "RG3" = "#ff7f0e")) +
  labs(title = "Injection_Time 분포 비교",
       subtitle = "9배 차이 → 제품군 분리 표준화 근거",
       x = "Injection_Time (초)", y = "밀도") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

grid.arrange(p_defect, p_injection, ncol = 2)

# ACF - 시계열 자기상관 확인
calc_acf <- function(x, lags = c(1, 2, 3, 5, 10)) {
  sapply(lags, function(lag) {
    cor(x[1:(length(x) - lag)], x[(lag + 1):length(x)], use = "complete.obs")
  })
}

lags    <- c(1, 2, 3, 5, 10)
acf_cn7 <- calc_acf(df$Filling_Time[df$Product == "CN7"], lags)
acf_rg3 <- calc_acf(df$Filling_Time[df$Product == "RG3"], lags)

acf_cn7  # CN7 lag-1 = 0.770
acf_rg3  # RG3 lag-1 = 0.860

acf_df <- data.frame(
  lag     = factor(rep(paste0("lag=", lags), 2),
                   levels = paste0("lag=", rev(lags))),
  acf_val = c(acf_cn7, acf_rg3),
  Product = rep(c("CN7", "RG3"), each = length(lags))
)

p_acf <- ggplot(acf_df, aes(x = acf_val, y = lag, fill = Product)) +
  geom_col(position = "dodge", alpha = 0.85) +
  geom_text(aes(label = round(acf_val, 2)),
            position = position_dodge(width = 0.9),
            hjust = -0.1, size = 3.5) +
  geom_vline(xintercept = 0, linewidth = 0.5) +
  scale_fill_manual(values = c("CN7" = "#1f77b4", "RG3" = "#ff7f0e")) +
  scale_x_continuous(limits = c(0, 1.0)) +
  labs(title = "Filling_Time 자기상관 분석 (ACF)",
       subtitle = "lag-1 ≈ 0.77 → 강한 시계열 연속성 확인",
       x = "자기상관 계수", y = "") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

print(p_acf)


# ── STEP 3. 전처리 ─────────────────────────────────────────────

# 제품군 분리
df_cn7 <- df %>% filter(Product == "CN7")
df_rg3 <- df %>% filter(Product == "RG3")

nrow(df_cn7); sum(df_cn7$PassOrFail == "N")  # 6736건, 불량 39건
nrow(df_rg3); sum(df_rg3$PassOrFail == "N")  # 1256건, 불량 32건


# CN7 전처리
X_cn7 <- df_cn7[, PROCESS_COLS]
y_cn7 <- factor(ifelse(df_cn7$PassOrFail == "N", "Defect", "Good"),
                levels = c("Good", "Defect"))

# 상수변수 제거
const_cn7 <- names(X_cn7)[sapply(X_cn7, function(col) length(unique(col)) <= 1)]
const_cn7   # 12개 확인
X_cn7 <- X_cn7[, !(names(X_cn7) %in% const_cn7)]
ncol(X_cn7)  # 24개 남음

# Z-score 표준화 (CN7 기준)
X_cn7 <- as.data.frame(scale(X_cn7))


# RG3 전처리
X_rg3 <- df_rg3[, PROCESS_COLS]
y_rg3 <- factor(ifelse(df_rg3$PassOrFail == "N", "Defect", "Good"),
                levels = c("Good", "Defect"))

# 상수변수 제거
const_rg3 <- names(X_rg3)[sapply(X_rg3, function(col) length(unique(col)) <= 1)]
const_rg3   # 12개 확인
X_rg3 <- X_rg3[, !(names(X_rg3) %in% const_rg3)]
ncol(X_rg3)  # 24개 남음

# Z-score 표준화 (RG3 기준)
X_rg3 <- as.data.frame(scale(X_rg3))


# 층화추출 분할 70:30
set.seed(42)
train_idx_cn7 <- createDataPartition(y_cn7, p = 0.7, list = FALSE)
X_train_cn7 <- X_cn7[train_idx_cn7, ];  y_train_cn7 <- y_cn7[train_idx_cn7]
X_test_cn7  <- X_cn7[-train_idx_cn7, ]; y_test_cn7  <- y_cn7[-train_idx_cn7]

length(y_train_cn7); sum(y_train_cn7 == "Defect")  # Train 4716건, 불량 28건
length(y_test_cn7);  sum(y_test_cn7  == "Defect")  # Test  2020건, 불량 11건

set.seed(42)
train_idx_rg3 <- createDataPartition(y_rg3, p = 0.7, list = FALSE)
X_train_rg3 <- X_rg3[train_idx_rg3, ];  y_train_rg3 <- y_rg3[train_idx_rg3]
X_test_rg3  <- X_rg3[-train_idx_rg3, ]; y_test_rg3  <- y_rg3[-train_idx_rg3]

length(y_train_rg3); sum(y_train_rg3 == "Defect")  # Train 880건, 불량 23건
length(y_test_rg3);  sum(y_test_rg3  == "Defect")  # Test  376건, 불량 9건


# Cost-Sensitive 가중치 (Train 기준, data leakage 방지)
weight_cn7 <- round(sum(y_train_cn7 == "Good") / sum(y_train_cn7 == "Defect"))
weight_cn7  # 167 → 불량 1건 미탐지 = 양품 167건 벌점

weight_rg3 <- round(sum(y_train_rg3 == "Good") / sum(y_train_rg3 == "Defect"))
weight_rg3  # 37 → 불량 1건 미탐지 = 양품 37건 벌점


# ── STEP 4. Decision Tree ──────────────────────────────────────

# CN7 모델
loss_cn7 <- matrix(c(0, weight_cn7, 1, 0), nrow = 2,
                   dimnames = list(c("Good","Defect"), c("Good","Defect")))

model_cn7 <- rpart(
  label ~ .,
  data    = cbind(X_train_cn7, label = y_train_cn7),
  method  = "class",
  parms   = list(loss = loss_cn7),
  control = rpart.control(cp = 0.001, maxdepth = 5, minsplit = 5)
)

pred_cn7 <- predict(model_cn7, X_test_cn7, type = "class")
cm_cn7   <- confusionMatrix(pred_cn7, y_test_cn7, positive = "Defect")

cm_cn7$table
cm_cn7$byClass["F1"]          # 0.64
cm_cn7$byClass["Sensitivity"] # Recall 0.82 → 불량 11개 중 9개 탐지


# RG3 모델
loss_rg3 <- matrix(c(0, weight_rg3, 1, 0), nrow = 2,
                   dimnames = list(c("Good","Defect"), c("Good","Defect")))

model_rg3 <- rpart(
  label ~ .,
  data    = cbind(X_train_rg3, label = y_train_rg3),
  method  = "class",
  parms   = list(loss = loss_rg3),
  control = rpart.control(cp = 0.001, maxdepth = 5, minsplit = 5)
)

pred_rg3 <- predict(model_rg3, X_test_rg3, type = "class")
cm_rg3   <- confusionMatrix(pred_rg3, y_test_rg3, positive = "Defect")

cm_rg3$table
cm_rg3$byClass["F1"]          # 0.06
cm_rg3$byClass["Sensitivity"] # Recall 0.44 → 불량 9개 중 4개 탐지


# 트리 시각화http://127.0.0.1:26415/graphics/e45f947f-1467-419f-a1dc-52c0e8a209c9.png
par(mfrow = c(1, 2))

rpart.plot(model_cn7,
           type = 4, extra = 104, fallen.leaves = TRUE,
           main = "CN7(아반떼) Decision Tree\nF1 = 0.64",
           box.palette = "Blues", shadow.col = "gray",
           roundint = FALSE)

rpart.plot(model_rg3,
           type = 4, extra = 104, fallen.leaves = TRUE,
           main = "RG3(제네시스) Decision Tree\nF1 = 0.06",
           box.palette = "Oranges", shadow.col = "gray",
           roundint = FALSE)

par(mfrow = c(1, 1))


# 최종 결론
data.frame(
  제품     = c("CN7 (아반떼)", "RG3 (제네시스)"),
  F1_Score = c(round(cm_cn7$byClass["F1"], 2),
               round(cm_rg3$byClass["F1"], 2)),
  Recall   = c(round(cm_cn7$byClass["Sensitivity"], 2),
               round(cm_rg3$byClass["Sensitivity"], 2)),
  해석     = c("공정 변수로 불량 패턴 설명 가능 → 공정 최적화 여지 있음",
             "공정 변수로 불량 설명 불가 → 구조적 요인 재검토 필요")
)


# ============================================================
# STEP 5.1 CN7 최종분석: Random Forest + Logistic Regression
# 목적:
#   1. 중간발표 Decision Tree 결과가 우연인지 확인한다.
#   2. RF와 LR에서도 CN7 불량 분류가 가능한지 확인한다.
#   3. RF 변수중요도와 LR 회귀계수로 핵심 변수를 해석한다.
# ============================================================
library(pROC)
library(randomForest)
# ------------------------------------------------------------
# AUC는 모델이 양품과 불량을 전반적으로 얼마나 잘 구분하는지 보는 지표다.
# 실제 불량에 더 높은 불량 확률을 부여했는지 평가한다.
# predictor에는 모델이 예측한 불량 확률을 넣는다.
# direction="<"는 Good의 불량 확률이 Defect보다 낮아야 한다는 의미다.
# ------------------------------------------------------------
calc_metrics <- function(model_name, prob_defect, pred_label, true_label) {
  cm <- caret::confusionMatrix(factor(pred_label, levels = c("Good", "Defect")),
                        true_label, positive = "Defect")
  
  auc_value <- pROC::auc(response = true_label,
                   predictor = prob_defect,
                   levels = c("Good", "Defect"),
                   direction = "<")
  
  data.frame(Model = model_name,
             AUC = round(as.numeric(auc_value), 4),
             Accuracy = round(as.numeric(cm$overall["Accuracy"]), 4),
             Precision = round(as.numeric(cm$byClass["Precision"]), 4),
             Recall = round(as.numeric(cm$byClass["Sensitivity"]), 4),
             F1 = round(as.numeric(cm$byClass["F1"]), 4),
             TP = cm$table["Defect", "Defect"],
             FP = cm$table["Defect", "Good"],
             FN = cm$table["Good", "Defect"],
             TN = cm$table["Good", "Good"])}


# ─────────────────────────────────────────────
# STEP 5-0. CN7 학습/평가 데이터 준비
# 모델 특성에 따라 입력 데이터를 다르게 둔다.
#
# RF: 트리 기반 모델이므로 표준화하지 않은 원본 공정 변수 사용
# LR: 회귀계수 해석을 위해 표준화된 공정 변수 사용
#
# 단, 두 모델 모두 기존 코드의 train_idx_cn7을 사용한다.
# 그래서 RF와 LR은 같은 train/test 분할에서 비교된다.
# ─────────────────────────────────────────────

# RF용 원본 CN7 공정 변수
X_cn7_raw <- df_cn7[, PROCESS_COLS]
X_cn7_raw <- X_cn7_raw[, !(names(X_cn7_raw) %in% const_cn7)]

X_train_cn7_raw <- X_cn7_raw[train_idx_cn7, ]
X_test_cn7_raw <- X_cn7_raw[-train_idx_cn7, ]

# LR용 표준화 CN7 공정 변수
# X_train_cn7, X_test_cn7은 기존 코드에서 이미 표준화된 데이터다.
X_train_cn7_scaled <- X_train_cn7
X_test_cn7_scaled <- X_test_cn7

# RF용 학습/평가에 사용할 데이터
train_cn7_rf <- cbind(X_train_cn7_raw, label = y_train_cn7)
test_cn7_rf <- cbind(X_test_cn7_raw, label = y_test_cn7)

# LR용 학습/평가에 사용할 데이터
train_cn7_lr <- cbind(X_train_cn7_scaled, label = y_train_cn7)
test_cn7_lr <- cbind(X_test_cn7_scaled, label = y_test_cn7)

# 불량 데이터가 매우 적으므로 불량 클래스에 더 큰 가중치를 준다.
# 의미: 불량 1개를 놓치는 것을 양품 여러 개를 틀리는 것만큼 크게 본다.
weight_defect_cn7 <- sum(y_train_cn7 == "Good") / sum(y_train_cn7 == "Defect")
case_weight_cn7 <- ifelse(y_train_cn7 == "Defect", weight_defect_cn7, 1)


# ─────────────────────────────────────────────
# STEP 5-1. CN7 Random Forest 모델
# RF는 트리 기반 모델이므로 이론적으로 표준화가 필수는 아니다.
#
# 이 단계에서 확인할 것:
#   - RF도 CN7 불량을 잘 잡는가?
#   - DT 결과가 우연이 아니라 다른 모델에서도 비슷하게 나타나는가?
# ─────────────────────────────────────────────
set.seed(42)
model_rf_cn7 <- randomForest(
  label ~ .,
  data = train_cn7_rf,
  ntree = 500,
  importance = TRUE,
  classwt = c(Good = 1, Defect = weight_defect_cn7)
)

# RF 변수중요도
# 의미: 모델이 불량/양품을 구분할 때 어떤 변수를 많이 참고했는지 확인한다.
importance_rf_cn7 <- importance(model_rf_cn7)

importance_rf_cn7_df <- data.frame(
  Variable = rownames(importance_rf_cn7),
  MeanDecreaseGini = importance_rf_cn7[, "MeanDecreaseGini"],
  row.names = NULL
) %>%
  arrange(desc(MeanDecreaseGini))

importance_rf_cn7_top10 <- importance_rf_cn7_df %>% head(10)
importance_rf_cn7_top10

# 테스트 데이터 예측
prob_rf_cn7 <- predict(model_rf_cn7, test_cn7_rf, type = "prob")[, "Defect"]
pred_rf_cn7 <- predict(model_rf_cn7, test_cn7_rf, type = "response")

metrics_rf_cn7 <- calc_metrics("CN7 Random Forest",
                               prob_rf_cn7,
                               pred_rf_cn7,
                               y_test_cn7)
# --------------------------------------------------------------
# AUC: 0.9888 / Recall: 0.3636 / F1: 0.5333 / Precision: 1.0000
# 공장에서는 불량을 놓치는 것(FN)이 더 위험하다.
# -> 제조 불량 탐지(Recall) 관점에서는 아쉬운 모델
# --------------------------------------------------------------

# 대책: thredshold 0.30으로 낮춘 모델 -> Recall 올리기 위함
pred_rf_cn7_030 <- factor(ifelse(prob_rf_cn7 >= 0.30, "Defect", "Good"),
                          levels = c("Good", "Defect"))
metrics_rf_cn7_030 <- calc_metrics("CN7 Random Forest",
                                   prob_rf_cn7,
                                   pred_rf_cn7_030,
                                   y_test_cn7)
# --------------------------------------------------------------
# AUC: 0.9888 / Recall: 0.5455 / F1: 0.7059 / Precision: 1.0000
# Recall 상승, Precision 유지, F1 개선 -> Good
# --------------------------------------------------------------


# ─────────────────────────────────────────────
# STEP 5-2. CN7 Logistic Regression: RF 상위 변수 기반 축소모델
# ─────────────────────────────────────────────
# LR 문제: 전체 24개 변수를 한 번에 넣으면 완전분리 문제가 생길 수 있다.
set.seed(42)
model_lr_cn7 <- glm(label ~ .,
                    data = train_cn7_lr,
                    family = binomial(),
                     weights = case_weight_cn7)
# Warning messages:
# 1: In eval(family$initialize) : non-integer #successes in a binomial glm!
# 2: glm.fit: 알고리즘이 수렴하지 않았습니다 
# 3: glm.fit: 적합된 확률값들이 0 또는 1 입니다

# 대안: RF 변수중요도 상위 5개 변수만 사용해 방향성과 p-value를 확인한다.
# RF 변수중요도 상위 5개 변수 선택
selected_vars_cn7 <- importance_rf_cn7_top10$Variable[1:5]
selected_vars_cn7

# LR은 표준화된 데이터를 사용한다.
# train_cn7_lr, test_cn7_lr는 앞에서 만든 표준화 데이터 + label이다.
train_cn7_lr_selected <- train_cn7_lr[, c(selected_vars_cn7, "label")]
test_cn7_lr_selected <- test_cn7_lr[, c(selected_vars_cn7, "label")]

# 축소 로지스틱 회귀 모델 학습
# 가중치는 일단 빼고 안정성을 우선 확인한다.
set.seed(42)
model_lr_cn7_selected <- glm(
  label ~ .,
  data = train_cn7_lr_selected,
  family = binomial(),
  control = glm.control(maxit = 100)
)
# Warning message:
# glm.fit: 적합된 확률값들이 0 또는 1 입니다
# 여전히 같은 경고 발생 -> LR은 분석 모델 부적합


# ─────────────────────────────────────────────
# STEP 5-3. CN7 Boxplot
# RF 변수중요도 상위 변수들이 실제로 양품/불량 간 차이를 보이는지 확인
# ─────────────────────────────────────────────

# 1. RF 변수중요도 상위 3개 변수 선택
selected_vars_cn7 <- importance_rf_cn7_top10$Variable[1:3]
selected_vars_cn7

# 2. CN7 데이터에 Good/Defect 라벨 추가
df_cn7_boxplot <- df_cn7 %>%
  mutate(
    label = factor(
      ifelse(PassOrFail == "N", "Defect", "Good"),
      levels = c("Good", "Defect")
    )
  )

# 3. 변수 3개를 한 번에 그리기 쉽게 긴 형태로 변환
df_cn7_boxplot_long <- df_cn7_boxplot %>%
  select(label, all_of(selected_vars_cn7)) %>%
  pivot_longer(
    cols = all_of(selected_vars_cn7),
    names_to = "Variable",
    values_to = "Value"
  )

# 4. Boxplot 그리기
ggplot(df_cn7_boxplot_long, aes(x = label, y = Value, fill = label)) +
  geom_boxplot(width = 0.5, alpha = 0.7, outlier.alpha = 0.3) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = c("Good" = "#4C78A8", "Defect" = "#E45756")) +
  labs(title = "CN7 RF 상위 변수의 양품/불량 분포 비교",
       x = "",
       y = "값") +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )


# ─────────────────────────────────────────────
# STEP 5-4. CN7 t-test: RF 변수중요도 상위 3개 변수 검정
# 목적: 양품과 불량의 평균 차이가 통계적으로 유의한지 확인
# ─────────────────────────────────────────────
selected_vars_cn7 <- importance_rf_cn7_top10$Variable[1:3]

t_test_cn7_results <- lapply(selected_vars_cn7, function(var_name) {
  
  good_values <- df_cn7[df_cn7$PassOrFail == "Y", var_name]
  defect_values <- df_cn7[df_cn7$PassOrFail == "N", var_name]
  
  test_result <- t.test(defect_values, good_values)
  
  data.frame(
    Variable = var_name,
    Good_Mean = round(mean(good_values, na.rm = TRUE), 4),
    Defect_Mean = round(mean(defect_values, na.rm = TRUE), 4),
    Difference = round(mean(defect_values, na.rm = TRUE) -
                         mean(good_values, na.rm = TRUE), 4),
    T_statistic = round(as.numeric(test_result$statistic), 4),
    P_value = round(test_result$p.value, 6)
  )
}) %>%
  bind_rows() %>%
  arrange(P_value)

t_test_cn7_results
# Variable Good_Mean Defect_Mean Difference T_statistic  P_value
# 1 Plasticizing_Position   68.3801     68.6900     0.3099     12.5042 0.000000
# 2    Hopper_Temperature   66.6684     65.7564    -0.9120     -3.6664 0.000730
# 3  Barrel_Temperature_2  275.1346    275.1923     0.0577      1.0732 0.287669
# -----------------------------------------------------------
# CN7 불량이 일부 공정 변수와 관련된 패턴을 가진다는 점을 뒷받침한다.
# -----------------------------------------------------------





# ============================================================
# STEP 5.2 RG3 최종분석: Random Forest
# 목적:
#   1. CN7뿐 아니라 RG3에서도 불량 분류가 가능한지 확인한다.
#   2. RF 변수중요도로 RG3 불량에 영향을 주는 핵심 변수를 해석한다.
#   3. Boxplot + t-test로 변수의 양품/불량 분포 차이를 검증한다.
# ============================================================
library(tidyverse)
library(caret)
library(pROC)
library(randomForest)

# ─────────────────────────────────────────────
# calc_metrics 함수 (CN7 코드와 동일)
# ─────────────────────────────────────────────
calc_metrics <- function(model_name, prob_defect, pred_label, true_label) {
  cm <- caret::confusionMatrix(factor(pred_label, levels = c("Good", "Defect")),
                               true_label, positive = "Defect")
  
  auc_value <- pROC::auc(response = true_label,
                          predictor = prob_defect,
                          levels = c("Good", "Defect"),
                          direction = "<")
  
  data.frame(Model = model_name,
             AUC = round(as.numeric(auc_value), 4),
             Accuracy = round(as.numeric(cm$overall["Accuracy"]), 4),
             Precision = round(as.numeric(cm$byClass["Precision"]), 4),
             Recall = round(as.numeric(cm$byClass["Sensitivity"]), 4),
             F1 = round(as.numeric(cm$byClass["F1"]), 4),
             TP = cm$table["Defect", "Defect"],
             FP = cm$table["Defect", "Good"],
             FN = cm$table["Good", "Defect"],
             TN = cm$table["Good", "Good"])
}


# ─────────────────────────────────────────────
# STEP 5-0. 데이터 로드 및 RG3 필터링
# ─────────────────────────────────────────────
df <- read.csv("labeled_data.csv", stringsAsFactors = FALSE)

# RG3 데이터만 추출
df_rg3 <- df %>% filter(grepl("RG3", PART_NAME))
cat("RG3 전체 행:", nrow(df_rg3), "\n")
cat("양품(Y):", sum(df_rg3$PassOrFail == "Y"),
    "/ 불량(N):", sum(df_rg3$PassOrFail == "N"), "\n")
# 양품: 1224 / 불량: 32

# 불량 사유 확인
cat("\n=== RG3 불량 사유 ===\n")
print(table(df_rg3$Reason[df_rg3$PassOrFail == "N"]))
# 가스 22, 미성형 10


# ─────────────────────────────────────────────
# STEP 5-1. RG3 공정 변수 선택 및 전처리
# ─────────────────────────────────────────────
# 공정 변수 컬럼 (Injection_Time ~ Mold_Temperature_12)
PROCESS_COLS <- names(df_rg3)[10:ncol(df_rg3)]

# 상수 컬럼 제거 (분산이 0인 변수는 분류에 기여하지 않음)
const_rg3 <- names(which(sapply(df_rg3[, PROCESS_COLS], sd, na.rm = TRUE) == 0))
cat("\n제거할 상수 컬럼:", length(const_rg3), "개\n")
cat(const_rg3, sep = ", ")
cat("\n")

X_rg3 <- df_rg3[, PROCESS_COLS]
X_rg3 <- X_rg3[, !(names(X_rg3) %in% const_rg3)]
cat("사용할 공정 변수:", ncol(X_rg3), "개\n")

# 라벨 생성
y_rg3 <- factor(ifelse(df_rg3$PassOrFail == "N", "Defect", "Good"),
                levels = c("Good", "Defect"))
cat("\n라벨 분포:\n")
print(table(y_rg3))


# ─────────────────────────────────────────────
# STEP 5-2. Train / Test 분할 (7:3, 층화추출)
# 불량 비율이 낮으므로 층화추출로 train/test에 불량이 골고루 들어가게 한다.
# ─────────────────────────────────────────────
set.seed(42)
train_idx_rg3 <- createDataPartition(y_rg3, p = 0.7, list = FALSE)

X_train_rg3 <- X_rg3[train_idx_rg3, ]
X_test_rg3  <- X_rg3[-train_idx_rg3, ]
y_train_rg3 <- y_rg3[train_idx_rg3]
y_test_rg3  <- y_rg3[-train_idx_rg3]

cat("\n=== Train/Test 분할 ===\n")
cat("Train:", length(y_train_rg3), "  (Good:", sum(y_train_rg3 == "Good"),
    "/ Defect:", sum(y_train_rg3 == "Defect"), ")\n")
cat("Test: ", length(y_test_rg3), "  (Good:", sum(y_test_rg3 == "Good"),
    "/ Defect:", sum(y_test_rg3 == "Defect"), ")\n")
# train: 880 (good: 857, defect: 23)
# test: 376 (good:367, defect: 9)

# ─────────────────────────────────────────────
# STEP 5-3. RG3 Random Forest 모델
# CN7과 동일한 방식으로 classwt를 사용하여 불균형 처리
# ─────────────────────────────────────────────
# 불량 클래스 가중치 계산
weight_defect_rg3 <- sum(y_train_rg3 == "Good") / sum(y_train_rg3 == "Defect")
cat("\n불량 가중치:", round(weight_defect_rg3, 2), "\n")
# 불량 가중치: 37.26

# RF 학습 데이터
train_rg3_rf <- cbind(X_train_rg3, label = y_train_rg3)
test_rg3_rf  <- cbind(X_test_rg3,  label = y_test_rg3)

set.seed(42)
model_rf_rg3 <- randomForest(
  label ~ .,
  data = train_rg3_rf,
  ntree = 500,
  importance = TRUE,
  classwt = c(Good = 1, Defect = weight_defect_rg3)
)

print(model_rf_rg3)


# ─────────────────────────────────────────────
# STEP 5-4. RG3 RF 변수중요도
# 의미: 모델이 불량/양품을 구분할 때 어떤 변수를 많이 참고했는지 확인
# ─────────────────────────────────────────────
importance_rf_rg3 <- importance(model_rf_rg3)

importance_rf_rg3_df <- data.frame(
  Variable = rownames(importance_rf_rg3),
  MeanDecreaseGini = importance_rf_rg3[, "MeanDecreaseGini"],
  row.names = NULL
) %>%
  arrange(desc(MeanDecreaseGini))

importance_rf_rg3_top10 <- importance_rf_rg3_df %>% head(10)
cat("\n=== RG3 RF 변수중요도 Top 10 ===\n")
print(importance_rf_rg3_top10)


# ─────────────────────────────────────────────
# STEP 5-5. RG3 RF 성능 평가
# ─────────────────────────────────────────────
# 기본 threshold (0.5)
prob_rf_rg3 <- predict(model_rf_rg3, test_rg3_rf, type = "prob")[, "Defect"]
pred_rf_rg3 <- predict(model_rf_rg3, test_rg3_rf, type = "response")

metrics_rf_rg3 <- calc_metrics("RG3 Random Forest (t=0.5)",
                                prob_rf_rg3,
                                pred_rf_rg3,
                                y_test_rg3)
cat("\n=== RG3 RF 성능 (threshold=0.5) ===\n")
print(metrics_rf_rg3)

# threshold 0.30으로 낮춰서 Recall 개선 시도 (CN7과 동일한 대책)
pred_rf_rg3_030 <- factor(ifelse(prob_rf_rg3 >= 0.30, "Defect", "Good"),
                           levels = c("Good", "Defect"))

metrics_rf_rg3_030 <- calc_metrics("RG3 Random Forest (t=0.3)",
                                    prob_rf_rg3,
                                    pred_rf_rg3_030,
                                    y_test_rg3)
cat("\n=== RG3 RF 성능 (threshold=0.3) ===\n")
print(metrics_rf_rg3_030)

# threshold 0.20도 시도
pred_rf_rg3_020 <- factor(ifelse(prob_rf_rg3 >= 0.20, "Defect", "Good"),
                           levels = c("Good", "Defect"))
metrics_rf_rg3_020 <- calc_metrics("RG3 Random Forest (t=0.2)",
                                    prob_rf_rg3,
                                    pred_rf_rg3_020,
                                    y_test_rg3)
cat("\n=== RG3 RF 성능 (threshold=0.2) ===\n")
print(metrics_rf_rg3_020)

# 전체 비교
cat("\n=== RG3 RF Threshold별 성능 비교 ===\n")
print(rbind(metrics_rf_rg3, metrics_rf_rg3_030, metrics_rf_rg3_020))


# ─────────────────────────────────────────────
# STEP 5-6. RG3 Boxplot
# RF 변수중요도 상위 변수들이 실제로 양품/불량 간 차이를 보이는지 확인
# ─────────────────────────────────────────────
selected_vars_rg3 <- importance_rf_rg3_top10$Variable[1:3]
cat("\n=== Boxplot 대상 변수 ===\n")
print(selected_vars_rg3)

df_rg3_boxplot <- df_rg3 %>%
  mutate(
    label = factor(
      ifelse(PassOrFail == "N", "Defect", "Good"),
      levels = c("Good", "Defect")
    )
  )

df_rg3_boxplot_long <- df_rg3_boxplot %>%
  select(label, all_of(selected_vars_rg3)) %>%
  pivot_longer(
    cols = all_of(selected_vars_rg3),
    names_to = "Variable",
    values_to = "Value"
  )

ggplot(df_rg3_boxplot_long, aes(x = label, y = Value, fill = label)) +
  geom_boxplot(width = 0.5, alpha = 0.7, outlier.alpha = 0.3) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = c("Good" = "#4C78A8", "Defect" = "#E45756")) +
  labs(title = "RG3 RF 상위 변수의 양품/불량 분포 비교",
       x = "",
       y = "값") +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )


# ─────────────────────────────────────────────
# STEP 5-7. RG3 t-test: RF 변수중요도 상위 3개 변수 검정
# 목적: 양품과 불량의 평균 차이가 통계적으로 유의한지 확인
# ─────────────────────────────────────────────
t_test_rg3_results <- lapply(selected_vars_rg3, function(var_name) {
  
  good_values  <- df_rg3[df_rg3$PassOrFail == "Y", var_name]
  defect_values <- df_rg3[df_rg3$PassOrFail == "N", var_name]
  
  test_result <- t.test(defect_values, good_values)
  
  data.frame(
    Variable    = var_name,
    Good_Mean   = round(mean(good_values, na.rm = TRUE), 4),
    Defect_Mean = round(mean(defect_values, na.rm = TRUE), 4),
    Difference  = round(mean(defect_values, na.rm = TRUE) -
                          mean(good_values, na.rm = TRUE), 4),
    T_statistic = round(as.numeric(test_result$statistic), 4),
    P_value     = round(test_result$p.value, 6)
  )
}) %>%
  bind_rows() %>%
  arrange(P_value)

cat("\n=== RG3 t-test 결과 ===\n")
print(t_test_rg3_results)

df_cn7 %>% summarise(
  mean(Barrel_Temperature_2),
  mean(Max_Injection_Pressure)
)
  

