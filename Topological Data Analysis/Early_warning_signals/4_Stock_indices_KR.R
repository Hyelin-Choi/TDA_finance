# ───────────────────────────────────────────────────────────────────────────────
# 1. 라이브러리 로드
# ───────────────────────────────────────────────────────────────────────────────
library(dplyr)      # 데이터프레임 조작
library(tidyr)      # pivot_longer()
library(ggplot2)    # 시각화

# ───────────────────────────────────────────────────────────────────────────────
# 2. CSV 파일에서 데이터 읽어오기
# ───────────────────────────────────────────────────────────────────────────────
kr_df <- read.csv("4_Stock_indices_KR.csv", stringsAsFactors = FALSE)

# ───────────────────────────────────────────────────────────────────────────────
# 3. 날짜(Date) 칼럼 생성 및 기존 컬럼 이름 정리
# ───────────────────────────────────────────────────────────────────────────────
kr_df <- kr_df %>%
  mutate(
    CleanDate = gsub('^="|"$', "", 일자),
    Date      = as.Date(CleanDate, format = "%Y/%m/%d")
  ) %>%
  { if (any(is.na(.$Date))) stop("Date 변환 중 NA 발생: 날짜 형식을 다시 확인하세요.") else . } %>%
  select(
    Date,
    KOSPI200,
    KOSPI_Manufacturing,
    KOSPI_Electronics,
    KOSDAQ
  )

# ───────────────────────────────────────────────────────────────────────────────
# 4. 각 지수별 p_min, p_max 계산 및 정규화
#    P_norm = 2 * (P - min) / (max - min)  → [0, 2] 구간
# ───────────────────────────────────────────────────────────────────────────────
normalized_prices <- kr_df %>%
  arrange(Date) %>%
  mutate(
    KOSPI200_norm             = 2 * (KOSPI200             - min(KOSPI200,             na.rm = TRUE)) / (max(KOSPI200,             na.rm = TRUE) - min(KOSPI200,             na.rm = TRUE)),
    KOSPI_Manufacturing_norm  = 2 * (KOSPI_Manufacturing   - min(KOSPI_Manufacturing,   na.rm = TRUE)) / (max(KOSPI_Manufacturing,   na.rm = TRUE) - min(KOSPI_Manufacturing,   na.rm = TRUE)),
    KOSPI_Electronics_norm    = 2 * (KOSPI_Electronics     - min(KOSPI_Electronics,     na.rm = TRUE)) / (max(KOSPI_Electronics,     na.rm = TRUE) - min(KOSPI_Electronics,     na.rm = TRUE)),
    KOSDAQ_norm               = 2 * (KOSDAQ               - min(KOSDAQ,               na.rm = TRUE)) / (max(KOSDAQ,               na.rm = TRUE) - min(KOSDAQ,               na.rm = TRUE))
  ) %>%
  select(
    Date,
    KOSPI200_norm,
    KOSPI_Manufacturing_norm,
    KOSPI_Electronics_norm,
    KOSDAQ_norm
  )

# ───────────────────────────────────────────────────────────────────────────────
# 5. Long 포맷으로 변환 + 인덱스 이름 리코딩
# ───────────────────────────────────────────────────────────────────────────────
plot_data <- normalized_prices %>%
  pivot_longer(
    cols      = -Date,
    names_to  = "Index",
    values_to = "Normalized"
  ) %>%
  mutate(
    Index = recode(
      Index,
      KOSPI200_norm            = "KOSPI200",
      KOSPI_Manufacturing_norm = "KOSPI Manufacturing",
      KOSPI_Electronics_norm   = "KOSPI Electronics",
      KOSDAQ_norm              = "KOSDAQ"
    )
  )

# ───────────────────────────────────────────────────────────────────────────────
# 6. ggplot2로 시계열 그래프 그리기 (Lehman Brothers Bankruptcy 표시 추가)
# ───────────────────────────────────────────────────────────────────────────────
Stock_indices_KR <- ggplot(plot_data, aes(x = Date, y = Normalized, color = Index)) +
  geom_line(size = 0.5) +
  # Lehman Brothers Bankruptcy (2008-09-15) 세로 점선
  geom_vline(
    xintercept = as.Date("2008-09-15"),
    linetype   = "dashed",
    color      = "black"
  ) +
  annotate(
    "text",
    x     = as.Date("2008-09-15"),
    y     = 2,  
    label = "  Lehman\n  Brothers\n bankruptcy\n(09/15/2008)",
    angle = 0,
    hjust = -0.1,
    vjust = 1,
    size  = 3
  ) +
  scale_x_date(
    date_breaks = "2 years",       # x축 눈금을 2년 단위로
    date_labels = "%Y",            # 연도(YYYY)만 표시
    limits     = c(as.Date("2000-10-16"), as.Date("2018-03-27"))
  ) +
  scale_y_continuous(
    name   = "Normalized closing price",
    limits = c(0, 2),
    breaks = seq(0, 2, by = 0.5)
  ) +
  labs(
    title = "4 Stock Indices of the Korea Market",
    x     = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background   = element_rect(fill = "white", color = NA),
    panel.background  = element_rect(fill = "white", color = NA),
    panel.grid.minor  = element_blank(),
    plot.title        = element_text(hjust = 0.5),
    legend.position   = "bottom"
  )

print(Stock_indices_KR)

# ───────────────────────────────────────────────────────────────────────────────
# 7. ggsave()로 그래프를 파일로 저장
# ───────────────────────────────────────────────────────────────────────────────
ggsave(
  filename = "Normalized_Stock_Indices_KR.png",
  plot     = Stock_indices_KR,
  width    = 8,    # 단위: 인치
  height   = 5,    # 단위: 인치
  dpi      = 300   # 해상도
)

