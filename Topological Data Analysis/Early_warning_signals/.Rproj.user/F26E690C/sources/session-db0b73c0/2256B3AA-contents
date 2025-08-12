# ───────────────────────────────────────────────────────────────────────────────
# 1. 라이브러리 로드
# ───────────────────────────────────────────────────────────────────────────────
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# ───────────────────────────────────────────────────────────────────────────────
# 2. CSV 파일에서 데이터 읽어오기
# ───────────────────────────────────────────────────────────────────────────────
kr_df <- read.csv(
  "/mnt/data/4_Stock_indices_KR_19970102_20180326.csv",
  stringsAsFactors = FALSE
)

# ───────────────────────────────────────────────────────────────────────────────
# 3. 날짜(Date) 칼럼 생성 및 기존 컬럼 이름 정리
# ───────────────────────────────────────────────────────────────────────────────
kr_df <- kr_df %>%
  mutate(
    CleanDate = gsub('^="|"$', "", 일자),
    Date      = as.Date(
      CleanDate,
      tryFormats = c("%Y-%m-%d", "%Y/%m/%d")
    )
  ) %>%
  { if (any(is.na(.$Date))) stop("Date 변환 중 NA 발생: 날짜 형식을 다시 확인하세요.") else . } %>%
  select(
    Date,
    KOSPI200,
    KOSPI_Manufacturing,
    KOSPI_Electronics,
    KOSDAQ
  ) %>%
  arrange(Date)

# ───────────────────────────────────────────────────────────────────────────────
# 4. 각 지수별 p_min, p_max 계산 및 정규화
#    P_norm = 2 * (P - min) / (max - min)  → [0, 2] 구간
# ───────────────────────────────────────────────────────────────────────────────
normalized_prices <- kr_df %>%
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
# 6. ggplot2로 시계열 그래프 그리기 (주요 이벤트 표시)
# ───────────────────────────────────────────────────────────────────────────────
Stock_indices_KR <- ggplot(plot_data, aes(x = Date, y = Normalized, color = Index)) +
  geom_line(size = 0.5) +
  
  # Credit Card Crisis (2003-01-01)
  geom_vline(xintercept = as.Date("2003-01-01"), linetype = "dashed") +
  annotate(
    "text",
    x     = as.Date("2003-01-01"),
    y     = 1.8,
    label = "Credit Card Crisis\n(01/01/2003)",
    angle = 0,
    hjust = 0,
    vjust = -0.5,
    size  = 3
  ) +
  
  # Lehman Brothers Bankruptcy (2008-09-15)
  geom_vline(xintercept = as.Date("2008-09-15"), linetype = "dashed") +
  annotate(
    "text",
    x     = as.Date("2008-09-15"),
    y     = 1.5,
    label = "Lehman Brothers Bankruptcy\n(09/15/2008)",
    angle = 0,
    hjust = 0,
    vjust = -0.5,
    size  = 3
  ) +
  
  # European Sovereign Debt Crisis (2011-07-01)
  geom_vline(xintercept = as.Date("2011-07-01"), linetype = "dashed") +
  annotate(
    "text",
    x     = as.Date("2011-07-01"),
    y     = 1.8,
    label = "European Sovereign Debt Crisis\n(07/01/2011)",
    angle = 0,
    hjust = 0,
    vjust = -0.5,
    size  = 3
  ) +
  
  # Chinese Stock Market Crash (2015-06-12)
  geom_vline(xintercept = as.Date("2015-06-12"), linetype = "dashed") +
  annotate(
    "text",
    x     = as.Date("2015-06-12"),
    y     = 1.8,
    label = "Chinese Stock Market Crash\n(06/12/2015)",
    angle = 0,
    hjust = 0,
    vjust = -0.5,
    size  = 3
  ) +
  
  # x축: 1997-01-01부터 마지막 날짜까지, 1년 단위 눈금
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y-%m-%d",
    limits      = c(as.Date("1997-01-01"), max(plot_data$Date))
  ) +
  
  # y축: 0~2 범위에 위쪽 10% 여유, 패널 밖 annotate 허용
  scale_y_continuous(
    name    = "Normalized closing price",
    limits  = c(0, 2),
    breaks  = seq(0, 2, by = 0.5),
    expand  = expansion(mult = c(0, 0.1))
  ) +
  coord_cartesian(ylim = c(0, 2), clip = "off") +
  
  labs(
    title = "4 Stock Indices of the Korea Market",
    x     = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    # x축 레이블: 아래에만, 90도 세로 회전
    axis.text.x        = element_text(angle = 90, vjust = 0.5, hjust = 1),
    # 위쪽 축선/눈금/레이블 제거
    axis.text.x.top    = element_blank(),
    axis.ticks.x.top   = element_blank(),
    axis.line.x.top    = element_blank(),
    panel.grid.minor   = element_blank(),
    plot.title         = element_text(hjust = 0.5),
    legend.position    = "bottom"
  )

print(Stock_indices_KR)

# ───────────────────────────────────────────────────────────────────────────────
# 7. 그래프 파일로 저장
# ───────────────────────────────────────────────────────────────────────────────
ggsave(
  filename = "Normalized_Stock_Indices_KR.png",
  plot     = Stock_indices_KR,
  width    = 8,
  height   = 5,
  dpi      = 300
)

