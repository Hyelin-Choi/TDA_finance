# ───────────────────────────────────────────────────────────────────────────────
# 1. 필요한 패키지 로드
# ───────────────────────────────────────────────────────────────────────────────
library(quantmod)
library(ggplot2)
library(scales)

# ───────────────────────────────────────────────────────────────────────────────
# 2. 데이터 불러오기: S&P 500 (티커: ^GSPC) – Dotcom Crash 직전 1001 거래일만 사용
# ───────────────────────────────────────────────────────────────────────────────
crash_date <- as.Date("2000-03-10")

# 거래일 1001개를 확보할 수 있도록 넉넉하게 1500일치 로드
start_date <- crash_date - 1500   # 약 1500일 전부터
end_date   <- crash_date - 1      # 2000-03-09 까지

getSymbols("^GSPC", src = "yahoo", from = start_date, to = end_date, auto.assign = TRUE)
# GSPC$GSPC.Close 는 실제 Closing Price(조정되지 않은 종가)
sp500_xts <- GSPC$GSPC.Close

# 뒤에서 정확히 1001 거래일만 추출 → 오름차순 정렬
sp500_1001 <- tail(sp500_xts, 1001)
sp500_1001 <- sp500_1001[order(index(sp500_1001))]

# 데이터프레임으로 변환
df <- data.frame(
  Date  = index(sp500_1001),
  Price = as.numeric(sp500_1001)   # Closing Price (조정되지 않음)
)

# ───────────────────────────────────────────────────────────────────────────────
# 3. Gaussian 커널 스무딩: bandwidth = 25
# ───────────────────────────────────────────────────────────────────────────────
df$Idx <- 1:nrow(df)
smoothed <- with(df, ksmooth(
  x        = Idx,
  y        = Price,
  kernel   = "normal",
  bandwidth = 25
))
df$Trend <- smoothed$y

# ───────────────────────────────────────────────────────────────────────────────
# 4. Residual 계산
# ───────────────────────────────────────────────────────────────────────────────
df$Residual <- df$Price - df$Trend

# ───────────────────────────────────────────────────────────────────────────────
# 5. Plot 1: S&P 500 Closing Price + Smoothed S&P 500
#        – 회색 실선: S&P 500 (조정되지 않은 종가)
#        – 파란색 점선: Smoothed S&P 500
#        – y축 눈금: 600, 800, 1000, 1200, 1400, 1600
#        – 배경을 흰색으로 설정
# ───────────────────────────────────────────────────────────────────────────────
p1 <- ggplot(df, aes(x = Date)) +
  geom_line(aes(y = Price, color = "S&P500"), size = 0.6) +
  geom_line(aes(y = Trend, color = "Smoothed S&P500"), linetype = "dashed", size = 0.6) +
  scale_color_manual(
    values = c("S&P500" = "grey50", "Smoothed S&P500" = "steelblue")
  ) +
  scale_x_date(
    breaks      = pretty_breaks(n = 6),
    date_labels = "%Y-%m"
  ) +
  scale_y_continuous(
    breaks = seq(600, 1600, 200)
  ) +
  labs(
    x     = "Date",
    y     = "S&P 500 Close",
    title = "S&P 500 of the US prior to Dotcom crash (03/10/2000)",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(face = "bold", size = 14),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    legend.position  = c(0.80, 0.90)
  )

# ───────────────────────────────────────────────────────────────────────────────
# 6. Plot 2: Residual 시계열 (Price – Trend)
#        – 빨간색 바(bar)로 표현
#        – y축 눈금: -100, -80, -60, -40, -20, 0, 20, 40, 60
#        – 배경을 흰색으로 설정
# ───────────────────────────────────────────────────────────────────────────────
p2 <- ggplot(df, aes(x = Date, y = Residual)) +
  geom_col(fill = "darkred", width = 0.6) +
  geom_hline(yintercept = 0, color = "black", size = 0.3) +
  scale_x_date(
    breaks      = pretty_breaks(n = 6),
    date_labels = "%Y-%m"
  ) +
  scale_y_continuous(
    breaks = seq(-100, 60, 20)
  ) +
  labs(
    x     = "Date",
    y     = "Value",
    title = "Residual from US Dotcom crash"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(face = "bold", size = 14),
    axis.text.x      = element_text(angle = 45, hjust = 1)
  )

# ───────────────────────────────────────────────────────────────────────────────
# 7. 두 그래프를 화면에 출력 (오직 직전 1001 거래일만)
# ───────────────────────────────────────────────────────────────────────────────
print(p1)
print(p2)

