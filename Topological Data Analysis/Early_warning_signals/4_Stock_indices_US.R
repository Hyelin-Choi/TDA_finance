# 필요한 라이브러리 로드
library(quantmod)
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. 티커 및 기간 설정
tickers_us <- c("^GSPC", "^DJI", "^IXIC", "^RUT")  # S&P500, DJIA, Nasdaq, Russell 2000
start_date <- "1987-12-22"
end_date   <- "2017-12-29"

# 2. 데이터 가져오기 (Yahoo Finance)
getSymbols(tickers_us, src = "yahoo", from = start_date, to = end_date, auto.assign = TRUE)

# 3. Adjusted Close가 아닌 단순 종가(Close) 사용
#    필요한 경우 adj=TRUE 로 조정종가를 가져오도록 해도 됨
#    여기서는 종가 Cl() 함수를 사용
sp500    <- Cl(GSPC)
djia     <- Cl(DJI)
nasdaq   <- Cl(IXIC)
russell2k <- Cl(RUT)


# (2) 네 개를 공통 날짜 기준으로 병합 (inner join)
merged_xts <- Reduce(
  function(x, y) merge(x, y, join = "inner"),
  list(sp500, djia, nasdaq, russell2k)
)

# (3) 컬럼 이름 정리
colnames(merged_xts) <- c("S_P500", "DJIA", "Nasdaq", "Russell2000")

# (4) 최종 data.frame 생성
all_prices <- data.frame(
  date        = index(merged_xts),
  S_P500      = as.numeric(merged_xts[, "S_P500"]),
  DJIA        = as.numeric(merged_xts[, "DJIA"]),
  Nasdaq      = as.numeric(merged_xts[, "Nasdaq"]),
  Russell2000 = as.numeric(merged_xts[, "Russell2000"])
)

# 5. 각 인덱스별 p_min, p_max 계산 및 정규화
normalized_prices <- all_prices %>%
  mutate(
    S_P500_norm      = 2 * (S_P500     - min(S_P500,     na.rm = TRUE)) / (max(S_P500,     na.rm = TRUE) - min(S_P500,     na.rm = TRUE)),
    DJIA_norm        = 2 * (DJIA       - min(DJIA,       na.rm = TRUE)) / (max(DJIA,       na.rm = TRUE) - min(DJIA,       na.rm = TRUE)),
    Nasdaq_norm      = 2 * (Nasdaq     - min(Nasdaq,     na.rm = TRUE)) / (max(Nasdaq,     na.rm = TRUE) - min(Nasdaq,     na.rm = TRUE)),
    Russell2000_norm = 2 * (Russell2000 - min(Russell2000, na.rm = TRUE)) / (max(Russell2000, na.rm = TRUE) - min(Russell2000, na.rm = TRUE))
  ) %>%
  select(date, S_P500_norm, DJIA_norm, Nasdaq_norm, Russell2000_norm)

# 6. Long 포맷으로 변환 (ggplot 사용을 위함)
plot_data <- normalized_prices %>%
  pivot_longer(
    cols      = -date,
    names_to  = "Index",
    values_to = "Normalized"
  ) %>%
  mutate(
    Index = recode(Index,
                   S_P500_norm      = "S&P500",
                   DJIA_norm        = "DJIA",
                   Nasdaq_norm      = "Nasdaq",
                   Russell2000_norm = "Russell 2000")
  )

# 7. 그래프 출력
Stock_indices_US <- ggplot(plot_data, aes(x = date, y = Normalized, color = Index)) +
  geom_line(size = 0.5) +
  # Dotcom Crash (2000-03-10) 세로선
  geom_vline(xintercept = as.Date("2000-03-10"), 
             linetype   = "dashed", 
             color      = "black") +
  # Lehman Brothers Bankruptcy (2008-09-15) 세로선
  geom_vline(xintercept = as.Date("2008-09-15"), 
             linetype   = "dashed", 
             color      = "black") +
  # 세로선 라벨을 가로로 추가
  annotate("text",
           x     = as.Date("2000-03-10"),
           y     = 2,  # 정규화 값 범위가 [0, 2]이므로 최대값 위치
           label = "Dotcom crash \n (03/10/2000)",
           angle = 0,  # 가로로 출력
           hjust = -0.1,  # 라벨의 시작점이 세로선 왼쪽에 오도록 약간 여유를 줌
           vjust = 1,  # 라벨이 y=2 바로 아래 위치하도록 설정
           size  = 3) +
  annotate("text",
           x     = as.Date("2008-09-15"),
           y     = 2,
           label = " Lehman\n Brothers\nbankruptcy\n(09/15/2008)",
           angle = 0,
           hjust = -0.1,
           vjust = 1,
           size  = 3) +
  labs(
    title = "4 Stock indices of the US market",
    y     = "Normalized closing price",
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

print(Stock_indices_US)

ggsave(
  filename = "Normalized_Stock_Indices_US.png",
  plot     = Stock_indices_US,
  width    = 8,    # 단위: 인치
  height   = 5,    # 단위: 인치
  dpi      = 300   # 해상도
)
