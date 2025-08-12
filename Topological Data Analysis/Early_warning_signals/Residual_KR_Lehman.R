################################################################################
# 한국 데이터용 R 스크립트: KOSPI200 Lehman Brothers Bankruptcy 전 1001 거래일
################################################################################

# 1. 라이브러리 로드 -----------------------------------------------------------
library(ggplot2)
library(scales)

# 2. CSV 파일 읽어오기 ---------------------------------------------------------
kr_df <- read.csv("4_Stock_indices_KR.csv", stringsAsFactors = FALSE)

# '일자' 컬럼 이름이 정확히 무엇인지 찾아서 변수에 저장
date_col <- grep("일자", names(kr_df), value = TRUE)[1]

# 3. 일자 문자열 정리 및 Date 타입 변환 -----------------------------------------
#  - 엑셀식 ="2008/09/15" 같은 경우에도 안전히 처리
kr_df$일자_clean <- gsub('^="?|"$', '', kr_df[[date_col]])
kr_df$Date       <- as.Date(kr_df$일자_clean, format = "%Y/%m/%d")

# 4. KOSPI200 시계열 준비 및 Subset ---------------------------------------------
# Lehman Brothers Bankruptcy 발생일 직전 1001 거래일을 추출
kospi_df <- data.frame(
  Date  = kr_df$Date,
  Price = kr_df$KOSPI200
)
kospi_df <- kospi_df[order(kospi_df$Date), ]

crash_date <- as.Date("2008-09-15")
idx_end    <- max(which(kospi_df$Date < crash_date))
idx_start  <- idx_end - 1001 + 1
if (idx_start < 1) stop("데이터가 충분치 않아 1001 거래일을 확보할 수 없습니다.")
df <- kospi_df[idx_start:idx_end, ]

# 5. Gaussian 커널 스무딩: bandwidth = 25 ----------------------------------------
df$Idx      <- seq_len(nrow(df))
smoothed    <- with(df, ksmooth(
  x         = Idx,
  y         = Price,
  kernel    = "normal",
  bandwidth = 25
))
df$Trend    <- smoothed$y
df$Residual <- df$Price - df$Trend

# 6. Plot 1: KOSPI200 종가 + Smoothed Trend --------------------------------------
p1 <- ggplot(df, aes(x = Date)) +
  geom_line(aes(y = Price, color = "KOSPI200"), size = 0.6) +
  geom_line(aes(y = Trend, color = "Smoothed KOSPI200"),
            linetype = "dashed", size = 0.6) +
  scale_color_manual(
    values = c("KOSPI200" = "grey50", "Smoothed KOSPI200" = "steelblue")
  ) +
  scale_x_date(
    breaks      = pretty_breaks(n = 6),
    date_labels = "%Y-%m"
  ) +
  scale_y_continuous(
    breaks = pretty_breaks(n = 6)
  ) +
  labs(
    x     = "Date",
    y     = "KOSPI200",
    title = "KOSPI200 of Korea prior to Lehman Brothers bankruptcy (2008-09-15)",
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

# 7. Plot 2: Residual 시계열 ----------------------------------------------------
p2 <- ggplot(df, aes(x = Date, y = Residual)) +
  geom_col(fill = "darkred", width = 0.6) +
  geom_hline(yintercept = 0, color = "black", size = 0.3) +
  scale_x_date(
    breaks      = pretty_breaks(n = 6),
    date_labels = "%Y-%m"
  ) +
  scale_y_continuous(
    breaks = pretty_breaks(n = 6)
  ) +
  labs(
    x     = "Date",
    y     = "Residual",
    title = "Residual of KOSPI200 (Korea) prior to Lehman Brothers bankruptcy"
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

# 8. 플롯 출력 및 파일 저장 ----------------------------------------------------
print(p1)
print(p2)

ggsave(
  filename = "KOSPI200_Smoothed_KR_Lehman.png",
  plot     = p1,
  width    = 8,
  height   = 5,
  dpi      = 300,
  bg       = "white"
)

ggsave(
  filename = "Residual_KOSPI200_KR_Lehman.png",
  plot     = p2,
  width    = 8,
  height   = 5,
  dpi      = 300,
  bg       = "white"
)

# 9. Residual 값을 CSV 파일로 저장 -----------------------------------------------
write.csv(
  df[, c("Date", "Residual")],
  file      = "Residual_KR_Lehman.csv",
  row.names = FALSE
)
################################################################################
# --- 스크립트 끝 ---
################################################################################

