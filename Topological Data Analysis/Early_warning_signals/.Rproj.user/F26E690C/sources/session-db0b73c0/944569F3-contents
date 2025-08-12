################################################################################
# 한국 데이터용 R 스크립트: KOSPI200 전체 기간 Residual 계산
################################################################################

# 1. 라이브러리 로드 -----------------------------------------------------------
library(ggplot2)
library(scales)

# 2. CSV 파일 읽어오기 ---------------------------------------------------------
kr_df <- read.csv(
  "4_Stock_indices_KR_19960701_20250605.csv",
  stringsAsFactors = FALSE,
  fileEncoding      = "UTF-8-BOM"
)

# '일자' 컬럼 이름 가져오기 ----------------------------------------------------
date_col <- grep("일자", names(kr_df), value = TRUE)[1]

# 3. 일자 문자열 정리 및 Date 타입 변환 -----------------------------------------
kr_df$일자_clean <- gsub('^="?|"$', '', kr_df[[date_col]])
kr_df$Date       <- as.Date(
  kr_df$일자_clean,
  tryFormats = c("%Y-%m-%d", "%Y/%m/%d")
)
if (any(is.na(kr_df$Date))) stop("Date 변환 중 NA 발생: 날짜 형식을 다시 확인하세요.")

# 4. KOSPI200 시계열 준비 (전체 기간) --------------------------------------------
kospi_df <- data.frame(
  Date  = kr_df$Date,
  Price = kr_df$KOSPI200
)
kospi_df <- kospi_df[order(kospi_df$Date), ]
df       <- kospi_df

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
    title = "KOSPI200 of Korea from 07/01/1996",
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
    title = "Residual of KOSPI200 from 07/01/1996"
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
  filename = "KOSPI200_Smoothed_KR_1996.png",
  plot     = p1,
  width    = 8,
  height   = 5,
  dpi      = 300,
  bg       = "white"
)

ggsave(
  filename = "Residual_KOSPI200_KR_1996.png",
  plot     = p2,
  width    = 8,
  height   = 5,
  dpi      = 300,
  bg       = "white"
)

# 9. Residual 값을 CSV 파일로 저장 -----------------------------------------------
write.csv(
  df[, c("Date", "Residual")],
  file      = "Residual_KR_1996.csv",
  row.names = FALSE
)
################################################################################
# --- 스크립트 끝 ---
################################################################################

