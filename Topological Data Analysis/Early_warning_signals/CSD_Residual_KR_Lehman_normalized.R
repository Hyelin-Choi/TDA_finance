# ───────────────────────────────────────────────────────────────────────────────
# Critical slowing down indicators on Residual time series (Korea Lehman)
#   - Indicators: ACF1 (lag‐1 autocorrelation), Variance, MPS (mean power spectrum at low frequencies)
#   - Window size: 500
#   - Input:  Residual_KR_Lehman.csv (columns: Date, Residual)
#   - Output: acf1_KR_Lehman.csv, var_KR_Lehman.csv, mps_KR_Lehman_normalized.csv + 개별 플롯
# ───────────────────────────────────────────────────────────────────────────────

# 0. 필요한 라이브러리 로드
library(dplyr)
library(ggplot2)

# 1. Residual 시계열 읽어오기
df_res <- read.csv("Residual_KR_Lehman.csv", stringsAsFactors = FALSE)
df_res$Date <- as.Date(df_res$Date)

res_vals  <- df_res$Residual
date_vals <- df_res$Date

# 2. 슬라이딩 윈도우 설정
window_size <- 500
n_total     <- length(res_vals)            
n_windows   <- n_total - window_size + 1   

# 결과 저장용 벡터 초기화
acf1_vec <- numeric(n_windows)
var_vec  <- numeric(n_windows)
mps_vec  <- numeric(n_windows)
date_end <- as.Date(rep(NA, n_windows))

# 3. 각 윈도우별 CSD 지표 계산
for (i in seq_len(n_windows)) {
  idx_start <- i
  idx_end   <- i + window_size - 1
  window_data <- res_vals[idx_start:idx_end]
  
  # (3.1) ACF1
  acf_res     <- acf(window_data, lag.max = 1, plot = FALSE)
  acf1_vec[i] <- acf_res$acf[2]
  
  # (3.2) VAR
  var_vec[i]  <- var(window_data, na.rm = TRUE)
  
  # (3.3) MPS (normalized)
  n_vals     <- seq_len(window_size)
  Fk_vec     <- complex(length = window_size)
  for (k in seq_len(window_size)) {
    Fk_vec[k] <- sum(window_data * exp(-2 * pi * 1i * k * n_vals / window_size))
  }
  ps_raw     <- Mod(Fk_vec)^2
  ps_norm    <- ps_raw / sum(ps_raw)
  end_k      <- floor(window_size / 8)   # 62
  mps_vec[i] <- mean(ps_norm[2:end_k], na.rm = TRUE)
  
  # (3.4) 윈도우 끝 날짜 기록
  date_end[i] <- date_vals[idx_end]
}

# 4. 결과 데이터프레임 생성 및 CSV 파일로 내보내기
result <- tibble(
  Date = date_end,
  ACF1 = acf1_vec,
  VAR  = var_vec,
  MPS  = mps_vec
)

write.csv(
  result %>% select(Date, ACF1),
  file      = "acf1_Residual_KR_Lehman.csv",
  row.names = FALSE
)
write.csv(
  result %>% select(Date, VAR),
  file      = "var_Residual_KR_Lehman.csv",
  row.names = FALSE
)
write.csv(
  result %>% select(Date, MPS),
  file      = "mps_Residual_KR_Lehman_normalized.csv",
  row.names = FALSE
)

# 5. 개별 플롯 출력 (파일 저장 없이 화면에 표시)

# A) ACF1 plot
p_acf1 <- ggplot(result, aes(x = Date, y = ACF1)) +
  geom_line(color = "steelblue", size = 0.8) +
  labs(
    title = "ACF1 of Residuals for Korea\nprior to Lehman Brothers bankruptcy (2008-09-15)",
    x     = "Date",
    y     = "ACF1"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title  = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title  = element_text(size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
print(p_acf1)

# B) VAR plot
p_var <- ggplot(result, aes(x = Date, y = VAR)) +
  geom_line(color = "darkred", size = 0.8) +
  labs(
    title = "Variance of Residuals for Korea\nprior to Lehman Brothers bankruptcy (2008-09-15)",
    x     = "Date",
    y     = "Variance"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title  = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title  = element_text(size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
print(p_var)

# C) MPS plot
p_mps <- ggplot(result, aes(x = Date, y = MPS)) +
  geom_line(color = "darkgreen", size = 0.8) +
  labs(
    title = "Mean Power Spectrum (Low Frequencies)\nof Residuals for Korea\nprior to Lehman Brothers bankruptcy (2008-09-15)",
    x     = "Date",
    y     = "MPS (normalized)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title  = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title  = element_text(size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
print(p_mps)

