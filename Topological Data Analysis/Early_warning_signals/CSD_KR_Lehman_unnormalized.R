# ───────────────────────────────────────────────────────────────────────────────
# Critical slowing down indicators on L1-norm time series
#   - Indicators: ACF1 (lag‐1 autocorrelation), Variance, MPS (mean power spectrum at low frequencies)
#   - Window size: 500
#   - Input:  L1_series_korea_Lehman.csv (columns: j, L1)
#   - Output: acf1_series.csv, var_series.csv, mps_series.csv + 개별 플롯
# ───────────────────────────────────────────────────────────────────────────────

# 0. 필요한 라이브러리 로드
library(dplyr)
library(ggplot2)

# 1. L1‐norm 시계열 읽어오기
df_l1 <- read.csv("L1_series_korea_Lehman.csv", stringsAsFactors = FALSE)
# df_l1: columns "j", "L1"
L1_vals <- df_l1$L1    # [y(50), ..., y(1000)]
j_vals   <- df_l1$j    # 실제 j 인덱스 50~1000

# 2. 슬라이딩 윈도우 설정
window_size <- 500
n_total     <- length(L1_vals)          # 1000-50+1 = 951
n_windows   <- n_total - window_size + 1 # 951 - 500 + 1 = 452 윈도우

# 3. 결과 저장용 벡터 & 대응 j(end) 초기화
acf1_vec <- numeric(n_windows)
var_vec  <- numeric(n_windows)
mps_vec  <- numeric(n_windows)
j_end    <- integer(n_windows)  # 각 윈도우의 끝 j 값 (즉 l)

# 4. 각 윈도우별 CSD 지표 계산
for (i in seq_len(n_windows)) { #i = 1 ~ 452
  # i = 1일 때 window_data는 y(50)~y(549)에 해당
  idx_start <- i
  idx_end   <- i + window_size - 1
  
  window_data <- L1_vals[idx_start:idx_end] # 1:500 ~ 452:951([y(50), ...,y(549)] ~ [y(501), ..., y(1000)])
  
  # (4.1) ACF1: lag.max = 1, plot = FALSE → acf_res$acf[2]가 lag‐1 상관계수
  acf_res     <- acf(window_data, lag.max = 1, plot = FALSE)
  acf1_vec[i] <- acf_res$acf[2]
  
  # (4.2) VAR: 표본 분산
  var_vec[i]  <- var(window_data, na.rm = TRUE)
  
  # (4.3) MPS: 직접 F_k 계산 → 파워 스펙트럼 → 정규화 → k=2~62 평균
  #  (i) 해당 윈도우에 대응하는 실제 j값 벡터
  n_vals <- j_vals[idx_start:idx_end]  # 예: 50:549 ~ 501:1000
  
  #  (ii) F_k(l)를 k = 1:500 범위에서 계산
  Fk_vec <- complex(length = window_size)  # 복소수 벡터 길이 500 할당
  for (k in seq_len(window_size)) { # k=1~500
    # F_k = Σ_{n in n_vals} window_data[n - idx_start + 1] * exp(-2π i k n / 500)
    # 인덱스를 맞추기 위해 window_data에서 (n - idx_start + 1)를 사용
    Fk_vec[k] <- sum(window_data * exp(-2 * pi * 1i * k * n_vals / window_size))
  }
  
  #  (iii) 파워 스펙트럼 PSk = |F_k|^2
  ps_raw  <- Mod(Fk_vec)^2 # PS_1(l), ..., PS_500(l) 
  #  (iv) 정규화: 합 = 1
  #ps_norm <- ps_raw / sum(ps_raw)
  #  (v) MPS 계산: k = 2 ~ (window_size/8 = 62) 구간 평균
  mps_vec[i] <- mean(ps_raw[2:(window_size / 8)])
  # (4.4) 해당 윈도우의 끝 j (즉 l값)를 기록
  j_end[i] <- j_vals[idx_end]
}

# 5. 데이터 프레임 생성
result <- tibble(
  l    = j_end,      # 549, 550, ..., 1000
  ACF1 = acf1_vec,
  VAR  = var_vec,
  MPS  = mps_vec
)

# 6. CSV 파일로 내보내기
write.csv(result %>% select(l, ACF1),
          file = "acf1_KR_Lehman.csv", row.names = FALSE)
write.csv(result %>% select(l, VAR),
          file = "var_KR_Lehman.csv",  row.names = FALSE)
write.csv(result %>% select(l, MPS),
          file = "mps_KR_Lehman_unnormalized.csv",  row.names = FALSE)

# 7. 각각 개별 플롯 출력

# A) ACF1 plot
p_acf1 <- ggplot(result, aes(x = l, y = ACF1)) +
  geom_line(color = "steelblue", size = 0.8) +
  labs(
    title = "ACF1 of L1-norms for the KR stock indices \n prior to Lehman Brothers bankruptcy (09/15/2008)",
    x     = "Date",
    y     = "ACF1"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12)
  )
print(p_acf1)
#ggsave("ACF1_KR_Lehman.png", plot = p_acf1, width = 8, height = 5, dpi = 300)

# B) VAR plot
p_var <- ggplot(result, aes(x = l, y = VAR)) +
  geom_line(color = "darkred", size = 0.8) +
  labs(
    title = "Variance of L1-norms for the KR stock indices \n prior to Lehman Brothers bankruptcy (09/15/2008)",
    x     = "Date",
    y     = "Variance"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12)
  )
print(p_var)
#ggsave("VAR_KR_Lehman.png", plot = p_var, width = 8, height = 5, dpi = 300)


# C) MPS plot
p_mps <- ggplot(result, aes(x = l, y = MPS)) +
  geom_line(color = "darkgreen", size = 0.8) +
  labs(
    title = "Mean Power Spectrum (Low Frequencies) \n of L1-norms for the KR stock indices \n prior to Lehman Brothers bankruptcy (09/15/2008)",
    x     = "Date",
    y     = "MPS (unnormalized)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12)
  )
print(p_mps)
ggsave("MPS_KR_Lehman_unnormalized.png", plot = p_mps, width = 8, height = 5, dpi = 300)


