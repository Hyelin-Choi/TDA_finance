################################################################################
# 전체 R 스크립트: Mann–Kendall 검정 + Chow 테스트(전체 구간) 
#               + 첫 번째 유의미 구간 내 변점에서 τ 값을 threshold로 사용 
#               + τ threshold 값만 노란 형광펜으로 좌측 상단에 표시
#               (Residual KR Lehman, normalized MPS 버전)
################################################################################

# 1. 라이브러리 로드 -----------------------------------------------------------
library(dplyr)
library(Kendall)    # Mann–Kendall τ 및 p-value 계산
library(ggplot2)    # 시각화
library(pracma)     # (Optional) trapz() 등
library(scales)     # scale_x_continuous() 등

# 2. CSV 파일 불러오기 --------------------------------------------------------
#   - acf1_Residual_KR_Lehman.csv
#   - var_Residual_KR_Lehman.csv
#   - mps_Residual_KR_Lehman_normalized.csv

acf1_df <- read.csv("acf1_Residual_KR_Lehman.csv", stringsAsFactors = FALSE) %>%
  mutate(l = as.Date(Date)) %>%
  select(l, ACF1) %>%
  arrange(l)

var_df <- read.csv("var_Residual_KR_Lehman.csv", stringsAsFactors = FALSE) %>%
  mutate(l = as.Date(Date)) %>%
  select(l, VAR) %>%
  arrange(l)

mps_df <- read.csv("mps_Residual_KR_Lehman_normalized.csv", stringsAsFactors = FALSE) %>%
  mutate(l = as.Date(Date)) %>%
  select(l, MPS) %>%
  arrange(l)

# 3. Mann–Kendall 검정 함수 ---------------------------------------------------
compute_MK <- function(values, w3 = 250, alpha = 0.05) {
  N <- length(values)
  tau_vec    <- rep(NA, N)
  pvalue_vec <- rep(NA, N)
  for (i in seq(w3, N)) {
    win        <- values[(i - w3 + 1):i]
    mk         <- Kendall::MannKendall(win)
    tau_vec[i] <- mk$tau
    pvalue_vec[i] <- mk$sl
  }
  sig_up <- (tau_vec > 0) & (pvalue_vec < alpha)
  sig_up[is.na(sig_up)] <- FALSE
  runs  <- rle(sig_up)
  ends  <- cumsum(runs$lengths)
  starts<- ends - runs$lengths + 1
  periods <- mapply(function(s,e) c(s,e), starts[runs$values], ends[runs$values], SIMPLIFY=FALSE)
  list(tau = tau_vec, periods = periods, significant_up = sig_up)
}

# 4. Chow 테스트 함수 --------------------------------------------------------
perform_Chow_all <- function(values_all, alpha = 0.05) {
  N <- length(values_all); k <- 2
  x <- seq_len(N); y <- values_all
  lm_full   <- lm(y ~ x)
  RSS_total <- sum(residuals(lm_full)^2)
  F_vals    <- rep(NA, N)
  for (b in 2:(N-1)) {
    lm1 <- lm(y[1:b] ~ x[1:b]);               RSS1 <- sum(residuals(lm1)^2)
    lm2 <- lm(y[(b+1):N] ~ I(x[(b+1):N] - b)); RSS2 <- sum(residuals(lm2)^2)
    F_vals[b] <- ((RSS_total - (RSS1+RSS2))/k) / ((RSS1+RSS2)/(N-2*k))
  }
  Fcrit <- qf(0.95, df1=k, df2=N-2*k)
  list(break_idxs = which(F_vals > Fcrit), Fcrit = Fcrit)
}

# 5. 지표별 MK+Chow 적용 및 τ threshold 계산 ------------------------------------
results_list <- list()

for (ind in c("ACF1","VAR","MPS")) {
  df_ind   <- switch(ind,
                     ACF1 = acf1_df,
                     VAR  = var_df,
                     MPS  = mps_df)
  vals     <- df_ind[[ind]]
  mk_res   <- compute_MK(vals)
  chow_res <- perform_Chow_all(vals)
  
  # ─── 마지막 인덱스까지 이어진 유의미 상승구간만 선택 ────────────────────
  N_ind <- length(vals)
  final_periods <- Filter(function(pr) pr[2] == N_ind, mk_res$periods)
  
  # ─── 그 구간 안의 첫 번째 변점에서 τ를 threshold로 설정 ───────────────
  first_break <- NA
  for (b in chow_res$break_idxs) {
    if (any(sapply(final_periods, function(pr) b >= pr[1] && b <= pr[2]))) {
      first_break <- b
      break
    }
  }
  th <- if (!is.na(first_break)) mk_res$tau[first_break] else NA
  
  results_list[[ind]] <- list(
    df        = df_ind,
    periods   = final_periods,
    breaks    = chow_res$break_idxs,
    threshold = th
  )
}

# 6. 플롯 함수 정의: τ 값만 노란 형광펜으로 좌측 상단에 표시 -----------------------------
plot_indicator_all <- function(ind) {
  res      <- results_list[[ind]]
  df       <- res$df
  periods  <- res$periods      # 이제 마지막 인덱스까지 이어진 구간만
  breaks   <- res$breaks
  th       <- res$threshold
  
  p <- ggplot(df, aes_string(x = "l", y = ind)) +
    geom_line(color = "gray70", size = 0.6)
  
  # ─── 해당 구간만 파란 실선 ─────────────────────────────────────────────
  for (pr in periods) {
    p <- p + geom_line(
      data = df[pr[1]:pr[2], ], aes_string(x = "l", y = ind),
      color = "steelblue", size = 0.8
    )
  }
  
  # ─── 그 구간 내 변점만 녹색 점 ───────────────────────────────────────
  for (b in breaks) {
    if (any(sapply(periods, function(pr) b >= pr[1] && b <= pr[2]))) {
      p <- p + geom_point(
        data = df[b, , drop=FALSE], aes_string(x = "l", y = ind),
        color = "green4", shape = 4, size = 2
      )
    }
  }
  
  # ─── τ threshold annotate ─────────────────────────────────────────────
  p <- p + annotate("label",
                    x         = min(df$l),
                    y         = Inf,
                    label     = paste0("τ = ", round(th, 3)),
                    hjust     = 0,
                    vjust     = 1.5,
                    fill      = "yellow",
                    label.size= 0
  ) +
    labs(
      title = paste0(ind, " of Residuals for Korea\nprior to Lehman Brothers bankruptcy (2008-09-15)"),
      x     = "l (Sliding Window Index)",
      y     = ind
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(hjust = 0.5, size = 14)) +
    scale_x_continuous(
      breaks = seq(min(df$l), max(df$l), by = 100),
      expand = expansion(add = c(0,0))
    )
  
  return(p)
}

# 7. 플롯 생성 및 저장 --------------------------------------------------------
for (ind in c("ACF1","VAR","MPS")) {
  p <- plot_indicator_all(ind)
  print(p)
  fname <- if (ind == "MPS") {
    "MPS_Residual_KR_Lehman_normalized_Kendall_Chow.png"
  } else {
    paste0(ind, "_Residual_KR_Lehman_Kendall_Chow.png")
  }
  ggsave(filename = fname, plot = p,
         width = 8, height = 4, dpi = 300, bg = "white")
}

################################################################################
# --- 스크립트 끝 ---
################################################################################
