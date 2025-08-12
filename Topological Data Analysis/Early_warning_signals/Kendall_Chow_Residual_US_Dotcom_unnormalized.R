# 1. 라이브러리 로드 -----------------------------------------------------------
library(dplyr)
library(Kendall)    # Mann–Kendall τ 및 p-value 계산
library(ggplot2)    # 시각화
library(pracma)     # (Optional) trapz() 등
library(scales)     # scale_x_continuous() 등

# 2. CSV 파일 불러오기 --------------------------------------------------------
# 작업 디렉토리에 다음 세 파일이 있어야 합니다:
#   - acf1_Residual_US_Dotcom.csv
#   - var_Residual_US_Dotcom.csv
#   - mps_Residual_US_Dotcom_unnormalized.csv

acf1_df <- read.csv("acf1_Residual_US_Dotcom.csv", stringsAsFactors = FALSE) %>%
  mutate(l = as.Date(Date)) %>%
  select(l, ACF1) %>%
  arrange(l)

var_df <- read.csv("var_Residual_US_Dotcom.csv", stringsAsFactors = FALSE) %>%
  mutate(l = as.Date(Date)) %>%
  select(l, VAR) %>%
  arrange(l)

mps_df <- read.csv("mps_Residual_US_Dotcom_unnormalized.csv", stringsAsFactors = FALSE) %>%
  mutate(l = as.Date(Date)) %>%
  select(l, MPS) %>%
  arrange(l)



# 3. Mann–Kendall 검정 함수 ---------------------------------------------------
compute_MK <- function(values, w3 = 250, alpha = 0.05) {
  N <- length(values)
  tau_vec    <- rep(NA, N)
  pvalue_vec <- rep(NA, N)
  for (i in seq(w3, N)) {
    win           <- values[(i - w3 + 1):i]
    mk            <- Kendall::MannKendall(win)
    tau_vec[i]    <- mk$tau
    pvalue_vec[i] <- mk$sl
  }
  significant_up <- (tau_vec > 0) & (pvalue_vec < alpha)
  significant_up[is.na(significant_up)] <- FALSE
  runs   <- rle(significant_up)
  ends   <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  periods <- list(); idx <- 1
  for (j in seq_along(runs$values)) {
    if (runs$values[j]) {
      periods[[idx]] <- c(starts[j], ends[j])
      idx <- idx + 1
    }
  }
  list(tau = tau_vec, periods = periods)
}

# 4. 전체 구간 기반 Chow 검정 함수 ----------------------------------------------
perform_Chow_all <- function(values_all, alpha = 0.05) {
  N <- length(values_all); k <- 2
  x_full <- seq_len(N); y_full <- values_all
  lm_full   <- lm(y_full ~ x_full)
  RSS_total <- sum(residuals(lm_full)^2)
  F_vals  <- rep(NA, N)
  for (b in 2:(N - 1)) {
    lm1      <- lm(y_full[1:b]       ~ x_full[1:b]);   RSS1 <- sum(residuals(lm1)^2)
    x2       <- x_full[(b+1):N] - b
    lm2      <- lm(y_full[(b+1):N]   ~ x2);            RSS2 <- sum(residuals(lm2)^2)
    F_vals[b]<- ((RSS_total - (RSS1 + RSS2)) / k) /
      ((RSS1 + RSS2) / (N - 2 * k))
  }
  Fcrit <- qf(1 - alpha, df1 = k, df2 = N - 2 * k)
  list(break_idxs = which(F_vals > Fcrit))
}

################################################################################
# 전체 R 스크립트: Mann–Kendall 검정 + Chow 테스트(전체 구간) + τ threshold 표시 + 플롯 
#               (VAR, MPS, ACF1 – US Dotcom Crash 버전, 마지막 인덱스까지 이어지는 구간만 사용)
################################################################################

# … (1–4번은 그대로) …

# 5. 각 지표별 MK + Chow 적용 및 threshold 계산 -------------------------------
results_list <- list()
for (ind in c("ACF1","VAR","MPS")) {
  df_ind   <- switch(ind, ACF1 = acf1_df, VAR = var_df, MPS = mps_df)
  vals     <- df_ind[[ind]]
  mk_res   <- compute_MK(vals)
  chow_res <- perform_Chow_all(vals)
  
  N_ind <- length(vals)
  # ─── 마지막 인덱스까지 이어진 MK 상승구간만 골라냄 ─────────────────────────
  final_periods <- Filter(function(pr) pr[2] == N_ind, mk_res$periods)
  
  # ─── threshold: 그 구간 안에서 첫 변점의 τ ────────────────────────────────
  first_break <- NA
  for (b in chow_res$break_idxs) {
    if (any(sapply(final_periods, function(pr) b >= pr[1] && b <= pr[2]))) {
      first_break <- b
      break
    }
  }
  th <- if (!is.na(first_break)) mk_res$tau[first_break] else NA
  
  results_list[[ind]] <- list(
    df         = df_ind,
    periods    = final_periods,        # ← 마지막 인덱스까지 이어진 구간만
    breaks_all = chow_res$break_idxs,
    threshold  = th
  )
}

# 6. plot_indicator_all() 정의 (τ 값만 좌측 상단 표시) -------------------------
plot_indicator_all <- function(ind) {
  res        <- results_list[[ind]]
  df         <- res$df
  periods    <- res$periods      # final_periods만 들어있음
  breaks_all <- res$breaks_all
  th         <- res$threshold
  
  p <- ggplot(df, aes_string(x = "l", y = ind)) +
    geom_line(color = "gray70", size = 0.6)
  
  # ─── 마지막 인덱스까지 이어진 상승구간만 파란 실선 ────────────────────────
  for (pr in periods) {
    p <- p + geom_line(
      data = df[pr[1]:pr[2], ],
      aes_string(x = "l", y = ind),
      color = "steelblue", size = 0.8
    )
  }
  
  # ─── 그 구간 안의 변점만 녹색 점 ──────────────────────────────────────
  for (b in breaks_all) {
    if (any(sapply(periods, function(pr) b >= pr[1] && b <= pr[2]))) {
      p <- p + geom_point(
        data = df[b, , drop = FALSE],
        aes_string(x = "l", y = ind),
        color = "green4", shape = 4, size = 2
      )
    }
  }
  
  # ─── τ threshold 값만 노란 하이라이트 ─────────────────────────────────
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
      title = paste0(ind, " of Residuals (US Dotcom Crash)"),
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
    "MPS_Residual_US_Dotcom_Kendall_Chow_unnormalized.png"
  } else {
    paste0(ind, "_Residual_US_Dotcom_Kendall_Chow.png")
  }
  ggsave(filename = fname, plot = p,
         width = 8, height = 4, dpi = 300, bg = "white")
}


################################################################################
# --- 스크립트 끝 ---
################################################################################

