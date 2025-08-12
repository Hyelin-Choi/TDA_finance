################################################################################
# R 스크립트: VAR & MPS 지표에 대한 Kendall’s τ correlation 계산 및 이벤트 표시
################################################################################

# 1. 필요한 패키지 로드 -----------------------------------------------------------
library(dplyr)
library(Kendall)    # Mann–Kendall τ 계산
library(ggplot2)    # 시각화
library(scales)     # pretty_breaks(), date_labels(), expansion()

# 2. CSV 파일 읽어오기 -----------------------------------------------------------
df_var <- read.csv(
  "var_Residual_KR_1996.csv",
  stringsAsFactors = FALSE
) %>% mutate(Date = as.Date(Date))

df_mps <- read.csv(
  "mps_Residual_KR_1996_unnormalized.csv",
  stringsAsFactors = FALSE
) %>% mutate(Date = as.Date(Date))

# 3. 윈도우 크기 및 threshold 값 설정 --------------------------------------------
w        <- 250
thr_var  <- 0.679
thr_mps  <- 0.656

# 4. Kendall’s τ 계산 함수 -------------------------------------------------------
compute_tau <- function(x, w) {
  N       <- length(x)
  tau_vec <- rep(NA, N)
  for (i in seq(w, N)) {
    tau_vec[i] <- MannKendall(x[(i - w + 1):i])$tau
  }
  tau_vec
}

# 5. τ 값 계산 ---------------------------------------------------------------
df_var$tau <- compute_tau(df_var$VAR, w)
df_mps$tau <- compute_tau(df_mps$MPS, w)

# 6. 이벤트 정의 ---------------------------------------------------------------
events <- data.frame(
  Date  = as.Date(c("2007-02-27", "2007-10-11", "2008-09-15", "2009-11-27", "2015-06-12")),
  Label = c(
    "Chinese stock bubble of 2007\n(02/27/2007)",
    "US bear market of 2007\n(10/11/2007)",
    "Lehman Brothers Bankruptcy\n(09/15/2008)",
    "2009 Dubai debt standstill\n(11/27/2009)",
    "2015-2016 Chinese stock market crash\n(06/12/2015)"
  )
)

# 7. y축 최대값 계산 (레이블 위치용) ---------------------------------------------
ymax_var <- max(df_var$tau, na.rm = TRUE)
ymax_mps <- max(df_mps$tau, na.rm = TRUE)

# 8. VAR τ 시계열 플롯 -----------------------------------------------------------
p_var_tau <- ggplot() +
  # τ ≤ threshold 구간 (darkred)
  geom_line(
    data = df_var %>% filter(!is.na(tau) & tau <= thr_var),
    aes(x = Date, y = tau),
    color = "darkred", size = 0.8
  ) +
  # τ > threshold 구간 (red)
  geom_line(
    data = df_var %>% filter(!is.na(tau) & tau > thr_var),
    aes(x = Date, y = tau),
    color = "red", size = 0.8
  ) +
  # threshold 선
  geom_hline(
    yintercept = thr_var,
    linetype   = "dashed",
    color      = "black"
  ) +
  # T=값 노랑 형광펜
  annotate(
    "label",
    x         = min(df_var$Date),
    y         = thr_var,
    label     = paste0("T=", thr_var),
    hjust     = 0,
    vjust     = -1,
    fill      = "yellow",
    label.size= 0
  ) +
  # 이벤트 수직선
  geom_vline(
    data = events,
    aes(xintercept = Date),
    linetype = "dashed",
    color    = "black"
  ) +
  # 이벤트 레이블
  geom_text(
    data = events,
    aes(x = Date, y = ymax_var, label = Label),
    angle = 0,
    hjust = 0,
    vjust = -0.5,
    size  = 3
  ) +
  # 축 및 제목
  labs(
    title = "Kendall's τ of VAR",
    x     = "Date",
    y     = expression(tau)
  ) +
  scale_x_date(
    breaks      = pretty_breaks(n = 8),
    date_labels = "%Y-%m"
  ) +
  scale_y_continuous(
    limits = c(min(df_var$tau, na.rm = TRUE), ymax_var),
    expand = expansion(mult = c(0, 0.1))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title  = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_var_tau)

# 9. MPS τ 시계열 플롯 ----------------------------------------------------------
p_mps_tau <- ggplot() +
  geom_line(
    data = df_mps %>% filter(!is.na(tau) & tau <= thr_mps),
    aes(x = Date, y = tau),
    color = "darkgreen", size = 0.8
  ) +
  geom_line(
    data = df_mps %>% filter(!is.na(tau) & tau > thr_mps),
    aes(x = Date, y = tau),
    color = "blue", size = 0.8
  ) +
  geom_hline(
    yintercept = thr_mps,
    linetype   = "dashed",
    color      = "black"
  ) +
  annotate(
    "label",
    x         = min(df_mps$Date),
    y         = thr_mps,
    label     = paste0("T=", thr_mps),
    hjust     = 0,
    vjust     = -1,
    fill      = "yellow",
    label.size= 0
  ) +
  geom_vline(
    data = events,
    aes(xintercept = Date),
    linetype = "dashed",
    color    = "black"
  ) +
  geom_text(
    data = events,
    aes(x = Date, y = ymax_mps, label = Label),
    angle = 0,
    hjust = 0,
    vjust = -0.5,
    size  = 3
  ) +
  labs(
    title = "Kendall's τ of MPS",
    x     = "Date",
    y     = expression(tau)
  ) +
  scale_x_date(
    breaks      = pretty_breaks(n = 8),
    date_labels = "%Y-%m"
  ) +
  scale_y_continuous(
    limits = c(min(df_mps$tau, na.rm = TRUE), ymax_mps),
    expand = expansion(mult = c(0, 0.1))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title  = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p_mps_tau)



# 10. 플롯 저장: 흰색 배경으로 PNG 파일 생성 ------------------------------------
# (A) VAR τ 플롯 저장
ggsave(
  filename = "tau_VAR_KR_full.png",
  plot     = p_var_tau,
  width    = 8,
  height   = 4,
  dpi      = 300,
  bg       = "white"
)

# (B) MPS τ 플롯 저장
ggsave(
  filename = "tau_MPS_KR_full.png",
  plot     = p_mps_tau,
  width    = 8,
  height   = 4,
  dpi      = 300,
  bg       = "white"
)

################################################################################
# 10. VAR & MPS: EWS/FA/FN/TN 분류 및 확률 계산
################################################################################

# (A) 신호 정의: “유의 상승 구간 중 변점이 있는 구간” ⇒ signal_periods
get_signal_periods <- function(periods, breaks) {
  sig <- mapply(function(pr, br) {
    if (!is.na(br$global_idx)) pr else NULL
  }, periods, breaks, SIMPLIFY = FALSE)
  Filter(Negate(is.null), sig)
}

# (B) non-signal 구간 생성: 1..N 중 signal 인덱스 제외하고 연속 구간으로
get_non_signal_periods <- function(N, signal_periods) {
  sig_idx <- unlist(lapply(signal_periods, function(pr) seq(pr[1], pr[2])))
  mask    <- !(1:N %in% sig_idx)
  runs    <- rle(mask)
  ends    <- cumsum(runs$lengths)
  starts  <- ends - runs$lengths + 1
  ns <- list()
  for (j in seq_along(runs$values)) {
    if (runs$values[j]) {
      ns[[length(ns) + 1]] <- c(starts[j], ends[j])
    }
  }
  ns
}

# (C) 이벤트 인덱스 매핑 함수
map_events_to_index <- function(dates, ev_dates) {
  sapply(ev_dates, function(d) which.min(abs(dates - d)))
}

# (D) 분류 및 확률 계산 함수
compute_classification <- function(df, periods, breaks, thr, ev_dates) {
  # df: data.frame with Date and tau
  # periods: list of c(a,b) from compute_MK()
  # breaks:   list of lists, each with break_idx element
  # thr:      threshold for tau
  # ev_dates: Date vector of crisis events
  
  N <- nrow(df)
  
  # --- 1) Signal periods: "continuous significant rising trends WITH breakpoints" above thr
  signal_runs <- list()
  for (i in seq_along(periods)) {
    pr <- periods[[i]]
    br <- breaks[[i]]
    # breaks[[i]] must be a list with $global_idx
    if (is.list(br) && !is.null(br$global_idx) && !is.na(br$global_idx)) {
      # check that tau in this run is above thr
      run_tau <- df$tau[pr[1]:pr[2]]
      if (all(run_tau > thr, na.rm=TRUE)) {
        signal_runs[[length(signal_runs)+1]] <- pr
      }
    }
  }
  
  # --- 2) Non-signal periods: those parts of the series NOT in any signal
  # Build a logical mask of length N
  mask_signal <- rep(FALSE, N)
  for (pr in signal_runs) {
    mask_signal[pr[1]:pr[2]] <- TRUE
  }
  # rle on !mask_signal
  runs_ns <- rle(!mask_signal)
  ends_ns <- cumsum(runs_ns$lengths)
  starts_ns <- ends_ns - runs_ns$lengths + 1
  non_signal_runs <- list()
  idx <- 1
  for (j in seq_along(runs_ns$values)) {
    if (runs_ns$values[j]) {
      a <- starts_ns[j]; b <- ends_ns[j]
      non_signal_runs[[idx]] <- c(a,b)
      idx <- idx + 1
    }
  }
  
  # --- 3) Map crises dates to indices
  ev_idx <- sapply(ev_dates, function(d) which.min(abs(df$Date - d)))
  
  # --- 4) Classify each signal_run as EWS or FA
  A <- 0; B <- 0; C <- 0; D <- 0
  # EWS: a crisis occurs within that signal period
  for (pr in signal_runs) {
    # is there any event index in [a,b]?
    if (any(ev_idx >= pr[1] & ev_idx <= pr[2])) A <- A + 1
    else                                    B <- B + 1
  }
  # --- 5) Classify each non-signal_run as FN or TN
  for (pr in non_signal_runs) {
    if (any(ev_idx >= pr[1] & ev_idx <= pr[2])) C <- C + 1
    else                                    D <- D + 1
  }
  
  # --- 6) Compute probabilities
  total <- A + B + C + D
  p_success <- (A + D) / total * 100
  p_error   <- (B + C) / total * 100
  
  list(
    n_signal_runs      = length(signal_runs),
    n_non_signal_runs  = length(non_signal_runs),
    A = A, B = B, C = C, D = D,
    probability_success = p_success,
    probability_error   = p_error
  )
}

# 사용 예시
res_var_class <- compute_classification(
  df       = df_var,
  periods  = results_list$VAR$periods,
  breaks   = results_list$VAR$breaks,
  thr      = thr_var,
  ev_dates = events$Date
)

print(res_var_class)

