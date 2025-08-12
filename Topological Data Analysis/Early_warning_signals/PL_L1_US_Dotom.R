library(quantmod)
library(dplyr)
library(TDA)
library(ggplot2)
library(pracma)   # trapz() 함수를 사용하기 위해 필요

tickers    <- c("^GSPC", "^DJI", "^IXIC", "^RUT")
crash_date <- as.Date("2000-03-10")

getSymbols(tickers, src = "yahoo", from = "1995-01-01", to = crash_date + 1, auto.assign = TRUE)

sp500     <- Cl(GSPC)
djia      <- Cl(DJI)
nasdaq    <- Cl(IXIC)
russell2k <- Cl(RUT)

merged_all <- Reduce(
  function(x, y) merge(x, y, join = "inner"),
  list(sp500, djia, nasdaq, russell2k)
)

colnames(merged_all) <- c("S_P500", "DJIA", "Nasdaq", "Russell2000")

last_idx <- which(index(merged_all) == crash_date)
stopifnot(length(last_idx) == 1)

P_matrix <- merged_all[(last_idx - 1000) : last_idx, ]
nrow(P_matrix)  # 1001이어야 함

log_returns <- diff(log(P_matrix))
log_returns <- log_returns[-1, ]
nrow(log_returns)  # 1000이어야 함

returns_df <- data.frame(
  date          = index(log_returns),
  r_S_P500      = as.numeric(log_returns[, "S_P500"]),
  r_DJIA        = as.numeric(log_returns[, "DJIA"]),
  r_Nasdaq      = as.numeric(log_returns[, "Nasdaq"]),
  r_Russell2000 = as.numeric(log_returns[, "Russell2000"])
)

w1 <- 50
n  <- nrow(returns_df)  # 1000

# persistence landscape을 계산할 스케일 범위 (tseq)
max_scale <- 0.05
tseq      <- seq(0, max_scale, length.out = 200)

# j 값을 w1부터 n까지 모두 계산
j_values <- w1:n
L1_series <- numeric(length(j_values))

# j가 save_interval의 배수일 때만 플롯 저장
save_interval <- 50

# ───────────────────────────────────────────────────────────────────────────────
# 3. 반복문: 각 j에 대해
for (j in j_values) {
  idx_start <- j - w1 + 1
  idx_end   <- j
  
  # (3.1) 윈도우 점 구름 (50 × 4)
  PC_mat <- as.matrix(
    returns_df[idx_start:idx_end, c("r_S_P500", "r_DJIA", "r_Nasdaq", "r_Russell2000")]
  )
  
  # (3.2) Persistence Diagram 계산 (0차원 + 1차원)
  Diag <- ripsDiag(
    X             = PC_mat,
    maxdimension  = 1,
    maxscale      = max_scale,
    dist          = "euclidean",
    library       = "GUDHI",
    printProgress = FALSE
  )$diagram
  
  # (3.3) 1차원 루프만 추출
  Diag_loops <- Diag[Diag[, 1] == 1, , drop = FALSE]
  if (nrow(Diag_loops) == 0) {
    message(paste0("j = ", j, " 구간에 1차원 루프가 없습니다."))
    next
  }
  
  births    <- Diag_loops[, "Birth"]
  deaths    <- Diag_loops[, "Death"]
  num_loops <- length(births)
  
  # ────────── 수정 부분 시작: persistence landscape λ_k(x) 계산 ──────────
  
  # (3.4) 각 루프마다 tseq 상의 hat 함수 f_{(b_i, d_i)}(x) 계산 → hat_matrix (num_loops × length(tseq))
  hat_matrix <- matrix(0, nrow = num_loops, ncol = length(tseq))
  for (i in seq_len(num_loops)) {
    b <- births[i]
    d <- deaths[i]
    hat_matrix[i, ] <- pmax(pmin(tseq - b, d - tseq), 0)
  }
  
  # (3.5) λ_k(x)를 계산: 각 ε에 대해 hat_matrix 행렬을 내림차순 정렬하고 k번째 값 추출
  lambdas_list <- vector("list", length = num_loops)
  for (k_idx in seq_len(num_loops)) {
    lambda_k <- apply(hat_matrix, 2, function(v) {
      sorted_vals <- sort(v, decreasing = TRUE)
      # 만약 루프 개수가 k_idx보다 작으면 0 반환
      if (length(sorted_vals) < k_idx) return(0)
      sorted_vals[k_idx]
    })
    lambdas_list[[k_idx]] <- lambda_k
  }
  
  # (3.6) numeric integration: 각 λ_k(x)에 대해 trapezoid 법칙(trapz)으로 ∫ λ_k(x) dx 근사 후 합산
  integrals <- sapply(lambdas_list, function(lambda_k) {
    trapz(tseq, lambda_k)
  })
  L1_series[j - w1 + 1] <- sum(integrals)
  
  # ────────── 수정 부분 끝 ──────────
  
  # (3.7) 시각화를 위해 λ_k(x)를 데이터프레임으로 변환
  df_landscape <- bind_rows(
    lapply(seq_len(num_loops), function(k_idx) {
      data.frame(
        epsilon = tseq,
        lambda  = lambdas_list[[k_idx]],
        k       = paste0("λ_", k_idx)
      )
    })
  )
  
  # (3.8) 그래프 제목
  title_text <- paste0("Persistence Landscape (US Dotcom) for j = ", j)
  
  # (3.9) ggplot 그리기
  p <- ggplot(df_landscape, aes(x = epsilon, y = lambda, color = k)) +
    geom_line(size = 0.8, alpha = 0.7) +
    labs(
      title = title_text,
      x     = "scale (ε)",
      y     = expression(
        lambda == "{" ~ lambda[1](x) ~ "," ~ lambda[2](x) ~ "," ~ "..." ~ "}"
      ),
      color = "Landscape\nindex k"
    ) +
    coord_cartesian(ylim = c(0, max(df_landscape$lambda) * 1.1)) +
    theme_minimal() +
    theme(
      plot.background  = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.title       = element_text(hjust = 0.5, size = 14),
      axis.title       = element_text(size = 12),
      axis.text        = element_text(size = 10),
      legend.position  = "right",
      legend.key.size  = unit(0.8, "lines"),
      legend.text      = element_text(size = 8)
    )
  
  # (3.10) j가 save_interval(50)의 배수일 때만 플롯 & 파일 저장
  if (j %% save_interval == 0) {
    print(p)
    
    filename <- paste0("PL_US_Dotcom_j=", j, ".png")
    ggsave(
      filename = filename,
      plot     = p,
      width    = 7,
      height   = 4.5,
      dpi      = 300,
      bg       = "white"
    )
  }
}

# ───────────────────────────────────────────────────────────────────────────────
# 4. 루프 밖에서 L₁-norm 시계열 그래프 그리기
df_L1 <- data.frame(
  j  = j_values,
  L1 = L1_series
)

p_L1 <- ggplot(df_L1, aes(x = j, y = L1)) +
  geom_line(color = "steelblue", size = 0.6) +
  labs(
    title = "L₁-norm of Persistence Landscape (US Dotcom crash)",
    x     = "j (윈도우 끝 인덱스)",
    y     = "L₁-norm value"
  ) +
  theme_minimal() +
  theme(
    plot.title  = element_text(hjust = 0.5, size = 14),
    axis.title  = element_text(size = 12),
    axis.text   = element_text(size = 10)
  )
 
print(p_L1)

ggsave(
  filename = "L1-norm_US_Dotcom.png",
  plot     = p_L1,
  width    = 7,
  height   = 4.5,
  dpi      = 300,
  bg       = "white"
)

write.csv(df_L1, "L1_series_us_dotcom.csv", row.names = FALSE)

