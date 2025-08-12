library(quantmod)
library(dplyr)
library(TDA)
library(ggplot2)
library(pracma)

tickers    <- c("^GSPC", "^DJI", "^IXIC", "^RUT")
crash_date <- as.Date("2008-09-15")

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

merged_all

last_idx <- which(index(merged_all) == crash_date)
stopifnot(length(last_idx) == 1)

P_matrix <- merged_all[(last_idx - 1000) : last_idx, ]
nrow(P_matrix)

log_returns <- diff(log(P_matrix))
log_returns <- log_returns[-1,]
nrow(log_returns)

returns_df <- data.frame(
  date          = index(log_returns), 
  r_S_P500      = as.numeric(log_returns[, "S_P500"]),
  r_DJIA        = as.numeric(log_returns[, "DJIA"]),
  r_Nasdaq      = as.numeric(log_returns[, "Nasdaq"]),
  r_Russell2000 = as.numeric(log_returns[, "Russell2000"])
)

w1 <- 50
n  <- nrow(returns_df)  # 1000

max_scale <- 0.05
tseq      <- seq(0, max_scale, length.out = 200)

# j 값을 w1부터 n까지 모두 계산
j_values <- w1:n
# L1_norm을 저장할 벡터 초기화 (길이 = n - w1 + 1)
L1_series <- numeric(length(j_values))

# j가 50의 배수일 때만 transient loop 그래프를 파일로 저장
save_interval <- 50

# ───────────────────────────────────────────────────────────────────────────────
# 3. 반복문: 각 j에 대해
for (j in j_values) {
  idx_start <- j - w1 + 1  # 윈도우 시작 인덱스
  idx_end   <- j           # 윈도우 끝 인덱스
  
  # (3.1) 해당 윈도우의 점 구름 매트릭스 생성 (50×4)
  PC_mat <- as.matrix(
    returns_df[idx_start:idx_end, c("r_S_P500", "r_DJIA", "r_Nasdaq", "r_Russell2000")]
  )
  
  # (3.2) Persistence Diagram 계산 (0차원+1차원)
  Diag <- ripsDiag(
    X            = PC_mat,
    maxdimension = 1,
    maxscale     = max_scale,
    dist         = "euclidean",
    library      = "GUDHI",
    printProgress = FALSE
  )$diagram
  
  # (3.3) 1차원 루프만 추출
  Diag_loops <- Diag[Diag[, 1] == 1, , drop = FALSE]
  if (nrow(Diag_loops) == 0) {
    message(paste0("j = ", j, " 구간에 1차원 루프가 없습니다."))
    next
  }
  
  births <- Diag_loops[, "Birth"]
  deaths <- Diag_loops[, "Death"]
  
  # (3.4) 각 (birth, death)에 대해 area = (death - birth)^2 / 4 계산 → L1-norm
  areas <- (deaths - births)^2 / 4
  L1_series[j - w1 + 1] <- sum(areas)
  
  # (3.5) 각 (birth, death)마다 hat 함수 계산(시각화용)
  k <- length(births)
  hat_list <- vector("list", length = k)
  for (i in seq_len(k)) {
    b <- births[i]
    d <- deaths[i]
    hat_vals <- pmax(pmin(tseq - b, d - tseq), 0)
    hat_list[[i]] <- data.frame(
      epsilon = tseq,
      value   = hat_vals,
      loop_id = paste0("(", round(b, 4), ", ", round(d, 4), ")")
    )
  }
  
  df_loops <- bind_rows(hat_list)
  if (nrow(df_loops) == 0) {
    message(paste0("j = ", j, " hat 함수 데이터가 없습니다."))
    next
  }
  
  # (3.6) 그래프 제목
  title_text <- paste0("PL of transient loops (US Lehman Brothers bankruptcy) for j = ", j)
  
  # (3.7) ggplot으로 hat 함수 모두 그리기 (배경 흰색)
  p <- ggplot(df_loops, aes(x = epsilon, y = value, group = loop_id, color = loop_id)) +
    geom_line(size = 0.8, alpha = 0.6) +
    labs(
      title = title_text,
      x     = "scale",
      y     = "PL(scale)",
      color = "Birth–Death"
    ) +
    coord_cartesian(ylim = c(0, 0.004)) +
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
  
  # (3.8) j가 save_interval(50)의 배수일 때만 화면에 표시 & 파일 저장
  if (j %% save_interval == 0) {
    print(p)  # 화면에 한 번만 플롯
    
    filename <- paste0("PL_US_Lehman_j=", j, ".png")
    ggsave(
      filename = filename,
      plot     = p,
      width    = 6,
      height   = 4,
      dpi      = 300,
      bg       = "white"
    )
  }
}

# ───────────────────────────────────────────────────────────────────────────────
# 4. for 문 밖에서 L1-norm 시계열 그래프 그리기
df_L1 <- data.frame(
  j  = j_values,
  L1 = L1_series
)

p_L1 <- ggplot(df_L1, aes(x = j, y = L1)) +
  geom_line(color = "steelblue", size = 0.5) +
  labs(
    title = "L1-norm of PL for US Lehman Brothers bankruptcy",
    x     = "j",
    y     = "L1-norm value"
  ) +
  theme_minimal() +
  theme(
    plot.title  = element_text(hjust = 0.5, size = 14),
    axis.title  = element_text(size = 12),
    axis.text   = element_text(size = 10)
  )

print(p_L1)

ggsave(
  filename = "L1-norm_US_Lehman.png",
  plot     = p_L1,
  width    = 6,
  height   = 4,
  dpi      = 300,
  bg       = "white"
)

write.csv(df_L1, "L1_series_us_Lehman.csv", row.names = FALSE)

