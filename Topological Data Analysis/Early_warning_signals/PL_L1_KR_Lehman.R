\# ───────────────────────────────────────────────────────────────────────────────
# 필요한 라이브러리 로드
# ───────────────────────────────────────────────────────────────────────────────
library(quantmod)
library(dplyr)
library(TDA)
library(ggplot2)
library(pracma)
library(xts)

# ───────────────────────────────────────────────────────────────────────────────
# 1. 데이터 로딩: 한국 지수 CSV에서 4개 지수 가격 불러오기
# ───────────────────────────────────────────────────────────────────────────────
kr_df <- read.csv("4_Stock_indices_KR.csv", stringsAsFactors = FALSE)

kr_df <- kr_df %>%
  mutate(
    CleanDate = gsub('^="|"$', "", 일자),
    Date      = as.Date(CleanDate, format = "%Y/%m/%d")
  ) %>%
  { if (any(is.na(.$Date))) stop("Date 변환 중 NA 발생: 날짜 형식을 확인하세요.") else . } %>%
  select(Date, KOSPI200, KOSPI_Manufacturing, KOSPI_Electronics, KOSDAQ)

# bankruptcy_date: Lehman Brothers bankruptcy date (2008-09-15)
bankruptcy_date <- as.Date("2008-09-15")

# CSV 데이터는 2000-10-16부터 시작하므로, bankruptcy_date + 1일까지 포함
kr_xts_full <- xts(
  x = kr_df %>% select(KOSPI200, KOSPI_Manufacturing, KOSPI_Electronics, KOSDAQ),
  order.by = kr_df$Date
)
kr_xts <- window(kr_xts_full, end = bankruptcy_date + 1)

# ───────────────────────────────────────────────────────────────────────────────
# 2. P_matrix 생성: bankruptcy_date 이전 1000 거래일 (총 1001행)
# ───────────────────────────────────────────────────────────────────────────────
possible_idx <- which(index(kr_xts) <= bankruptcy_date)
if (length(possible_idx) == 0) stop("bankruptcy_date 이전에 거래 데이터가 없습니다.")
last_idx <- max(possible_idx)

P_matrix <- kr_xts[(last_idx - 1000) : last_idx, ]
nrow(P_matrix)  # 1001

# ───────────────────────────────────────────────────────────────────────────────
# 3. 로그 수익률 계산: diff(log(P_matrix)) → 1000 × 4
# ───────────────────────────────────────────────────────────────────────────────
log_returns <- diff(log(P_matrix))
log_returns <- log_returns[-1, ]  # 첫 행(NA) 제거
nrow(log_returns)  # 1000

returns_df <- data.frame(
  date                   = index(log_returns),
  r_KOSPI200             = as.numeric(log_returns[, "KOSPI200"]),
  r_KOSPI_Manufacturing  = as.numeric(log_returns[, "KOSPI_Manufacturing"]),
  r_KOSPI_Electronics    = as.numeric(log_returns[, "KOSPI_Electronics"]),
  r_KOSDAQ               = as.numeric(log_returns[, "KOSDAQ"])
)

# ───────────────────────────────────────────────────────────────────────────────
# 4. 슬라이딩 윈도우 반복 계산 (w1 = 50)
#    - 각 윈도우(50×4)에서 퍼시스턴스 다이어그램 → 1차원 루프 → L1-norm
#    - j가 50의 배수일 때만 PL(hat) 함수 그래프 저장
# ───────────────────────────────────────────────────────────────────────────────
w1 <- 50
n  <- nrow(returns_df)  # 1000
max_scale <- 0.05
tseq      <- seq(0, max_scale, length.out = 200)

j_values   <- w1:n
L1_series  <- numeric(length(j_values))
save_interval <- 50

for (j in j_values) {
  idx_start <- j - w1 + 1
  idx_end   <- j
  
  # (4.1) 윈도우 점 구름 (50×4)
  PC_mat <- as.matrix(
    returns_df[idx_start:idx_end, c("r_KOSPI200", "r_KOSPI_Manufacturing", "r_KOSPI_Electronics", "r_KOSDAQ")]
  )
  
  # (4.2) Persistence Diagram 계산 (0차원+1차원)
  Diag <- ripsDiag(
    X            = PC_mat,
    maxdimension = 1,
    maxscale     = max_scale,
    dist         = "euclidean",
    library      = "GUDHI",
    printProgress = FALSE
  )$diagram
  
  # (4.3) 1차원 루프만 추출
  Diag_loops <- Diag[Diag[, 1] == 1, , drop = FALSE]
  if (nrow(Diag_loops) == 0) {
    message(paste0("j = ", j, " 구간에 1차원 루프가 없습니다."))
    next
  }
  
  births <- Diag_loops[, "Birth"]
  deaths <- Diag_loops[, "Death"]
  
  # (4.4) L1-norm 계산: area = (death - birth)^2 / 4
  areas <- (deaths - births)^2 / 4
  L1_series[j - w1 + 1] <- sum(areas)
  
  # (4.5) hat 함수 계산(시각화)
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
  
  # (4.6) 그래프 제목: 표현을 자연스럽게 수정
  title_text <- paste0("PL of transient loops (Korea indices) for Lehman Brothers bankruptcy, j = ", j)
  
  # (4.7) ggplot으로 hat 함수 그리기 (배경 흰색, x축 레이블 "scale ε")
  p <- ggplot(df_loops, aes(x = epsilon, y = value, group = loop_id, color = loop_id)) +
    geom_line(size = 0.8, alpha = 0.6) +
    labs(
      title = title_text,
      x     = "scale ε",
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
  
  # (4.8) j가 50의 배수인 경우만 화면에 표시 & 파일 저장
  if (j %% save_interval == 0) {
    print(p)
    
    filename <- paste0("PL_KR_Lehman_j=", j, ".png")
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
# 5. for문 밖에서 L1-norm 시계열 그래프 그리기 (Korea 버전 제목)
# ───────────────────────────────────────────────────────────────────────────────
df_L1 <- data.frame(
  j  = j_values,
  L1 = L1_series
)

p_L1 <- ggplot(df_L1, aes(x = j, y = L1)) +
  geom_line(color = "steelblue", size = 0.5) +
  labs(
    title = "L1-norm of PL for KR Lehman Brothers bankruptcy",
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
  filename = "L1-norm_KR_Lehman.png",
  plot     = p_L1,
  width    = 6,
  height   = 4,
  dpi      = 300,
  bg       = "white"
)

write.csv(df_L1, "L1_series_korea_Lehman.csv", row.names = FALSE)
