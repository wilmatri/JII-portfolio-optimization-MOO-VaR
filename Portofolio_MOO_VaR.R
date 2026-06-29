###############################################################
# SKRIPSI
# ANALISIS PORTOFOLIO SAHAM SYARIAH (JII)
# METODE: MULTI-OBJECTIVE OPTIMIZATION (MOO)
# DAN VALUE AT RISK (VaR)
#
# Nama   : Wilma Tri Andayani
# NIM    : 22106010022
# Data   : Jakarta Islamic Index (JII)
# Periode: 2021 – 2025
###############################################################


# ============================================================
# 0. LOAD LIBRARY
# ============================================================

library(quantmod)  # ambil data harga saham dari Yahoo Finance
library(openxlsx)  # ekspor hasil ke file Excel (.xlsx)
library(quadprog)  # solver Quadratic Programming untuk MOO
library(tseries)   # uji normalitas Jarque-Bera
library(moments)   # hitung skewness dan kurtosis
library(MASS)      # simulasi distribusi multivariat normal (mvrnorm)


# ============================================================
# 1. PERSIAPAN DATA
# ============================================================
# Mengambil harga adjusted close bulanan 23 saham JII 2021–2025.
# Ad() → adjusted close | to.monthly() → konversi ke bulanan
# (indexAt = "lastof" → ambil harga hari terakhir tiap bulan)
# Hasil: matriks adj_close_monthly ukuran 60 bulan × 23 saham
# ============================================================

tickers <- c(
  "ADRO.JK","AKRA.JK","ANTM.JK","BRIS.JK","BRPT.JK",
  "CPIN.JK","EXCL.JK","ICBP.JK","INCO.JK","INDF.JK",
  "INKP.JK","INTP.JK","KLBF.JK","MDKA.JK","MIKA.JK",
  "PGAS.JK","PTBA.JK","PTPP.JK","SMGR.JK","TLKM.JK",
  "TPIA.JK","UNTR.JK","UNVR.JK"
)

getSymbols(
  tickers,
  from = "2021-01-01",
  to   = "2025-12-31",
  src  = "yahoo"
)

adj_close_monthly <- do.call(
  merge,
  lapply(tickers, function(ticker) {
    to.monthly(
      Ad(get(ticker)),
      indexAt = "lastof",
      OHLC    = FALSE
    )
  })
)

colnames(adj_close_monthly) <- gsub(".JK", "", tickers)

cat("=== DATA BERHASIL DIAMBIL ===\n")
cat("Jumlah saham  :", ncol(adj_close_monthly), "\n")
cat("Jumlah periode:", nrow(adj_close_monthly), "bulan\n")


# ============================================================
# 2. PERHITUNGAN LOG RETURN BULANAN
# ============================================================
# Rumus: r_t = ln(P_t) - ln(P_{t-1})
# diff(log(P)) menghitung selisih log harga antar bulan
# na.omit() membuang baris NA pada bulan pertama
# Hasil: matriks log_return ukuran 59 bulan × 23 saham
# ============================================================

log_return <- na.omit(
  diff(log(adj_close_monthly))
)

cat("\n=== LOG RETURN BULANAN ===\n")
cat(
  "Dimensi:",
  nrow(log_return), "bulan x",
  ncol(log_return), "saham\n"
)


# ============================================================
# 3. STATISTIK DESKRIPTIF
# ============================================================
# Rumus:
#   Mean     = (1/T) Σ r_t
#   Std_Dev  = sqrt[ (1/(T-1)) Σ (r_t - mean)^2 ]
#   Skewness = E[(r-μ)^3] / σ^3
#   Kurtosis = E[(r-μ)^4] / σ^4  (normal = 3)
# ============================================================

cat("\n=== STATISTIK DESKRIPTIF ===\n")

desc_stats <- data.frame(
  Saham    = colnames(log_return),
  Mean     = round(apply(log_return, 2, mean),     6),
  Std_Dev  = round(apply(log_return, 2, sd),       6),
  Min      = round(apply(log_return, 2, min),      6),
  Max      = round(apply(log_return, 2, max),      6),
  Skewness = round(apply(log_return, 2, skewness), 4),
  Kurtosis = round(apply(log_return, 2, kurtosis), 4)
)

print(desc_stats)


# ============================================================
# 4. SELEKSI SAHAM DENGAN EXPECTED RETURN POSITIF
# ============================================================
# Filter saham dengan Mean > 0 (return rata-rata positif)
# Saham dengan mean ≤ 0 tidak layak masuk portofolio optimal
# ============================================================

cat("\n=== SELEKSI EXPECTED RETURN POSITIF ===\n")

return_positif <- desc_stats[desc_stats$Mean > 0, ]

print(return_positif)

cat(
  "\nJumlah saham return positif :",
  nrow(return_positif), "saham\n"
)


# ============================================================
# FILTER DATA RETURN POSITIF
# ============================================================

selected_positive <- return_positif$Saham
log_return_pos    <- log_return[, selected_positive]


# ============================================================
# 5. UJI NORMALITAS JARQUE-BERA
# ============================================================
# Rumus: JB = (T/6) * [ S^2 + (K-3)^2 / 4 ]
#   S = skewness sampel, K = kurtosis sampel, T = jumlah obs
#   JB ~ Chi-Square(df=2) di bawah H0
# H0: data normal (S=0, K=3) → gagal tolak jika p-value > 0.05
# ============================================================

cat("\n=== UJI NORMALITAS JARQUE-BERA ===\n")

jb_results <- data.frame(
  Saham   = colnames(log_return_pos),
  JB_stat = NA_real_,
  p_value = NA_real_,
  Normal  = NA_character_
)

for (i in 1:ncol(log_return_pos)) {
  jb_test <- jarque.test(as.numeric(log_return_pos[, i]))
  jb_results$JB_stat[i] <- round(jb_test$statistic, 4)
  jb_results$p_value[i] <- round(jb_test$p.value,   4)
  jb_results$Normal[i]  <- ifelse(
    jb_test$p.value > 0.05, "NORMAL", "TIDAK NORMAL"
  )
}

print(jb_results)

cat(
  "\nJumlah saham normal :",
  sum(jb_results$Normal == "NORMAL"), "saham\n"
)


# ============================================================
# 6. SELEKSI SAHAM NORMAL (SAHAM FINAL UNTUK MOO)
# ============================================================
# Saham yang lolos dua seleksi (return positif + normal JB)
# digunakan sebagai input optimasi MOO
# mu    = vektor expected return: mu_i = (1/T) Σ r_{i,t}
# Sigma = matriks kovarians: Σ_{ij} = Cov(r_i, r_j)
# ============================================================

cat("\n=== SAHAM LOLOS SELEKSI ===\n")

saham_final <- jb_results[jb_results$Normal == "NORMAL", ]

print(saham_final)

cat(
  "\nJumlah saham akhir untuk optimasi :",
  nrow(saham_final), "saham\n"
)


# ============================================================
# FILTER DATA FINAL UNTUK OPTIMASI MOO
# ============================================================

selected_final   <- saham_final$Saham
log_return_final <- log_return_pos[, selected_final]


# ============================================================
# EXPECTED RETURN DAN KOVARIANS FINAL
# ============================================================

mu    <- colMeans(log_return_final)   # mu_i = mean return saham ke-i
Sigma <- cov(log_return_final)        # Sigma_{ij} = Cov(r_i, r_j)


# ============================================================
# RINGKASAN ELIMINASI SAHAM
# ============================================================

ringkasan_eliminasi <- data.frame(
  Tahap = c(
    "Populasi saham JII",
    "Purposive Sampling",
    "Expected Return Positif",
    "Distribusi Normal",
    "Saham untuk Optimasi MOO"
  ),
  Jumlah_Saham = c(
    52,
    23,
    nrow(return_positif),
    nrow(saham_final),
    nrow(saham_final)
  )
)

cat("\n=====================================\n")
cat("RINGKASAN ELIMINASI SAHAM\n")
cat("=====================================\n")
print(ringkasan_eliminasi)


# ============================================================
# DAFTAR SAHAM FINAL UNTUK MOO
# ============================================================

cat("\n=== SAHAM FINAL UNTUK OPTIMASI MOO ===\n")
print(selected_final)


# ============================================================
# 7. MULTI-OBJECTIVE OPTIMIZATION (MOO)
# ============================================================
# Tujuan: mencari bobot w yang simultan memaksimalkan return
#         dan meminimalkan risiko (Pareto Frontier).
#
# Formulasi MOO:
#   max f1(w) = mu^T w            (return portofolio)
#   min f2(w) = w^T Sigma w       (varians portofolio)
#   s.t. sum(w) = 1, w_i >= 0
#
# Weighted-Sum Scalarization → satu fungsi skalar:
#   min F(w) = (1-lambda)(w^T Sigma w) - lambda(mu^T w)
#   lambda ∈ [0,1]: lambda=0 → pure min risk
#                   lambda=1 → pure max return
#
# Diselesaikan dengan Quadratic Programming (solve.QP):
#   min (1/2) w^T D w - d^T w
#   D = 2(1-lambda)Sigma + ε*I   (ε=1e-8 agar D positive definite)
#   d = lambda * mu
#   Kendala: A^T w >= b  (baris 1: sum=1 [equality]; baris 2+: w>=0)
#
# Portofolio optimal dipilih berdasarkan Sharpe Ratio tertinggi:
#   Sharpe = mu_p / sigma_p
#   mu_p    = w^T mu
#   sigma_p = sqrt(w^T Sigma w)
# ============================================================

cat("\n=== MULTI-OBJECTIVE OPTIMIZATION ===\n")
cat("Objektif 1 : Maksimalkan Return\n")
cat("Objektif 2 : Minimalkan Risiko\n")
cat("Metode     : Weighted-Sum Scalarization\n")
cat("Optimasi   : Quadratic Programming\n\n")

n_saham  <- length(mu)
n_pareto <- 100
lambdas  <- seq(0, 1, length.out = n_pareto) # 100 nilai lambda [0,1]


# ============================================================
# FUNGSI SHARPE RATIO
# ============================================================

hitung_sharpe <- function(w) {
  mu_p    <- sum(w * mu)                                    # w^T mu
  sigma_p <- sqrt(as.numeric(t(w) %*% Sigma %*% w))        # sqrt(w^T Sigma w)
  if (sigma_p == 0) return(NA)
  return(mu_p / sigma_p)                                    # Sharpe = mu_p / sigma_p
}


# ============================================================
# PEMBENTUKAN PARETO FRONTIER
# ============================================================

pareto_frontier <- data.frame()

for (lam in lambdas) {
  tryCatch({
    
    D_mat <- 2 * (1 - lam) * Sigma + diag(1e-8, n_saham)  # D = 2(1-λ)Σ + εI
    d_vec <- lam * mu                                       # d = λμ
    A_mat <- cbind(rep(1, n_saham), diag(n_saham))         # kendala sum=1 dan w>=0
    b_vec <- c(1, rep(0, n_saham))
    
    sol   <- solve.QP(
      Dmat = D_mat, dvec = d_vec,
      Amat = A_mat, bvec = b_vec,
      meq  = 1       # baris pertama A adalah kendala equality (sum=1)
    )
    
    w_opt <- pmax(sol$solution, 0)  # pastikan tidak ada bobot negatif kecil
    w_opt <- w_opt / sum(w_opt)     # normalisasi agar sum(w) = 1 tepat
    
    pareto_frontier <- rbind(
      pareto_frontier,
      data.frame(
        lambda = lam,
        Return = sum(w_opt * mu),                                      # mu_p = w^T mu
        Risiko = sqrt(as.numeric(t(w_opt) %*% Sigma %*% w_opt)),      # sigma_p
        Sharpe = hitung_sharpe(w_opt)
      )
    )
    
  }, error = function(e) NULL)
}


# ============================================================
# PORTOFOLIO OPTIMAL (Sharpe Ratio Tertinggi)
# ============================================================

idx_best <- which.max(pareto_frontier$Sharpe)  # indeks lambda optimal
lam_best <- pareto_frontier$lambda[idx_best]

cat("Lambda optimal :", round(lam_best, 4), "\n")

K_optimal <- (1 - lam_best) / lam_best
cat("K optimal      :", round(K_optimal, 4), "\n")

D_mat_best <- 2 * (1 - lam_best) * Sigma + diag(1e-8, n_saham)
d_vec_best <- lam_best * mu
A_mat_best <- cbind(rep(1, n_saham), diag(n_saham))
b_vec_best <- c(1, rep(0, n_saham))

sol_best <- solve.QP(
  Dmat = D_mat_best, dvec = d_vec_best,
  Amat = A_mat_best, bvec = b_vec_best,
  meq  = 1
)

W_optimal <- pmax(sol_best$solution, 0)
W_optimal <- W_optimal / sum(W_optimal)


# ============================================================
# KARAKTERISTIK PORTOFOLIO OPTIMAL
# ============================================================

Return_optimal <- sum(W_optimal * mu)                                    # mu_p = w^T mu

Risiko_optimal <- sqrt(
  as.numeric(t(W_optimal) %*% Sigma %*% W_optimal)                      # sigma_p = sqrt(w^T Sigma w)
)

Sharpe_optimal <- hitung_sharpe(W_optimal)                               # Sharpe = mu_p / sigma_p

cat("\n=== HASIL PORTOFOLIO OPTIMAL ===\n")
cat("Expected Return :", round(Return_optimal, 6), "\n")
cat("Risiko          :", round(Risiko_optimal, 6), "\n")
cat("Sharpe Ratio    :", round(Sharpe_optimal, 6), "\n")
cat("Lambda Optimal  :", round(lam_best,       6), "\n")

karakteristik_portofolio <- data.frame(
  Metrik = c(
    "Expected Return (per bulan)",
    "Risiko / Std Dev (per bulan)",
    "Sharpe Ratio",
    "Lambda Optimal"
  ),
  Nilai = c(
    round(Return_optimal, 6),
    round(Risiko_optimal, 6),
    round(Sharpe_optimal, 6),
    round(lam_best,       6)
  ),
  Persen = c(
    paste0(round(Return_optimal * 100, 4), "%"),
    paste0(round(Risiko_optimal * 100, 4), "%"),
    "-",
    "-"
  )
)


# ============================================================
# BOBOT PORTOFOLIO OPTIMAL
# ============================================================

bobot_df <- data.frame(
  Saham     = selected_final,
  Bobot_pct = round(W_optimal * 100, 4)
)

cat("\n=== BOBOT PORTOFOLIO OPTIMAL ===\n")
print(bobot_df)


# ============================================================
# 8. ESTIMASI VALUE AT RISK (VaR)
# ============================================================
# VaR_(α) = nilai kerugian maksimum pada tingkat kepercayaan α
# P(Loss > VaR) = 1 - α  →  untuk α=95%, peluang rugi > VaR = 5%
# W0 = 1 (nilai portofolio dinormalisasi), t = 1 bulan
#
# Tiga metode: Historical Simulation, Variance-Covariance, Monte Carlo
# ============================================================

cat("\n=== ESTIMASI VALUE AT RISK ===\n")
cat("Periode data            : Januari 2021 - Desember 2025\n")
cat("Jumlah data harga       : 60 bulan\n")
cat(sprintf("Jumlah observasi return : %d bulan\n", nrow(log_return_final)))
cat("Saham aktif portofolio  : 6 saham (ICBP bobot 0%)\n\n")

alpha_levels <- c(0.95)
n_obs        <- nrow(log_return_final)
n_sim        <- 10000
W0           <- 1
t            <- 1


# ============================================================
# RETURN PORTOFOLIO HISTORIS
# ============================================================
# Rumus: r_{p,t} = w^T r_t = Σ_i w_i * r_{i,t}
# Perkalian matriks: [59 × n] %*% [n × 1] = [59 × 1]
# ============================================================

port_ret_opt <- as.numeric(
  as.matrix(log_return_final) %*% W_optimal   # r_p = W^T r
)

mu_p_opt    <- Return_optimal    # mean return portofolio = w^T mu
sigma_p_opt <- Risiko_optimal    # std dev portofolio = sqrt(w^T Sigma w)

port_ret_df <- data.frame(
  No          = 1:n_obs,
  Periode     = as.character(index(log_return_final)),
  Return_Port = round(port_ret_opt, 6)
)

cat("--- Return Portofolio Historis (59 Observasi) ---\n")
print(port_ret_df)


# ============================================================
# 8A. HISTORICAL SIMULATION
# ============================================================
# Metode non-parametrik: tidak ada asumsi distribusi
# Rumus: VaR_HS(α) = -W0 * Q_{1-α}(r_p) * sqrt(t)
#   Q_{1-α} = quantile ke-(1-α) dari return historis
#   Untuk α=95%: ambil quantile ke-5% dari 59 return
#   Tanda minus: Q negatif (kerugian) → VaR menjadi positif
# Pelanggaran: r_{p,t} < -VaR (kerugian aktual > batas VaR)
# ============================================================

cat("\n--- VaR Historical Simulation ---\n")
cat("Metode : Distribusi empiris return historis (non-parametrik)\n")
cat(sprintf("Observasi digunakan : %d bulan\n", n_obs))

sorted_ret   <- sort(port_ret_opt)                                     # urut dari terkecil ke terbesar
quantile_95  <- quantile(port_ret_opt, probs = 0.05, names = FALSE)   # Q_{5%}

cat(sprintf("\nQuantile 5%% (cut-off VaR 95%%) : %.6f\n", quantile_95))


var_hist <- sapply(alpha_levels, function(a) {
  Pa <- quantile(port_ret_opt, probs = 1 - a, names = FALSE)
  -W0 * Pa * sqrt(t)    # VaR = -W0 * Q_{1-α} * sqrt(t)
})

names(var_hist) <- paste0("VaR_Hist_", alpha_levels * 100, "%")

cat(sprintf("\nVaR 95%% = -(%0.6f) = %.6f (%.4f%%)\n",
            quantile_95, var_hist[1], var_hist[1] * 100))


hist_detail_df <- data.frame(
  No              = 1:n_obs,
  Periode         = as.character(index(log_return_final)),
  Return_Port     = round(port_ret_opt, 6),
  Return_Urut     = round(sorted_ret,   6),
  Pelanggaran_95  = ifelse(port_ret_opt < -var_hist[1], "YA", "TIDAK")   # r_p < -VaR → pelanggaran
)

cat("\nDetail Historical Simulation:\n")
print(hist_detail_df)

hist_summary_df <- data.frame(
  Keterangan = c(
    "Jumlah observasi",
    "Rata-rata return portofolio",
    "Std dev return portofolio",
    "Quantile 5% (cut-off 95%)",
    "VaR 95%"
  ),
  Nilai = c(
    n_obs,
    round(mean(port_ret_opt), 6),
    round(sd(port_ret_opt),   6),
    round(quantile_95,        6),
    round(var_hist[1],        6)
  )
)


# ============================================================
# 8B. VARIANCE-COVARIANCE
# ============================================================
# Metode parametrik: mengasumsikan return ~ Normal(mu_p, sigma_p^2)
# Rumus: VaR_VC(α) = W0 * Z_α * sigma_p * sqrt(t)
#   Z_α = qnorm(α) = nilai kritis distribusi normal standar
#   Untuk α=95%: Z_95 = qnorm(0.95) ≈ 1.6449
#   sigma_p = sqrt(w^T Sigma w) = standar deviasi portofolio
# ============================================================

cat("\n--- VaR Variance-Covariance ---\n")
cat("Metode : Parametrik — mengasumsikan return berdistribusi normal\n")

z_95 <- qnorm(0.95)   # Z_{95%} ≈ 1.6449

cat(sprintf("  mu_p (rata-rata return portofolio) : %.6f\n", mu_p_opt))
cat(sprintf("  sigma_p (std dev portofolio)       : %.6f\n", sigma_p_opt))
cat(sprintf("  Z-score alpha = 95%%                : %.6f\n", z_95))

var_vc <- sapply(alpha_levels, function(a) {
  Za <- qnorm(a)
  W0 * Za * sigma_p_opt * sqrt(t)    # VaR = W0 * Z_α * sigma_p * sqrt(t)
})

names(var_vc) <- paste0("VaR_VC_", alpha_levels * 100, "%")

cat(sprintf("\nVaR 95%% = %.4f x %.6f = %.6f (%.4f%%)\n",
            z_95, sigma_p_opt, var_vc[1], var_vc[1] * 100))

vc_detail_df <- data.frame(
  Komponen = c(
    "mu_p (Expected Return Portofolio)",
    "sigma_p (Std Dev Portofolio)",
    "Z-score alpha 95%",
    "VaR 95% = Z_95 x sigma_p"
  ),
  Nilai = c(
    round(mu_p_opt,    6),
    round(sigma_p_opt, 6),
    round(z_95,        6),
    round(var_vc[1],   6)
  ),
  Persen = c(
    paste0(round(mu_p_opt    * 100, 4), "%"),
    "-",
    "-", 
    paste0(round(var_vc[1]   * 100, 4), "%")
  )
)

cat("\nDetail Variance-Covariance:\n")
print(vc_detail_df)


# ============================================================
# 8C. MONTE CARLO SIMULATION
# ============================================================
# Bangkitkan 10.000 skenario return dari distribusi multivariat normal:
#   r_sim ~ MVN(mu, Sigma)                  [mvrnorm: n × n_saham]
#   r_{p,sim} = W^T r_sim                   [return portofolio tiap skenario]
#   VaR_MC(α) = -W0 * Q_{1-α}(r_{p,sim}) * sqrt(t)
# set.seed(2024) → hasil reproducible (dapat diulang dengan hasil sama)
# ============================================================

cat("\n--- VaR Monte Carlo Simulation ---\n")
cat("Metode : Simulasi skenario return berdasarkan mu dan Sigma\n")
cat(sprintf("Jumlah simulasi : %d skenario\n", n_sim))
cat("Random seed     : 2024\n")
cat("Distribusi      : Multivariat Normal (mvrnorm)\n")

set.seed(2024)

sim_returns  <- mvrnorm(n_sim, mu = mu, Sigma = Sigma)           # r_sim ~ MVN(mu, Sigma) [10000 × n_saham]
sim_port_ret <- as.numeric(sim_returns %*% W_optimal)            # r_p,sim = W^T r_sim [10000 × 1]

quantile_mc_95 <- quantile(sim_port_ret, probs = 0.05, names = FALSE)   # Q_{5%} dari 10.000 simulasi

cat(sprintf("\nQuantile 5%% simulasi (cut-off VaR 95%%) : %.6f\n", quantile_mc_95))

var_mc <- sapply(alpha_levels, function(a) {
  Ra <- quantile(sim_port_ret, probs = 1 - a, names = FALSE)
  -W0 * Ra * sqrt(t)    # VaR = -W0 * Q_{1-α}(simulasi) * sqrt(t)
})

names(var_mc) <- paste0("VaR_MC_", alpha_levels * 100, "%")

cat(sprintf("\nVaR 95%% = -(%0.6f) = %.6f (%.4f%%)\n",
            quantile_mc_95, var_mc[1], var_mc[1] * 100))

mc_stats_df <- data.frame(
  Statistik = c(
    "Jumlah skenario simulasi",
    "Rata-rata return simulasi",
    "Std dev return simulasi",
    "Min return simulasi",
    "Max return simulasi",
    "Quantile 5% simulasi (cut-off 95%)",
    "VaR 95%"
  ),
  Nilai = c(
    n_sim,
    round(mean(sim_port_ret),  6),
    round(sd(sim_port_ret),    6),
    round(min(sim_port_ret),   6),
    round(max(sim_port_ret),   6),
    round(quantile_mc_95,      6),
    round(var_mc[1],           6)
  )
)

cat("\nStatistik Monte Carlo:\n")
print(mc_stats_df)

mc_sim_df <- data.frame(
  Simulasi_Ke = 1:n_sim,
  Return_Sim  = round(sim_port_ret, 6)
)


# ============================================================
# RINGKASAN VaR
# ============================================================

var_summary <- data.frame(
  Metode = c(
    "Historical Simulation",
    "Variance-Covariance",
    "Monte Carlo"
  ),
  VaR_95     = round(c(var_hist[1], var_vc[1], var_mc[1]), 6),
  VaR_95_pct = paste0(round(c(var_hist[1], var_vc[1], var_mc[1]) * 100, 4), "%")
)

cat("\n=== RINGKASAN VaR ===\n")
print(var_summary)


# ============================================================
# 9. BACKTESTING KUPIEC POF (Proportion of Failures)
# ============================================================
# Menguji validitas model VaR: apakah frekuensi pelanggaran
# aktual sesuai dengan yang diharapkan secara teoritis?
#
# Pelanggaran: r_{p,t} < -VaR (kerugian aktual > batas VaR)
#
# Rumus LR statistik Kupiec:
#   LR = -2 ln[ p^x (1-p)^{T-x} / ph^x (1-ph)^{T-x} ]
#   p  = 1 - α       (probabilitas teoritis = 0.05 untuk α=95%)
#   ph = x / T       (probabilitas empiris = jumlah pelanggaran / T)
#   x  = jumlah pelanggaran aktual
#   T  = jumlah observasi total
#   Kasus khusus x=0: LR = -2 * T * ln(1-p)
#
#   LR ~ Chi-Square(df=1) di bawah H0
#   H0: model valid → p-value > 0.05
#   Ekspektasi pelanggaran: E(x) = T × (1-α) = 59 × 0.05 = 2.95
# ============================================================

cat("\n=== BACKTESTING KUPIEC POF ===\n")

kupiec_pof <- function(violations, n_obs, alpha) {
  p  <- 1 - alpha      # probabilitas teoritis (= 0.05)
  x  <- violations     # jumlah pelanggaran aktual
  if (x == 0) {
    LR <- -2 * (n_obs * log(1 - p))              # kasus khusus: tidak ada pelanggaran
  } else {
    ph <- x / n_obs                               # ph = x/T (empiris)
    LR <- -2 * log(
      ((1 - p)^(n_obs - x) * p^x) /
        ((1 - ph)^(n_obs - x) * ph^x)            # LR = -2 ln(L0/L1)
    )
  }
  pv <- 1 - pchisq(LR, df = 1)                   # p-value dari Chi-Square(1)
  list(
    Violations = x,
    Expected   = round(n_obs * p, 2),             # E(x) = T * p
    LR_stat    = round(LR,        4),
    p_value    = round(pv,        4),
    Valid      = ifelse(pv > 0.05, "VALID", "TIDAK VALID")
  )
}

bt_list <- list()

for (a in alpha_levels) {
  tag       <- paste0(a * 100, "%")
  viol_hist <- sum(port_ret_opt < -var_hist[paste0("VaR_Hist_", tag)])  # hitung pelanggaran HS
  viol_vc   <- sum(port_ret_opt < -var_vc[paste0("VaR_VC_",   tag)])   # hitung pelanggaran VC
  viol_mc   <- sum(port_ret_opt < -var_mc[paste0("VaR_MC_",   tag)])   # hitung pelanggaran MC
  bt_list[[paste0("Historical_",  tag)]] <- kupiec_pof(viol_hist, n_obs, a)
  bt_list[[paste0("VarCov_",      tag)]] <- kupiec_pof(viol_vc,   n_obs, a)
  bt_list[[paste0("MonteCarlo_",  tag)]] <- kupiec_pof(viol_mc,   n_obs, a)
}

bt_df <- do.call(
  rbind,
  lapply(names(bt_list), function(nm) {
    r <- bt_list[[nm]]
    data.frame(
      Model      = nm,
      Violations = r$Violations,
      Expected   = r$Expected,
      LR_stat    = r$LR_stat,
      p_value    = r$p_value,
      Valid      = r$Valid,
      stringsAsFactors = FALSE
    )
  })
)

print(bt_df)


# ============================================================
# 10. VISUALISASI PARETO FRONTIER
# ============================================================
# Kurva efisien: sumbu X = risiko (sigma_p), sumbu Y = return (mu_p)
# Titik merah = portofolio optimal (Sharpe Ratio tertinggi)
# ============================================================

plot(
  pareto_frontier$Risiko,
  pareto_frontier$Return,
  type = "l", lwd = 2, col = "steelblue",
  xlab = "Risiko (Standar Deviasi)",
  ylab = "Expected Return",
  main = "Pareto Frontier MOO Portofolio Syariah JII"
)

points(Risiko_optimal, Return_optimal, col = "red", pch = 19, cex = 1.8)
text(Risiko_optimal, Return_optimal, labels = "Portofolio Optimal", pos = 4, col = "red")


# ============================================================
# 11. SIMPAN HASIL KE EXCEL
# ============================================================

data_harga <- data.frame(
  Tanggal = index(adj_close_monthly),
  round(coredata(adj_close_monthly), 2)
)

data_return <- data.frame(
  Tanggal = index(log_return),
  round(coredata(log_return), 6)
)

write.xlsx(
  list(
    # --- SELEKSI SAHAM ---
    "1_Data_Harga_Saham"          = data_harga,
    "2_Data_Return_Saham"         = data_return,
    "3_Statistik_Deskriptif"      = desc_stats,
    "4_Return_Positif"            = return_positif,
    "5_Jarque_Bera"               = jb_results,
    "6_Saham_Final_MOO"           = saham_final,
    "7_Ringkasan_Eliminasi"       = ringkasan_eliminasi,
    
    # --- MOO ---
    "8_Pareto_Frontier"           = round(pareto_frontier, 6),
    "9_Karakteristik_Portofolio"  = karakteristik_portofolio,
    "10_Bobot_Optimal"            = bobot_df,
    
    # --- VaR: DATA INPUT ---
    "11_Return_Portofolio"        = port_ret_df,
    
    # --- VaR: DETAIL PER METODE ---
    "12_Detail_Historical"        = hist_detail_df,
    "13_Ringkasan_Historical"     = hist_summary_df,
    "14_Detail_VarCov"            = vc_detail_df,
    "15_Statistik_MonteCarlo"     = mc_stats_df,
    "16_Simulasi_MonteCarlo"      = mc_sim_df,
    
    # --- VaR: HASIL AKHIR ---
    "17_Ringkasan_VaR"            = var_summary,
    
    # --- BACKTESTING ---
    "18_Backtesting_Kupiec"       = bt_df
  ),
  file = "C:/Users/Wilma/Desktop/HASIL_MOO_VaR_JII.xlsx"
)

cat("\nSemua hasil berhasil disimpan ke Excel.\n")
cat("Total sheet : 18 sheet\n")


# ============================================================
# 12. RINGKASAN AKHIR
# ============================================================

cat("\n========================================\n")
cat("RINGKASAN HASIL ANALISIS\n")
cat("========================================\n")

cat("\n[SELEKSI SAHAM]\n")
print(ringkasan_eliminasi)

cat("\n[PORTOFOLIO OPTIMAL]\n")
cat("Expected Return :", round(Return_optimal * 100, 4), "% per bulan\n")
cat("Risiko          :", round(Risiko_optimal * 100, 4), "% per bulan\n")
cat("Sharpe Ratio    :", round(Sharpe_optimal,       4), "\n")
cat("Lambda Optimal  :", round(lam_best,             4), "\n")

cat("\n[BOBOT PORTOFOLIO]\n")
print(bobot_df)

cat("\n[ESTIMASI VaR]\n")
print(var_summary)

cat("\n[BACKTESTING KUPIEC]\n")
print(bt_df[, c("Model", "Violations", "Expected", "p_value", "Valid")])

cat("\n========================================\n")
cat("ANALISIS SELESAI\n")
cat("========================================\n")
