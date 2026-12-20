# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 1: EDA, Plots, Correlations, PCA & Distributions
# Questions: RQ01 – RQ05  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 1: EDA, PLOTS, CORRELATIONS, PCA & DISTRIBUTIONS (RQ01-RQ05)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ01: Corrupted Frequency Table, Weighted Mean, Sample SD & Skewness
# Ref: IFoA CS1A/B Apr 2025 Q1 & ActEd Ch. 10
# ------------------------------------------------------------------------------
cat("--- RQ01: Grouped Frequency Table, Mean, Median, SD & Skewness ---\n")
cars <- 0:4
freq <- c(6, 13, 11, 6, 3)            # Verified missing frequency x = 3
x_raw <- rep(cars, times = freq)
n1 <- length(x_raw)
mean1 <- mean(x_raw)
med1  <- median(x_raw)
sd1   <- sd(x_raw)
# Sample skewness (moment definition: m3 / s^3)
skew1 <- mean((x_raw - mean1)^3) / (mean((x_raw - mean1)^2)^(3/2))
q1_iqr <- IQR(x_raw)
cat(sprintf("n = %d | Mean = %.4f | Median = %.1f | SD = %.4f | IQR = %.2f | Skewness = %.4f\n\n",
            n1, mean1, med1, sd1, q1_iqr, skew1))

# ------------------------------------------------------------------------------
# RQ02: Pearson, Spearman & Kendall Correlation Tests on Claim Size vs Age
# Ref: IAI CS1B May 2023 Q1 / IFoA CS1B EDA
# ------------------------------------------------------------------------------
cat("--- RQ02: Pearson, Spearman & Kendall Correlation Tests ---\n")
set.seed(1111)
driver_age <- c(20, 22, 24, 26, 28, 30, 33, 36, 40, 44, 48, 52, 56, 60, 65)
claim_sev  <- c(48500, 41200, 39800, 32100, 29400, 26800, 25100, 22900,
                19800, 18500, 17900, 16200, 15800, 14900, 15400)
ct_p <- cor.test(driver_age, claim_sev, method = "pearson")
ct_s <- cor.test(driver_age, claim_sev, method = "spearman", exact = FALSE)
ct_k <- cor.test(driver_age, claim_sev, method = "kendall",  exact = FALSE)
cat(sprintf("Pearson  r   = %.4f (t = %.4f, p = %.6f)\n", ct_p$estimate, ct_p$statistic, ct_p$p.value))
cat(sprintf("Spearman rho = %.4f (p = %.6f)\n", ct_s$estimate, ct_s$p.value))
cat(sprintf("Kendall  tau = %.4f (p = %.6f)\n\n", ct_k$estimate, ct_k$p.value))

# ------------------------------------------------------------------------------
# RQ03: Principal Component Analysis (prcomp with scale. = TRUE)
# Ref: ASSA A111 1.2 / ActEd Ch. 10 PCA
# ------------------------------------------------------------------------------
cat("--- RQ03: Principal Component Analysis (prcomp, scale. = TRUE) ---\n")
set.seed(2027)
n_pca <- 60
z1 <- rnorm(n_pca)
z2 <- rnorm(n_pca)
df_pca <- data.frame(
  Age        = round(40 + 10 * z1 + rnorm(n_pca, 0, 2), 1),
  Income_k   = round(500 + 180 * z1 + 40 * z2 + rnorm(n_pca, 0, 20), 1),
  SumIns_k   = round(2000 + 700 * z1 + 150 * z2 + rnorm(n_pca, 0, 80), 1),
  PriorClaim = round(pmax(0, 2 - 0.5 * z1 + 0.9 * z2 + rnorm(n_pca, 0, 0.3)), 2)
)
pca_fit <- prcomp(df_pca, center = TRUE, scale. = TRUE)
prop_var <- (pca_fit$sdev^2) / sum(pca_fit$sdev^2)
cum_var  <- cumsum(prop_var)
cat("PC Standard Deviations:", round(pca_fit$sdev, 4), "\n")
cat("Proportion of Variance:", round(prop_var, 4), "\n")
cat("Cumulative Variance:   ", round(cum_var, 4), "\n")
cat("PC1 Loadings:          ", round(pca_fit$rotation[, 1], 4), "\n\n")

# ------------------------------------------------------------------------------
# RQ04: Gamma vs Exponential & Negative Binomial Type-2 Parameterisation Trap
# Ref: IFoA CS1B Sept 2025 Q1 & R Summary Sheets
# ------------------------------------------------------------------------------
cat("--- RQ04: Gamma, Exponential & Negative Binomial Parameterisation Checks ---\n")
# Gamma(shape = 6, rate = 0.5): E[X] = 12, Var(X) = 24
p_gam_gt15 <- pgamma(15, shape = 6, rate = 0.5, lower.tail = FALSE)
q_gam_95   <- qgamma(0.95, shape = 6, rate = 0.5)
# Negative Binomial: size = 4 successes, prob = 0.30
# R counts FAILURES k before 4th success -> P(total trials <= 10) = P(failures <= 6)
p_nb_exact_6fail <- dnbinom(6, size = 4, prob = 0.30)
p_nb_le10_trials <- pnbinom(6, size = 4, prob = 0.30)
cat(sprintf("Gamma(6, rate=0.5): P(X > 15) = %.6f | 95th percentile = %.4f\n",
            p_gam_gt15, q_gam_95))
cat(sprintf("NegBin(size=4, p=0.3): P(6 failures / 10 trials) = %.6f | P(trials <= 10) = %.6f\n\n",
            p_nb_exact_6fail, p_nb_le10_trials))

# ------------------------------------------------------------------------------
# RQ05: Inverse-Transform Simulation of Poisson(5) & Exponential(0.2)
# Ref: IFoA CS1B Sept 2025 Q1(ii) & Sep 2019 CS1B Q3
# ------------------------------------------------------------------------------
cat("--- RQ05: Inverse-Transform Simulation (Poisson(5) & Exponential(0.2)) ---\n")
set.seed(1234)
N_sim <- 1000
# Part (a): Exact CS1B Sept 2025 Q1 inverse-transform Poisson loop
u_pois <- runif(N_sim, 0, 1)
x_pois <- numeric(N_sim)
for (j in seq_len(N_sim)) {
  k <- 1
  while (ppois(k - 1, lambda = 5) < u_pois[j]) {
    k <- k + 1
  }
  x_pois[j] <- k - 1                  # CRITICAL: store k - 1 (handles X = 0!)
}
# Part (b): Inverse-transform Exponential(rate = 0.2): X = -log(1 - U) / rate
set.seed(1234)
u_exp <- runif(N_sim, 0, 1)
x_exp <- -log(1 - u_exp) / 0.2
cat(sprintf("Poisson(5) Sim (N=1000): Mean = %.4f (True 5.0) | Var = %.4f (True 5.0) | P(X=0) = %.4f (True %.4f)\n",
            mean(x_pois), var(x_pois), mean(x_pois == 0), dpois(0, 5)))
cat(sprintf("Exp(0.2)   Sim (N=1000): Mean = %.4f (True 5.0) | Var = %.4f (True 25.0) | Median = %.4f (True %.4f)\n",
            mean(x_exp), var(x_exp), median(x_exp), log(2) / 0.2))
