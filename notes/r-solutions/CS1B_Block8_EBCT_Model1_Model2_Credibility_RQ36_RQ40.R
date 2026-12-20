# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 8: EBCT Model 1 & Model 2 Credibility Theory
# Questions: RQ36 – RQ40  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 8: EBCT MODEL 1 & MODEL 2 CREDIBILITY THEORY (RQ36-RQ40)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ36: EBCT Model 1 — Full Matrix Calculation (m_hat, s2_hat, v_hat, Z & Premiums)
# Ref: IFoA CS1B Sept 2019 / IAI CS1B May 2024 & May 2026 EBCT
# ------------------------------------------------------------------------------
cat("--- RQ36: EBCT Model 1 (4 Risks x 5 Years Balanced Matrix) ---\n")
X1 <- matrix(c(
  112, 128, 119, 134, 122,
  148, 162, 155, 171, 159,
   92, 104,  98, 108, 103,
  131, 140, 136, 145, 138
), nrow = 4, byrow = TRUE,
   dimnames = list(paste0("Risk_", 1:4), paste0("Yr_", 1:5)))

N <- nrow(X1); n <- ncol(X1)
xbar_i <- rowMeans(X1)
m_hat  <- mean(xbar_i)
s2_hat <- mean(apply(X1, 1, var))
v_hat  <- var(xbar_i) - s2_hat / n
Z1     <- n / (n + s2_hat / v_hat)
prem1  <- Z1 * xbar_i + (1 - Z1) * m_hat
cat(sprintf("m_hat = %.4f | s2_hat = %.4f | v_hat = %.4f | Z = %.4f\n",
            m_hat, s2_hat, v_hat, Z1))
print(round(data.frame(Risk_Mean = xbar_i, Cred_Premium = prem1,
                       Shrinkage = prem1 - xbar_i), 3))
cat("\n")

# ------------------------------------------------------------------------------
# RQ37: EBCT Model 1 — Negative v_hat Boundary Case (v_hat < 0 -> Set v_hat = 0, Z = 0)
# Ref: CS1B Chief Examiner EBCT Edge-Case Trap!
# ------------------------------------------------------------------------------
cat("--- RQ37: EBCT Model 1 Edge Case (Negative Estimated v_hat -> Z = 0!) ---\n")
X_noisy <- matrix(c(
   80, 145,  95, 130, 100,
  135,  85, 125,  90, 110,
   90, 130, 140,  85, 115
), nrow = 3, byrow = TRUE)
n37 <- ncol(X_noisy)
xb37 <- rowMeans(X_noisy)
m37  <- mean(xb37)
s2_37 <- mean(apply(X_noisy, 1, var))
v37_raw <- var(xb37) - s2_37 / n37
v37_adj <- max(0, v37_raw)
Z37     <- if (v37_adj == 0) 0 else n37 / (n37 + s2_37 / v37_adj)
cat(sprintf("m_hat = %.2f | s2_hat = %.2f | Raw v_hat = %.2f (< 0!)\n", m37, s2_37, v37_raw))
cat(sprintf("Truncated v_hat = %.2f -> Z = %.4f -> All risks receive collective mean %.2f!\n\n",
            v37_adj, Z37, m37))

# ------------------------------------------------------------------------------
# RQ38: EBCT Model 2 — Unequal Risk Volumes P_ij (Standardised Claims X_ij = Y_ij / P_ij)
# Ref: IAI CS1B Nov 2023 / Nov 2024 EBCT Model 2
# ------------------------------------------------------------------------------
cat("--- RQ38: EBCT Model 2 With Varying Risk Volumes P_ij ---\n")
# Aggregate claims Y (3 risks x 4 years) & Volumes P (number of policies)
Y <- matrix(c(
  38, 49, 44, 52,
  86, 98, 91, 103,
  23, 29, 25, 32
), nrow = 3, byrow = TRUE, dimnames = list(paste0("Insurer_", 1:3), paste0("Yr_", 1:4)))

P <- matrix(c(
  12, 15, 14, 16,
  20, 22, 21, 23,
  10, 12, 11, 13
), nrow = 3, byrow = TRUE)

N2 <- nrow(Y); n2 <- ncol(Y)
X_rate <- Y / P                            # Standardised claim per unit volume!
Pi     <- rowSums(P)                       # Total exposure per risk i
P_tot  <- sum(Pi)                          # Grand total exposure
Xbar_i <- rowSums(Y) / Pi                  # Volume-weighted risk mean!
Xbar   <- sum(Y) / P_tot                   # Grand volume-weighted mean (m_hat)
# P* formula from ActEd Ch. 15 / Orange Tables:
P_star <- (1 / (N2 * n2 - 1)) * sum(Pi * (1 - Pi / P_tot))
# Unbiased within-risk variance s2_hat:
s2_i   <- rowSums(P * (X_rate - Xbar_i)^2) / (n2 - 1)
s2_m2  <- mean(s2_i)
# Between-risk variance v_hat:
v_m2   <- (1 / P_star) * (sum(P * (X_rate - Xbar)^2) / (N2 * n2 - 1) - s2_m2)
Z_i    <- Pi / (Pi + s2_m2 / v_m2)         # Each risk has its OWN Z_i!
rate_next <- Z_i * Xbar_i + (1 - Z_i) * Xbar
P_next <- c(18, 25, 14)                    # Next-year volumes
agg_next <- P_next * rate_next
cat(sprintf("m_hat = %.4f | P* = %.4f | s2_hat = %.4f | v_hat = %.4f\n",
            Xbar, P_star, s2_m2, v_m2))
print(round(data.frame(Pi = Pi, Xbar_i = Xbar_i, Z_i = Z_i,
                       Rate_Next = rate_next, Agg_Next = agg_next), 4))
cat("\n")

# ------------------------------------------------------------------------------
# RQ39: EBCT Model 1 Sensitivity — Impact of Inflation Factor & Varying n
# Ref: IAI CS1B Jul 2022 / Dec 2022 EBCT Sensitivity
# ------------------------------------------------------------------------------
cat("--- RQ39: EBCT Model 1 Inflation Scaling Invariance & Horizon Sensitivity ---\n")
# Scaling all claims by constant inflation factor c = 1.15:
# s2 scales by c^2, v scales by c^2 -> ratio s2/v and Z are COMPLETELY INVARIANT!
X_inf <- 1.15 * X1
s2_inf <- mean(apply(X_inf, 1, var))
v_inf  <- var(rowMeans(X_inf)) - s2_inf / n
Z_inf  <- n / (n + s2_inf / v_inf)
# Sensitivity of Z to years of history n = 1, 3, 5, 10 (holding s2/v = 4.0)
k_ratio <- 4.0
n_grid  <- c(1, 3, 5, 10, 20)
Z_grid  <- n_grid / (n_grid + k_ratio)
cat(sprintf("Original Z = %.6f | Inflated (x1.15) Z = %.6f (Exact invariance!)\n", Z1, Z_inf))
cat("Z vs years n (for s^2/v = 4):\n")
for (i in seq_along(n_grid)) {
  cat(sprintf("  n = %2d -> Z = %.4f\n", n_grid[i], Z_grid[i]))
}
cat("\n")

# ------------------------------------------------------------------------------
# RQ40: Comparing Bayesian Gamma-Poisson Credibility vs Non-Parametric EBCT Model 1
# Ref: Synthesis of ActEd Ch. 14 & Ch. 15
# ------------------------------------------------------------------------------
cat("--- RQ40: Bayesian Poisson-Gamma Credibility vs EBCT Model 1 Comparison ---\n")
# Portfolio of 5 drivers over 4 years (claim counts)
C_mat <- matrix(c(
  0, 1, 0, 1,
  2, 3, 1, 2,
  1, 0, 1, 0,
  3, 2, 4, 3,
  1, 1, 0, 2
), nrow = 5, byrow = TRUE, dimnames = list(paste0("Driver_", 1:5), paste0("Yr_", 1:4)))
# (a) Non-parametric EBCT Model 1:
n40 <- ncol(C_mat); cb_i <- rowMeans(C_mat)
m40 <- mean(cb_i)
s2_40 <- mean(apply(C_mat, 1, var))
v40 <- var(cb_i) - s2_40 / n40
Z_ebct <- n40 / (n40 + s2_40 / v40)
est_ebct <- Z_ebct * cb_i + (1 - Z_ebct) * m40
# (b) Parametric Poisson-Gamma EBCT (uses E[Var(X|lam)] = E[lam] = m_hat!):
# Under Poisson, s^2 = m_hat, and v_pois = var(cb_i) - m_hat / n40
v_pois <- var(cb_i) - m40 / n40
Z_pois <- n40 / (n40 + m40 / v_pois)
est_pois <- Z_pois * cb_i + (1 - Z_pois) * m40
cat(sprintf("EBCT Model 1:      m=%.3f, s2=%.3f, v=%.3f -> Z=%.4f\n", m40, s2_40, v40, Z_ebct))
cat(sprintf("Poisson-Gamma:     m=%.3f, s2=m=%.3f, v=%.3f -> Z=%.4f\n", m40, m40, v_pois, Z_pois))
print(round(data.frame(Mean_i = cb_i, EBCT_M1 = est_ebct, Pois_Gamma = est_pois), 4))
