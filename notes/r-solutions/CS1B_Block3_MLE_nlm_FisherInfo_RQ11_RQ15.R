# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 3: Numerical MLE (nlm/optim), Fisher Info & CRLB
# Questions: RQ11 – RQ15  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 3: MLE (nlm / optim), FISHER INFORMATION & CRLB (RQ11-RQ15)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ11: Two-Parameter Gamma MLE via nlm(), Hessian SEs & 95% Asymptotic CI
# Ref: IFoA CS1B Apr 2019 / IAI CS1B May 2024
# ------------------------------------------------------------------------------
cat("--- RQ11: Gamma(shape, rate) MLE via nlm() + Observed Fisher Info ---\n")
set.seed(2027)
y_gam <- rgamma(150, shape = 4.5, rate = 0.009)
neg_ll_gam <- function(theta) {
  if (any(theta <= 0)) return(1e12)
  -sum(dgamma(y_gam, shape = theta[1], rate = theta[2], log = TRUE))
}
init_mom <- c(mean(y_gam)^2 / var(y_gam), mean(y_gam) / var(y_gam))
fit_gam  <- nlm(neg_ll_gam, p = init_mom, typsize = init_mom, hessian = TRUE)
cov_gam  <- solve(fit_gam$hessian)
se_gam   <- sqrt(diag(cov_gam))
ci_a     <- fit_gam$estimate[1] + c(-1, 1) * qnorm(0.975) * se_gam[1]
cat(sprintf("MoM Start:  alpha0 = %.4f, rate0 = %.6f (nlm code = %d)\n",
            init_mom[1], init_mom[2], fit_gam$code))
cat(sprintf("MLE alpha = %.4f (SE = %.4f) | 95%% CI = [%.4f, %.4f]\n",
            fit_gam$estimate[1], se_gam[1], ci_a[1], ci_a[2]))
cat(sprintf("MLE rate  = %.6f (SE = %.6f) | Max LogLik = %.3f\n\n",
            fit_gam$estimate[2], se_gam[2], -fit_gam$minimum))

# ------------------------------------------------------------------------------
# RQ12: Weibull(shape, scale) MLE via optim(), CRLB & Survival Probability MLE
# Ref: IFoA CS1B Sept 2025 Q4 (Weibull MLE & Asymptotic CI)
# ------------------------------------------------------------------------------
cat("--- RQ12: Weibull MLE via optim() & MLE Invariance for S(100) ---\n")
set.seed(92025)
y_weib <- rweibull(120, shape = 1.8, scale = 85)
neg_ll_weib <- function(par) {
  if (any(par <= 0)) return(1e12)
  -sum(dweibull(y_weib, shape = par[1], scale = par[2], log = TRUE))
}
fit_w <- optim(par = c(1.5, mean(y_weib)), fn = neg_ll_weib,
               method = "BFGS", hessian = TRUE)
se_w  <- sqrt(diag(solve(fit_w$hessian)))
# MLE invariance: S_hat(100) = P(X > 100) = exp(-(100/scale_hat)^shape_hat)
S100_mle <- pweibull(100, shape = fit_w$par[1], scale = fit_w$par[2], lower.tail = FALSE)
cat(sprintf("Weibull MLE: shape = %.4f (SE = %.4f) | scale = %.4f (SE = %.4f)\n",
            fit_w$par[1], se_w[1], fit_w$par[2], se_w[2]))
cat(sprintf("MLE Invariance: P_hat(X > 100) = %.4f (True = %.4f)\n\n",
            S100_mle, pweibull(100, 1.8, 85, lower.tail = FALSE)))

# ------------------------------------------------------------------------------
# RQ13: Shifted Pareto (Type I) MLE vs Method of Moments & Log-Transform Shortcut
# Ref: IAI CS1B Dec 2022 / ActEd Ch. 7
# ------------------------------------------------------------------------------
cat("--- RQ13: Pareto(alpha, x_m = 1000) Analytical MLE vs Numerical nlm() ---\n")
set.seed(303)
xm <- 1000; alpha_true <- 3.2; n_par <- 80
u_p <- runif(n_par)
x_par <- xm / (1 - u_p)^(1 / alpha_true)      # Inverse-transform Pareto Type I
# Analytical MLE: alpha_hat = n / sum(log(x / xm))
alpha_mle_exact <- n_par / sum(log(x_par / xm))
# CRLB / Fisher Info: I(alpha) = n / alpha^2 -> SE = alpha_hat / sqrt(n)
se_alpha_exact  <- alpha_mle_exact / sqrt(n_par)
# Numerical cross-check via nlm()
neg_ll_par <- function(a) {
  if (a <= 0) return(1e12)
  -sum(log(a) + a * log(xm) - (a + 1) * log(x_par))
}
fit_p <- nlm(neg_ll_par, p = 2.5, hessian = TRUE)
# MoM: E[X] = alpha * xm / (alpha - 1) -> alpha_mom = xbar / (xbar - xm)
alpha_mom <- mean(x_par) / (mean(x_par) - xm)
cat(sprintf("Analytical MLE = %.4f (SE = %.4f) | nlm() MLE = %.4f (SE = %.4f)\n",
            alpha_mle_exact, se_alpha_exact, fit_p$estimate, sqrt(1 / fit_p$hessian[1, 1])))
cat(sprintf("Method of Moments alpha_MoM = %.4f\n\n", alpha_mom))

# ------------------------------------------------------------------------------
# RQ14: Right-Censored Exponential MLE (Claims Capped at Policy Limit M = 500)
# Ref: CS1B Survival / Censored Likelihood Classic
# ------------------------------------------------------------------------------
cat("--- RQ14: Right-Censored Exponential MLE (Policy Cap M = 500) ---\n")
set.seed(500)
raw_clm <- rexp(100, rate = 0.004)             # True mean = 250, rate = 0.004
M_cap   <- 500
obs_clm <- pmin(raw_clm, M_cap)
uncens  <- as.integer(raw_clm < M_cap)         # 1 = exact, 0 = right-censored at 500
# Log-likelihood: sum_{uncens} (log(lam) - lam*x) + sum_{cens} (-lam*M)
# Analytical MLE: lam_hat = sum(uncens) / sum(obs_clm)
lam_exact <- sum(uncens) / sum(obs_clm)
neg_ll_cens <- function(lam) {
  if (lam <= 0) return(1e12)
  -(sum(uncens) * log(lam) - lam * sum(obs_clm))
}
fit_c <- nlm(neg_ll_cens, p = 0.005, hessian = TRUE)
se_c  <- sqrt(1 / fit_c$hessian[1, 1])
cat(sprintf("Uncensored = %d, Censored at 500 = %d | Total exposure = %.2f\n",
            sum(uncens), sum(1 - uncens), sum(obs_clm)))
cat(sprintf("Censored MLE rate = %.6f (SE = %.6f) | Implied mean = %.2f (True 250.0)\n",
            fit_c$estimate, se_c, 1 / fit_c$estimate))
cat(sprintf("Naive (ignoring censoring) 1/mean(obs) = %.6f (Upwardly biased!)\n\n",
            1 / mean(obs_clm)))

# ------------------------------------------------------------------------------
# RQ15: Bias, Variance & MSE Monte Carlo Audit: Uniform(0, theta) MLE vs Unbiased vs MoM
# Ref: IFoA CS1A/B Nov 2023 Q4 & ActEd Ch. 7
# ------------------------------------------------------------------------------
cat("--- RQ15: Monte Carlo Bias-Variance-MSE Trade-Off for Uniform(0, 10) ---\n")
set.seed(1515)
B_u <- 10000; n_u <- 10; th_true <- 10
U_mat <- matrix(runif(B_u * n_u, 0, th_true), nrow = B_u, ncol = n_u)
th_mle <- apply(U_mat, 1, max)                 # X_(n)   : biased, small var
th_unb <- ((n_u + 1) / n_u) * th_mle           # UMVUE   : unbiased
th_mom <- 2 * rowMeans(U_mat)                  # 2*Xbar  : unbiased, huge var
report_est <- function(name, est) {
  bias <- mean(est) - th_true
  v    <- var(est)
  mse  <- mean((est - th_true)^2)
  cat(sprintf("%-14s: Mean=%.4f | Bias=%+.4f | Var=%.4f | MSE=%.4f\n",
              name, mean(est), bias, v, mse))
}
report_est("MLE X_(n)",      th_mle)
report_est("Unbiased UMVUE", th_unb)
report_est("MoM 2*Xbar",     th_mom)
