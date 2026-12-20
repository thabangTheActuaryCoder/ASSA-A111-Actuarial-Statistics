# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 7: Bayesian Conjugate Inference & Loss Functions
# Questions: RQ31 – RQ35  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 7: BAYESIAN CONJUGATE INFERENCE & LOSS FUNCTIONS (RQ31-RQ35)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ31: Gamma-Poisson Conjugate Update, 3 Loss Functions & 95% Credible Interval
# Ref: IFoA CS1B Apr 2019 / IAI CS1B May 2023 Bayesian
# ------------------------------------------------------------------------------
cat("--- RQ31: Gamma-Poisson Posterior, 3 Loss Estimates & Credibility Form ---\n")
# Prior: lambda ~ Gamma(alpha0 = 6, beta0 = 3) [Prior mean = 2.0]
# Data: 5 years of claim counts x = c(3, 5, 2, 4, 6) -> sum = 20, n = 5
alpha0 <- 6; beta0 <- 3
x31 <- c(3, 5, 2, 4, 6)
alpha1 <- alpha0 + sum(x31)               # 26
beta1  <- beta0  + length(x31)            # 8
est_quad <- alpha1 / beta1                # Posterior Mean   (Quadratic loss)
est_abs  <- qgamma(0.50, alpha1, beta1)   # Posterior Median (Absolute loss)
est_01   <- (alpha1 - 1) / beta1          # Posterior Mode   (0-1 / All-or-nothing loss)
ci_cred  <- qgamma(c(0.025, 0.975), alpha1, beta1)
Z_bayes  <- length(x31) / (length(x31) + beta0)
cat(sprintf("Posterior: Gamma(alpha1 = %d, beta1 = %d)\n", alpha1, beta1))
cat(sprintf("Quadratic (Mean)=%.4f | Absolute (Median)=%.4f | 0-1 (Mode)=%.4f\n",
            est_quad, est_abs, est_01))
cat(sprintf("95%% Equal-Tailed Credible Interval = [%.4f, %.4f]\n", ci_cred[1], ci_cred[2]))
cat(sprintf("Credibility check: Z=%.4f -> Z*xbar + (1-Z)*mu0 = %.4f\n\n",
            Z_bayes, Z_bayes * mean(x31) + (1 - Z_bayes) * (alpha0 / beta0)))

# ------------------------------------------------------------------------------
# RQ32: Beta-Binomial Conjugate Updating & Bayesian Hypothesis Probability P(p > 0.15)
# Ref: IAI CS1B Feb 2025 / ActEd Ch. 13
# ------------------------------------------------------------------------------
cat("--- RQ32: Beta-Binomial Posterior, Loss Estimates & Tail Probability ---\n")
# Prior: p ~ Beta(a0 = 4, b0 = 36) [Prior mean = 0.10]
# Data: k = 18 claims out of n = 100 policies
a0 <- 4; b0 <- 36; k32 <- 18; n32 <- 100
a1 <- a0 + k32; b1 <- b0 + n32 - k32      # Beta(22, 118)
post_mean <- a1 / (a1 + b1)
post_med  <- qbeta(0.50, a1, b1)
post_mode <- (a1 - 1) / (a1 + b1 - 2)
prob_gt15 <- pbeta(0.15, a1, b1, lower.tail = FALSE)
ci_p32    <- qbeta(c(0.025, 0.975), a1, b1)
cat(sprintf("Posterior: Beta(%d, %d) | Mean=%.4f | Median=%.4f | Mode=%.4f\n",
            a1, b1, post_mean, post_med, post_mode))
cat(sprintf("P(p > 0.15 | data) = %.4f | 95%% Credible Interval = [%.4f, %.4f]\n\n",
            prob_gt15, ci_p32[1], ci_p32[2]))

# ------------------------------------------------------------------------------
# RQ33: Normal-Normal Conjugate Updating (Precision Addition & Shrinkage Weight Z)
# Ref: IAI CS1B Nov 2025 / ActEd Ch. 13 & 14
# ------------------------------------------------------------------------------
cat("--- RQ33: Normal-Normal Conjugate Posterior & Credibility Weight Z ---\n")
# Prior: mu ~ N(mu0 = 500, tau0^2 = 40^2); Likelihood: X_i | mu ~ N(mu, sigma^2 = 120^2)
mu0 <- 500; sd0 <- 40; sig <- 120
x33 <- c(540, 610, 495, 580, 625, 530, 590, 560, 605, 545) # n = 10
n33 <- length(x33); xbar33 <- mean(x33)
prec0 <- 1 / sd0^2; prec_data <- n33 / sig^2
prec1 <- prec0 + prec_data
sd1   <- sqrt(1 / prec1)
Z33   <- prec_data / prec1
mu1   <- Z33 * xbar33 + (1 - Z33) * mu0
ci33  <- qnorm(c(0.025, 0.975), mean = mu1, sd = sd1)
cat(sprintf("n=%d, xbar=%.2f | Prior prec=%.6f, Data prec=%.6f | Z = %.4f\n",
            n33, xbar33, prec0, prec_data, Z33))
cat(sprintf("Posterior: N(mu1=%.2f, sd1=%.2f) | 95%% Credible CI = [%.2f, %.2f]\n\n",
            mu1, sd1, ci33[1], ci33[2]))

# ------------------------------------------------------------------------------
# RQ34: Beta-Geometric (Type 1 vs Type 2 Trap!) & Posterior Predictive Simulation
# Ref: IFoA CS1A Apr 2025 Q2 translated to CS1B R
# ------------------------------------------------------------------------------
cat("--- RQ34: Beta-Geometric (Type 1 Support x >= 1) & Predictive Check ---\n")
# Prior: p ~ Beta(5, 7); Data: n = 20 observations from Geom Type 1 with sum(x) = 520
a0_g <- 5; b0_g <- 7; n_g <- 20; sum_x <- 520
# Type 1 likelihood: p^n * (1-p)^(sum(x) - n) -> Beta(a0 + n, b0 + sum_x - n)
a1_g <- a0_g + n_g                        # 25
b1_g <- b0_g + (sum_x - n_g)              # 507 (NOT 527!)
# Monte Carlo posterior predictive distribution of next X_new (Type 1 = failures + 1)
set.seed(3434)
p_sim <- rbeta(20000, a1_g, b1_g)
x_new <- rgeom(20000, prob = p_sim) + 1   # Add +1 to convert R's Type 2 to Type 1!
cat(sprintf("Posterior: Beta(%d, %d) | Posterior E[p] = %.5f | SD[p] = %.5f\n",
            a1_g, b1_g, a1_g/(a1_g+b1_g), sqrt(a1_g*b1_g/((a1_g+b1_g)^2*(a1_g+b1_g+1)))))
cat(sprintf("Posterior Predictive (Type 1): Sim E[X_new] = %.2f | Exact (a1+b1-1)/(a1-1) = %.2f\n\n",
            mean(x_new), (a1_g + b1_g - 1) / (a1_g - 1)))

# ------------------------------------------------------------------------------
# RQ35: Non-Conjugate Bayesian Posterior via Numerical Grid Integration (integrate())
# Ref: CS1B Advanced Bayesian Numerical Integration
# ------------------------------------------------------------------------------
cat("--- RQ35: Non-Conjugate Posterior Normalisation via integrate() ---\n")
# Prior: theta ~ Truncated Normal(mean=2, sd=1) on theta > 0
# Data: n = 5 i.i.d. Exp(theta) with sum(x) = 3.2
n35 <- 5; sum_x35 <- 3.2
unnorm_post <- function(th) {
  dnorm(th, mean = 2, sd = 1) * (th^n35) * exp(-th * sum_x35)
}
C_norm <- integrate(unnorm_post, lower = 0, upper = Inf)$value
post_pdf <- function(th) unnorm_post(th) / C_norm
E_th     <- integrate(function(th) th * post_pdf(th), 0, Inf)$value
E_th2    <- integrate(function(th) th^2 * post_pdf(th), 0, Inf)$value
SD_th    <- sqrt(E_th2 - E_th^2)
mode_th  <- optimize(post_pdf, interval = c(0.01, 10), maximum = TRUE)$maximum
cat(sprintf("Normalising constant C = %.6e\n", C_norm))
cat(sprintf("Posterior Mean = %.4f | Posterior SD = %.4f | Posterior Mode = %.4f\n",
            E_th, SD_th, mode_th))
