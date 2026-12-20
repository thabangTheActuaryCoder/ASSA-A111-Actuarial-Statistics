# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 2: Joint Distributions, Simulation & CLT
# Questions: RQ06 – RQ10  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 2: JOINT DISTRIBUTIONS, SIMULATION & CLT (RQ06-RQ10)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ06: Bivariate Normal Simulation via Cholesky / Conditional Decomposition
# Ref: IAI CS1B Joint Distributions / ActEd Ch. 3
# ------------------------------------------------------------------------------
cat("--- RQ06: Correlated Bivariate Normal Claim Simulation (rho = 0.70) ---\n")
set.seed(2027)
N <- 10000
mu_x <- 100; sd_x <- 20; mu_y <- 250; sd_y <- 50; rho <- 0.70
z1 <- rnorm(N)
z2 <- rnorm(N)
X <- mu_x + sd_x * z1
Y <- mu_y + sd_y * (rho * z1 + sqrt(1 - rho^2) * z2)
S_lin <- 2 * X - 0.5 * Y
true_var_lin <- 4 * sd_x^2 + 0.25 * sd_y^2 - 2 * 2 * 0.5 * rho * sd_x * sd_y
cat(sprintf("Simulated: Mean(X)=%.2f, Mean(Y)=%.2f, cor(X,Y)=%.4f (True 0.7000)\n",
            mean(X), mean(Y), cor(X, Y)))
cat(sprintf("Z = 2X - 0.5Y: Sim Mean=%.2f (True %.2f) | Sim Var=%.2f (True %.2f)\n\n",
            mean(S_lin), 2*mu_x - 0.5*mu_y, var(S_lin), true_var_lin))

# ------------------------------------------------------------------------------
# RQ07: Compound Poisson Aggregate Claims Simulation & Eve's Law Verification
# Ref: IAI CS1B Nov 2023 / ActEd Ch. 4
# ------------------------------------------------------------------------------
cat("--- RQ07: Compound Poisson Aggregate Claims S = sum_{i=1}^N X_i ---\n")
set.seed(111)
M <- 10000
lam <- 4; shape_g <- 3; rate_g <- 0.01  # X ~ Gamma(3, 0.01): E[X]=300, Var(X)=30000
N_claims <- rpois(M, lambda = lam)
S_agg <- sapply(N_claims, function(n) if (n == 0) 0 else sum(rgamma(n, shape = shape_g, rate = rate_g)))
exact_ES   <- lam * (shape_g / rate_g)
exact_VarS <- lam * (shape_g / rate_g^2 + (shape_g / rate_g)^2) # lambda * E[X^2]
cat(sprintf("Simulated E[S]   = %.2f (Exact Eve's Law = %.2f)\n", mean(S_agg), exact_ES))
cat(sprintf("Simulated Var(S) = %.2f (Exact Eve's Law = %.2f)\n", var(S_agg), exact_VarS))
cat(sprintf("Simulated P(S > 2000) = %.4f | 95th Percentile VaR = %.2f\n\n",
            mean(S_agg > 2000), quantile(S_agg, 0.95)))

# ------------------------------------------------------------------------------
# RQ08: Hierarchical Poisson-Gamma Mixture (Tower Property & Eve's Law)
# Ref: IFoA CS1A/B Sept 2025 Q1 & ActEd Ch. 4
# ------------------------------------------------------------------------------
cat("--- RQ08: Hierarchical Model (Lambda ~ Gamma(5, 2), X|Lambda ~ Poi(Lambda)) ---\n")
set.seed(404)
M_h <- 20000
lam_draw <- rgamma(M_h, shape = 5, rate = 2)      # E[L]=2.5, Var(L)=1.25
x_draw   <- rpois(M_h, lambda = lam_draw)
# Theoretical marginal: NegBin(size = 5, prob = 2/(2+1) = 2/3)
# E[X] = E[L] = 2.5; Var(X) = E[L] + Var(L) = 2.5 + 1.25 = 3.75
cat(sprintf("Simulated E[X] = %.4f (Exact Tower = 2.5000) | Sim Var(X) = %.4f (Exact Eve = 3.7500)\n",
            mean(x_draw), var(x_draw)))
cat(sprintf("Sim P(X = 0)   = %.4f (Exact NegBin(5, 2/3) = %.4f)\n\n",
            mean(x_draw == 0), dnbinom(0, size = 5, prob = 2/3)))

# ------------------------------------------------------------------------------
# RQ09: CLT Continuity Correction vs Exact Binomial / Poisson Tail Probabilities
# Ref: IAI CS1A/B May 2025 Q4 & ActEd Ch. 5
# ------------------------------------------------------------------------------
cat("--- RQ09: CLT Continuity Correction vs Exact Binomial & Poisson Sums ---\n")
# Binomial(n = 100, p = 0.25): P(20 <= X <= 30)
exact_bin <- pbinom(30, 100, 0.25) - pbinom(19, 100, 0.25)
mu_b <- 25; sd_b <- sqrt(100 * 0.25 * 0.75)
clt_no_cc <- pnorm(30, mu_b, sd_b) - pnorm(20, mu_b, sd_b)
clt_cc    <- pnorm(30.5, mu_b, sd_b) - pnorm(19.5, mu_b, sd_b)
# Sum of 50 i.i.d. Exp(rate = 0.1): Exact Gamma(50, 0.1) vs CLT for P(S > 600)
exact_gam <- pgamma(600, shape = 50, rate = 0.1, lower.tail = FALSE)
clt_gam   <- pnorm(600, mean = 500, sd = sqrt(50) * 10, lower.tail = FALSE)
cat(sprintf("Bin(100,0.25) P(20<=X<=30): Exact=%.5f | CLT(no CC)=%.5f | CLT(with CC)=%.5f\n",
            exact_bin, clt_no_cc, clt_cc))
cat(sprintf("Sum 50 Exp(0.1) P(S > 600): Exact Gamma=%.5f | CLT Normal=%.5f\n\n",
            exact_gam, clt_gam))

# ------------------------------------------------------------------------------
# RQ10: Sampling Distributions (Chi-Square, Student-t & F Reciprocal Property)
# Ref: IFoA CS1A/B Sampling Distributions / ActEd Ch. 6
# ------------------------------------------------------------------------------
cat("--- RQ10: Monte Carlo Verification of Chi-Sq, t & F Sampling Laws ---\n")
set.seed(2027)
B <- 10000; n_s <- 12; mu0 <- 50; sig0 <- 8
mat_s <- matrix(rnorm(B * n_s, mean = mu0, sd = sig0), nrow = B, ncol = n_s)
xbar_s <- rowMeans(mat_s)
s2_s   <- apply(mat_s, 1, var)
chi_stat <- (n_s - 1) * s2_s / sig0^2          # Exact ~ ChiSq(11)
t_stat   <- (xbar_s - mu0) / (sqrt(s2_s / n_s))# Exact ~ t(11)
# F reciprocal check: F_{0.05; 10, 15} == 1 / F_{0.95; 15, 10}
f_lower <- qf(0.05, df1 = 10, df2 = 15)
f_recip <- 1 / qf(0.95, df1 = 15, df2 = 10)
cat(sprintf("(n-1)S^2/sigma^2: Sim Mean=%.3f (True 11.0) | Sim 95th=%.3f (Exact qchisq=%.3f)\n",
            mean(chi_stat), quantile(chi_stat, 0.95), qchisq(0.95, 11)))
cat(sprintf("t-stat (df=11):   Sim P(|T|>t_0.975)=%.4f (True 0.0500)\n",
            mean(abs(t_stat) > qt(0.975, 11))))
cat(sprintf("F-Reciprocal Check: qf(0.05,10,15)=%.6f == 1/qf(0.95,15,10)=%.6f\n",
            f_lower, f_recip))
