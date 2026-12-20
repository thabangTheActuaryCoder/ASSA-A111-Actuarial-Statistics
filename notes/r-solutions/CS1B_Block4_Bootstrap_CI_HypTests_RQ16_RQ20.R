# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 4: Bootstrap, CIs, Hypothesis Tests & GoF
# Questions: RQ16 – RQ20  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 4: BOOTSTRAP, CIs, HYPOTHESIS TESTS & GoF (RQ16-RQ20)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ16: Non-Parametric vs Parametric Gamma Bootstrap 95% CI for Skewed Claims
# Ref: IAI CS1B May 2026 / IFoA CS1B Bootstrap
# ------------------------------------------------------------------------------
cat("--- RQ16: Non-Parametric vs Parametric Bootstrap 95% CI (B = 5000) ---\n")
set.seed(2027)
clm_b <- rgamma(45, shape = 2.5, rate = 0.005)  # True mean = 500
B_boot <- 5000
# (i) Non-parametric bootstrap
set.seed(2027)
np_means <- replicate(B_boot, mean(sample(clm_b, length(clm_b), replace = TRUE)))
ci_np <- quantile(np_means, probs = c(0.025, 0.975))
# (ii) Parametric Gamma bootstrap using MoM / MLE estimates
a_hat <- mean(clm_b)^2 / var(clm_b); l_hat <- mean(clm_b) / var(clm_b)
set.seed(2027)
p_means <- replicate(B_boot, mean(rgamma(length(clm_b), shape = a_hat, rate = l_hat)))
ci_p <- quantile(p_means, probs = c(0.025, 0.975))
# (iii) Classical t-CI for comparison
ci_t <- t.test(clm_b)$conf.int
cat(sprintf("Sample mean = %.2f | Bootstrap SE(NP) = %.2f\n", mean(clm_b), sd(np_means)))
cat(sprintf("Non-Parametric Bootstrap 95%% CI = [%.2f, %.2f]\n", ci_np[1], ci_np[2]))
cat(sprintf("Parametric Gamma Boot    95%% CI = [%.2f, %.2f]\n", ci_p[1],  ci_p[2]))
cat(sprintf("Classical Student-t      95%% CI = [%.2f, %.2f]\n\n", ci_t[1], ci_t[2]))

# ------------------------------------------------------------------------------
# RQ17: One-Sample & Paired vs Two-Sample Pooled/Welch t-Tests
# Ref: IFoA CS1B Apr 2019 Q4 & Sept 2025 Q3
# ------------------------------------------------------------------------------
cat("--- RQ17: One-Sample, Paired & Pooled vs Welch Two-Sample t-Tests ---\n")
# (a) One-sample one-sided test: H0: mu <= 15000 vs H1: mu > 15000
sett <- c(16200, 14800, 17100, 15900, 16500, 14900, 18200, 15400, 16900, 15800, 17400, 16100)
tt_one <- t.test(sett, mu = 15000, alternative = "greater")
# (b) Paired before/after underwriting audit (same 10 branches)
before <- c(82, 75, 91, 68, 79, 88, 73, 85, 77, 84)
after  <- c(76, 71, 84, 66, 75, 81, 70, 80, 74, 78)
tt_pair  <- t.test(before, after, paired = TRUE)
tt_pool  <- t.test(before, after, var.equal = TRUE)   # WRONG for paired data!
tt_welch <- t.test(before, after, var.equal = FALSE)  # R default
cat(sprintf("One-sample t (mu>15000): t = %.4f, df = %d, p = %.5f\n",
            tt_one$statistic, tt_one$parameter, tt_one$p.value))
cat(sprintf("Paired t (CORRECT):      t = %.4f, df = %d, p = %.6f | Mean diff = %.2f\n",
            tt_pair$statistic, tt_pair$parameter, tt_pair$p.value, tt_pair$estimate))
cat(sprintf("Pooled 2-sample (WRONG): t = %.4f, df = %d, p = %.5f\n",
            tt_pool$statistic, tt_pool$parameter, tt_pool$p.value))
cat(sprintf("Welch  2-sample (WRONG): t = %.4f, df = %.2f, p = %.5f\n\n",
            tt_welch$statistic, tt_welch$parameter, tt_welch$p.value))

# ------------------------------------------------------------------------------
# RQ18: Variance Ratio F-Test (var.test) & Two-Proportion Test (correct = FALSE)
# Ref: IFoA CS1A/B Sept 2025 Q4 & ActEd Ch. 9
# ------------------------------------------------------------------------------
cat("--- RQ18: Variance Ratio F-Test & Two-Proportion Test (No Yates) ---\n")
set.seed(1818)
port_A <- rnorm(20, mean = 8.0, sd = 3.2)
port_B <- rnorm(25, mean = 7.5, sd = 1.9)
vt <- var.test(port_A, port_B)
# Two-proportion test: 48/200 claims in Urban vs 27/180 in Rural
pt_no_yates <- prop.test(c(48, 27), c(200, 180), correct = FALSE)
pt_yates    <- prop.test(c(48, 27), c(200, 180), correct = TRUE)
cat(sprintf("F-test: F = %.4f (df1=%d, df2=%d), p = %.5f | 95%% CI = [%.3f, %.3f]\n",
            vt$statistic, vt$parameter[1], vt$parameter[2], vt$p.value, vt$conf.int[1], vt$conf.int[2]))
cat(sprintf("Prop test (correct=FALSE): X2 = %.4f, p = %.5f | p1=%.3f, p2=%.3f\n",
            pt_no_yates$statistic, pt_no_yates$p.value, pt_no_yates$estimate[1], pt_no_yates$estimate[2]))
cat(sprintf("Prop test (correct=TRUE):  X2 = %.4f, p = %.5f (Yates shifts X2 down!)\n\n",
            pt_yates$statistic, pt_yates$p.value))

# ------------------------------------------------------------------------------
# RQ19: Chi-Square Goodness-of-Fit (Pooling E_i < 5 & Subtracting m = 1)
# Ref: IAI CS1B Chi-Square GoF & ActEd Ch. 9
# ------------------------------------------------------------------------------
cat("--- RQ19: Poisson Chi-Square Goodness-of-Fit With Tail Pooling ---\n")
k_vals <- 0:5
obs    <- c(45, 68, 49, 24, 10, 4)    # Total N = 200 policies
N_tot  <- sum(obs)
lam_h  <- sum(k_vals * obs) / N_tot   # m = 1 estimated parameter
probs  <- c(dpois(0:4, lam_h), 1 - ppois(4, lam_h))
exp_ct <- N_tot * probs               # Check E_i >= 5!
# Pool tail bin 5 (E_5 < 5) with bin 4 -> 5 pooled bins (0, 1, 2, 3, >=4)
obs_p  <- c(obs[1:4], sum(obs[5:6]))
exp_p  <- c(exp_ct[1:4], sum(exp_ct[5:6]))
X2_gof <- sum((obs_p - exp_p)^2 / exp_p)
df_gof <- length(obs_p) - 1 - 1       # k_pooled - 1 - m = 5 - 1 - 1 = 3!
pval_gof <- pchisq(X2_gof, df = df_gof, lower.tail = FALSE)
cat(sprintf("N = %d | lambda_hat = %.4f | Unpooled E_5 = %.2f (< 5 -> POOL!)\n",
            N_tot, lam_h, exp_ct[6]))
cat("Pooled Observed:", obs_p, "\n")
cat("Pooled Expected:", round(exp_p, 2), "\n")
cat(sprintf("Chi-Sq GoF = %.4f | df = %d (k=5, m=1) | p-value = %.4f\n\n",
            X2_gof, df_gof, pval_gof))

# ------------------------------------------------------------------------------
# RQ20: Contingency Table Test of Independence & Statistical Power Curve
# Ref: IFoA CS1A Apr 2025 Q9 & ActEd Ch. 9
# ------------------------------------------------------------------------------
cat("--- RQ20: 3x3 Contingency Table & Exact One-Sided Normal Power Calculation ---\n")
M_cont <- matrix(c(42, 38, 20,
                   28, 45, 27,
                   15, 32, 53), nrow = 3, byrow = TRUE,
                 dimnames = list(Region = c("Gauteng", "WCape", "KZN"),
                                 Risk   = c("Low", "Med", "High")))
ct_ind <- chisq.test(M_cont, correct = FALSE)
# Power of 5% one-sided z-test H0: mu = 100 vs H1: mu = 104 (sigma = 12, n = 36 vs n = 64)
power_fn <- function(n, delta = 4, sigma = 12, alpha = 0.05) {
  z_crit <- qnorm(1 - alpha)
  pnorm(z_crit - delta / (sigma / sqrt(n)), lower.tail = FALSE)
}
cat(sprintf("3x3 Contingency Test: X2 = %.4f, df = %d, p = %.6f\n",
            ct_ind$statistic, ct_ind$parameter, ct_ind$p.value))
cat(sprintf("Power at mu1=104 (alpha=5%%): n=36 -> %.4f | n=64 -> %.4f | n=100 -> %.4f\n",
            power_fn(36), power_fn(64), power_fn(100)))
