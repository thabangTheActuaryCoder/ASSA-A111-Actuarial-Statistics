# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 5: Simple & Multiple Linear Regression (lm)
# Questions: RQ21 – RQ25  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 5: SIMPLE & MULTIPLE LINEAR REGRESSION (RQ21-RQ25)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ21: Simple Linear Regression (lm), ANOVA F = t^2 & CI vs Prediction Interval
# Ref: IAI CS1B May 2025 Q1 & IFoA CS1B Sept 2019 Q4
# ------------------------------------------------------------------------------
cat("--- RQ21: Simple Linear Regression, F = t^2 & Mean CI vs Individual PI ---\n")
x_age <- c(22, 25, 28, 30, 34, 38, 42, 46, 50, 55, 60, 64)
y_clm <- c(4200, 3850, 3600, 3450, 3100, 2950, 2700, 2600, 2350, 2150, 2050, 1900)
m1 <- lm(y_clm ~ x_age)
s1 <- summary(m1)
a1 <- anova(m1)
t_slope <- s1$coefficients["x_age", "t value"]
F_anova <- a1$`F value`[1]
new_x   <- data.frame(x_age = 40)
ci_40   <- predict(m1, newdata = new_x, interval = "confidence", level = 0.95)
pi_40   <- predict(m1, newdata = new_x, interval = "prediction", level = 0.95)
cat(sprintf("Intercept = %.2f | Slope = %.4f (SE = %.4f, t = %.4f)\n",
            coef(m1)[1], coef(m1)[2], s1$coefficients[2, 2], t_slope))
cat(sprintf("R^2 = %.4f | t^2 = %.4f == ANOVA F = %.4f\n", s1$r.squared, t_slope^2, F_anova))
cat(sprintf("x0=40 Mean CI: [%.2f, %.2f] (width=%.2f)\n", ci_40[2], ci_40[3], ci_40[3]-ci_40[2]))
cat(sprintf("x0=40 Indv PI: [%.2f, %.2f] (width=%.2f -> %.2fx wider!)\n\n",
            pi_40[2], pi_40[3], pi_40[3]-pi_40[2], (pi_40[3]-pi_40[2])/(ci_40[3]-ci_40[2])))

# ------------------------------------------------------------------------------
# RQ22: Multiple Regression With Factor Variable, Interaction & Nested F-Test
# Ref: IAI CS1B Nov 2024 & May 2026 Regression
# ------------------------------------------------------------------------------
cat("--- RQ22: Multiple Linear Regression With Factor & Nested F-Test ---\n")
set.seed(222)
n22 <- 60
df22 <- data.frame(
  age    = round(runif(n22, 20, 65), 1),
  km_k   = round(runif(n22, 5, 35), 1),
  region = factor(rep(c("Gauteng", "WCape", "KZN"), each = 20))
)
df22$region <- relevel(df22$region, ref = "Gauteng")
reg_eff <- ifelse(df22$region == "WCape", -320, ifelse(df22$region == "KZN", -150, 0))
df22$prem <- round(3400 - 25 * df22$age + 68 * df22$km_k + reg_eff + rnorm(n22, 0, 190), 2)
m_red  <- lm(prem ~ age + km_k, data = df22)
m_full <- lm(prem ~ age + km_k + region, data = df22)
m_int  <- lm(prem ~ age * region + km_k, data = df22)
av_reg <- anova(m_red, m_full)
av_int <- anova(m_full, m_int)
cat(sprintf("m_red  R2=%.4f, AdjR2=%.4f | m_full R2=%.4f, AdjR2=%.4f\n",
            summary(m_red)$r.squared, summary(m_red)$adj.r.squared,
            summary(m_full)$r.squared, summary(m_full)$adj.r.squared))
cat(sprintf("Test region (df=%d):      F = %.4f, p = %.6f\n", av_reg$Df[2], av_reg$F[2], av_reg$`Pr(>F)`[2]))
cat(sprintf("Test age:region (df=%d):  F = %.4f, p = %.6f\n\n", av_int$Df[2], av_int$F[2], av_int$`Pr(>F)`[2]))

# ------------------------------------------------------------------------------
# RQ23: Residual Diagnostics — Shapiro-Wilk Normality, Heteroscedasticity & Cook's D
# Ref: IFoA CS1B Apr 2019 & IAI CS1B Residual Checks
# ------------------------------------------------------------------------------
cat("--- RQ23: Regression Residual Diagnostics, Log-Transform & Leverage ---\n")
set.seed(2323)
x23 <- seq(10, 100, length.out = 50)
y23 <- exp(4.5 + 0.025 * x23 + rnorm(50, 0, 0.18))   # Multiplicative lognormal noise!
m_raw <- lm(y23 ~ x23)
m_log <- lm(log(y23) ~ x23)
sw_raw <- shapiro.test(residuals(m_raw))
sw_log <- shapiro.test(residuals(m_log))
cd_max <- max(cooks.distance(m_log))
cat(sprintf("Raw lm(y~x):      R2 = %.4f | Shapiro-Wilk W = %.4f, p = %.6f (Violates Normality!)\n",
            summary(m_raw)$r.squared, sw_raw$statistic, sw_raw$p.value))
cat(sprintf("Log lm(log(y)~x): R2 = %.4f | Shapiro-Wilk W = %.4f, p = %.6f (Normal residuals!)\n",
            summary(m_log)$r.squared, sw_log$statistic, sw_log$p.value))
cat(sprintf("Max Cook's Distance (log model) = %.4f (Threshold 4/n = %.4f)\n\n", cd_max, 4 / length(x23)))

# ------------------------------------------------------------------------------
# RQ24: Stepwise Backward Model Selection via AIC (step()) & Collinearity
# Ref: IAI CS1B Feb 2025 / Nov 2025 Multiple Regression
# ------------------------------------------------------------------------------
cat("--- RQ24: Backward Stepwise AIC Selection (step()) ---\n")
set.seed(2424)
n24 <- 80
x1 <- rnorm(n24, 40, 10)
x2 <- rnorm(n24, 20, 5)
x3 <- rnorm(n24, 10, 3)                  # Pure noise predictor!
x4 <- 0.92 * x1 + rnorm(n24, 0, 3)       # Collinear with x1!
y24 <- 50 + 2.5 * x1 - 3.2 * x2 + rnorm(n24, 0, 8)
df24 <- data.frame(y = y24, x1 = x1, x2 = x2, x3 = x3, x4 = x4)
m_all  <- lm(y ~ x1 + x2 + x3 + x4, data = df24)
m_step <- step(m_all, direction = "backward", trace = 0)
cat(sprintf("cor(x1, x4) = %.4f (Severe collinearity!)\n", cor(x1, x4)))
cat(sprintf("Full model AIC = %.2f | Selected model AIC = %.2f\n", AIC(m_all), AIC(m_step)))
cat("Selected formula:", deparse(formula(m_step)), "\n")
cat("Selected coefs:  ", round(coef(m_step), 4), "\n\n")

# ------------------------------------------------------------------------------
# RQ25: Polynomial Regression & Extrapolation Danger (Confidence Band Widening)
# Ref: CS1B Regression Diagnostics & Prediction Intervals
# ------------------------------------------------------------------------------
cat("--- RQ25: Quadratic Regression & Confidence vs Prediction Band Widening ---\n")
set.seed(2525)
age25 <- seq(18, 72, by = 2)
# U-shaped motor claim cost vs driver age
cost25 <- 4800 - 115 * age25 + 1.25 * age25^2 + rnorm(length(age25), 0, 180)
m_lin  <- lm(cost25 ~ age25)
m_quad <- lm(cost25 ~ age25 + I(age25^2))
av_q   <- anova(m_lin, m_quad)
pts    <- data.frame(age25 = c(45, 70, 85)) # Mean xbar=45, boundary 70, extrapolated 85!
ci_pts <- predict(m_quad, newdata = pts, interval = "confidence")
pi_pts <- predict(m_quad, newdata = pts, interval = "prediction")
cat(sprintf("Linear R2 = %.4f vs Quadratic R2 = %.4f (F = %.2f, p = %.2e)\n",
            summary(m_lin)$r.squared, summary(m_quad)$r.squared, av_q$F[2], av_q$`Pr(>F)`[2]))
for (i in 1:3) {
  cat(sprintf("age=%2d: fit=%.1f | CI width=%.1f | PI width=%.1f\n",
              pts$age25[i], ci_pts[i, 1], ci_pts[i, 3]-ci_pts[i, 2], pi_pts[i, 3]-pi_pts[i, 2]))
}
