# ==============================================================================
# ASSA Subject A111 (CS1B) — Block 6: GLMs (Poisson, Binomial, Gamma, Offsets, LRT)
# Questions: RQ26 – RQ30  |  Verified on Base R 4.6.0 (Zero External Packages!)
# ==============================================================================

cat("======================================================================\n")
cat("CS1B BLOCK 6: GENERALISED LINEAR MODELS (POISSON/BINOMIAL/GAMMA) (RQ26-RQ30)\n")
cat("======================================================================\n\n")

# ------------------------------------------------------------------------------
# RQ26: Poisson GLM With Exposure Offset, factor() Trap & type="response" vs "link"
# Ref: IAI CS1B May 2026 Q4 & IFoA CS1B Sept 2019 Q5
# ------------------------------------------------------------------------------
cat("--- RQ26: Poisson Frequency GLM With offset(log(exposure)) & Predict Trap ---\n")
df_p <- data.frame(
  region   = factor(rep(c("Gauteng", "WCape", "KZN"), each = 4)),
  age_band = factor(rep(c("18-25", "26-40", "41-60", "61+"), times = 3)),
  exposure = c(120, 340, 410, 180, 95, 290, 360, 150, 110, 260, 310, 130),
  claims   = c(24,  31,  28,  14,  12, 18,  17,  9,   20,  25,  21,  12)
)
df_p$region <- relevel(df_p$region, ref = "Gauteng")
g_age <- glm(claims ~ age_band + offset(log(exposure)), family = poisson(link = "log"), data = df_p)
g_add <- glm(claims ~ age_band + region + offset(log(exposure)), family = poisson(link = "log"), data = df_p)
lrt_p <- anova(g_age, g_add, test = "Chisq")
new_d <- data.frame(age_band = "26-40", region = "WCape", exposure = 500)
eta_h <- predict(g_add, newdata = new_d, type = "link")
mu_h  <- predict(g_add, newdata = new_d, type = "response")
cat(sprintf("g_age Dev=%.3f (df=%d, AIC=%.2f) | g_add Dev=%.3f (df=%d, AIC=%.2f)\n",
            deviance(g_age), df.residual(g_age), AIC(g_age),
            deviance(g_add), df.residual(g_add), AIC(g_add)))
cat(sprintf("LRT adding region: DeltaD = %.4f (df = %d), p = %.5f\n",
            lrt_p$Deviance[2], lrt_p$Df[2], lrt_p$`Pr(>Chi)`[2]))
cat(sprintf("Predict(500 exp): type='link' = %.4f (log mu!) | type='response' = %.2f claims\n\n",
            eta_h, mu_h))

# ------------------------------------------------------------------------------
# RQ27: Logistic Regression (Binomial Logit GLM) — Odds Ratios & Predicted Probabilities
# Ref: IAI CS1B May 2024 / Feb 2025 Logistic GLM
# ------------------------------------------------------------------------------
cat("--- RQ27: Binomial Logistic GLM (Claim Indicator & Odds Ratios) ---\n")
set.seed(2727)
n27 <- 200
age27 <- round(runif(n27, 20, 65))
ncd27 <- sample(0:5, n27, replace = TRUE)
eta27 <- -0.4 - 0.03 * age27 - 0.35 * ncd27
prob27 <- 1 / (1 + exp(-eta27))
clm_ind <- rbinom(n27, size = 1, prob = prob27)
df_bin <- data.frame(clm_ind = clm_ind, age = age27, ncd = ncd27)
g_bin  <- glm(clm_ind ~ age + ncd, family = binomial(link = "logit"), data = df_bin)
or_est <- exp(coef(g_bin))
p_pred <- predict(g_bin, newdata = data.frame(age = 35, ncd = 3), type = "response")
cat(sprintf("Coefs: Intercept=%.4f, age=%.4f, ncd=%.4f | AIC=%.2f\n",
            coef(g_bin)[1], coef(g_bin)[2], coef(g_bin)[3], AIC(g_bin)))
cat(sprintf("Odds Ratios: exp(b_age)=%.4f, exp(b_ncd)=%.4f | P(claim | age=35, ncd=3)=%.4f\n\n",
            or_est["age"], or_est["ncd"], p_pred))

# ------------------------------------------------------------------------------
# RQ28: Gamma Severity GLM (Log Link vs Canonical Inverse Link) & F-Test
# Ref: IFoA CS1A/B Sept 2025 Q9 & ActEd Ch. 12
# ------------------------------------------------------------------------------
cat("--- RQ28: Gamma Severity GLM (Log vs Canonical Inverse Link & F-Test) ---\n")
set.seed(2828)
n28 <- 150
veh <- factor(rep(c("Small", "Medium", "SUV"), each = 50))
veh <- relevel(veh, ref = "Small")
urb <- factor(rep(c("Rural", "Urban"), times = 75))
mu_sev <- exp(7.8 + ifelse(veh == "Medium", 0.25, ifelse(veh == "SUV", 0.55, 0)) +
              ifelse(urb == "Urban", 0.18, 0))
sev <- rgamma(n28, shape = 5, rate = 5 / mu_sev)
df_sev <- data.frame(sev = sev, veh = veh, urb = urb)
g_gam1 <- glm(sev ~ veh,       family = Gamma(link = "log"), data = df_sev)
g_gam2 <- glm(sev ~ veh + urb, family = Gamma(link = "log"), data = df_sev)
g_can  <- glm(sev ~ veh + urb, family = Gamma(link = "inverse"), data = df_sev)
ftest  <- anova(g_gam1, g_gam2, test = "F")
phi_h  <- summary(g_gam2)$dispersion
cat(sprintf("Gamma(log) adding urb: F = %.4f, p = %.5f | Estimated dispersion phi = %.4f\n",
            ftest$F[2], ftest$`Pr(>F)`[2], phi_h))
cat(sprintf("AIC: Log-link = %.2f vs Canonical Inverse-link = %.2f\n", AIC(g_gam2), AIC(g_can)))
cat(sprintf("Multiplicative relativities: Medium = %.3fx, SUV = %.3fx, Urban = %.3fx\n\n",
            exp(coef(g_gam2)["vehMedium"]), exp(coef(g_gam2)["vehSUV"]), exp(coef(g_gam2)["urbUrban"])))

# ------------------------------------------------------------------------------
# RQ29: Testing Overdispersion (Pearson Chi-Sq / df) & Quasi-Poisson Adjustment
# Ref: CS1B GLM Diagnostics & Dispersion Check
# ------------------------------------------------------------------------------
cat("--- RQ29: Poisson Overdispersion Check & Quasi-Poisson SE Inflation ---\n")
set.seed(2929)
n29 <- 100
x29 <- runif(n29, 0, 10)
# Negative Binomial counts have Var > Mean (overdispersed relative to Poisson!)
y29 <- rnbinom(n29, size = 2, mu = exp(0.5 + 0.2 * x29))
g_pois  <- glm(y29 ~ x29, family = poisson(link = "log"))
g_qpois <- glm(y29 ~ x29, family = quasipoisson(link = "log"))
pearson_phi <- sum(residuals(g_pois, type = "pearson")^2) / df.residual(g_pois)
se_p  <- summary(g_pois)$coefficients["x29", "Std. Error"]
se_qp <- summary(g_qpois)$coefficients["x29", "Std. Error"]
cat(sprintf("Residual Deviance = %.2f on %d df | Pearson phi_hat = %.4f (>> 1 -> Overdispersed!)\n",
            deviance(g_pois), df.residual(g_pois), pearson_phi))
cat(sprintf("Slope = %.4f | Poisson SE = %.4f vs Quasi-Poisson SE = %.4f (Ratio = %.4f == sqrt(phi))\n\n",
            coef(g_pois)["x29"], se_p, se_qp, se_qp / se_p))

# ------------------------------------------------------------------------------
# RQ30: 5-Model Nested Analysis of Deviance Ladder (Critical Illness Pricing)
# Ref: IFoA CS1A Sept 2025 Q9 Architecture in R
# ------------------------------------------------------------------------------
cat("--- RQ30: 5-Model Nested GLM Ladder (Null -> Main -> Interaction) ---\n")
set.seed(3030)
df30 <- expand.grid(Age = factor(c("Young", "Mid", "Old")),
                    Smoker = factor(c("No", "Yes")),
                    Rep = 1:4)
df30$E <- 1000
eta30 <- -4.6 + ifelse(df30$Age == "Mid", 0.7, ifelse(df30$Age == "Old", 1.5, 0)) +
         ifelse(df30$Smoker == "Yes", 0.9, 0)
df30$D <- rpois(nrow(df30), lambda = df30$E * exp(eta30))
m0 <- glm(D ~ 1 + offset(log(E)),           family = poisson, data = df30)
m1 <- glm(D ~ Age + offset(log(E)),         family = poisson, data = df30)
m2 <- glm(D ~ Smoker + offset(log(E)),      family = poisson, data = df30)
m3 <- glm(D ~ Age + Smoker + offset(log(E)),family = poisson, data = df30)
m4 <- glm(D ~ Age * Smoker + offset(log(E)),family = poisson, data = df30)
mods <- list(Null = m0, Age = m1, Smoker = m2, Additive = m3, Interaction = m4)
for (nm in names(mods)) {
  m <- mods[[nm]]
  cat(sprintf("Model %-11s: p=%2d | Dev=%7.2f (df=%2d) | AIC=%6.2f\n",
              nm, length(coef(m)), deviance(m), df.residual(m), AIC(m)))
}
lrt_int <- anova(m3, m4, test = "Chisq")
cat(sprintf("Interaction test (m3 vs m4): DeltaD=%.3f (df=%d), p=%.4f -> Prefer Additive m3!\n",
            lrt_int$Deviance[2], lrt_int$Df[2], lrt_int$`Pr(>Chi)`[2]))
