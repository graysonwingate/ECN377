# ==============================================================================
# ECN 377 FINAL EXAM R TOOLKIT (COMPLETE: PS 12-15 + QUIZZES 10-11 + STUDY GUIDE)
#
# EXAM RULES & REMINDERS:
# 1. Keep full unrounded precision in R until the very final step, then round(x, 2).
# 2. Always use reg$df.residual (NOT nrow(data) - K - 1) so NAs are handled properly.
# 3. Never use the normal cutoff (1.96); always use qt() with exact df.
# 4. summary(reg)$coefficients "t value" and "Pr(>|t|)" ONLY test H0: beta_j = 0.
#    For any non-zero null H0: beta_j = a_j, compute t = (bhat - a_j) / se manually.
# ==============================================================================

library(wooldridge)

# ------------------------------------------------------------------------------
# 1. DESCRIPTIVE STATS, GROUP MEANS & SCALING (STUDY GUIDE, PS 13, QUIZ 11)
# ------------------------------------------------------------------------------
# Group mean example (Study Guide):
# mean(wage1$wage[wage1$female == 1], na.rm = TRUE)

# Rescaling X (PS 13 Q17, Quiz 11 Q17):
# Changing X from percent (40) to decimal (0.40) divides X by 100, which
# MULTIPLIES both the slope estimate and its standard error by 100:
beta_old <- 0.224
c_scale  <- 100
round(beta_old * c_scale, 2)   # 22.40

# Sample size scaling (Study Guide, PS 13 Q18):
# Making sample k times as large (SST_j k times as large, R_j^2 unchanged)
# divides sd(bhat_j) and se(bhat_j) by sqrt(k):
sd_old <- 1.84
k_mult <- 4
round(sd_old / sqrt(k_mult), 2) # 0.92


# ------------------------------------------------------------------------------
# 2. PREDICTIONS, LOG MODELS & OLS PROPERTIES (STUDY GUIDE, PS 13, QUIZ 10-11)
# ------------------------------------------------------------------------------
# A. Percentage change in Y from a log(Y) model (Quiz 10 Q1-2):
#    log(yhat) = b0 + b1*x1 + b2*x2  =>  %Delta_yhat = 100 * (b1*dx1 + b2*dx2)
b1 <- 0.026; dx1 <- 4
b2 <- -0.013; dx2 <- 4
pct_change_Y <- 100 * (b1 * dx1 + b2 * dx2)
round(pct_change_Y, 2)          # 5.20%

# Example on wage1 (Quiz 10 Q2: exper +2, tenure +1, educ fixed):
# reg_w1 <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
# b <- coef(reg_w1)
# round(100 * (b["exper"] * 2 + b["tenure"] * 1), 2)

# B. Predicting level Y from a log(Y) regression (PS 13 Q20, Quiz 10 Q3, Quiz 11 Q20):
#    ALWAYS exponentiate predicted log(y) with exp()!
# Example 1 (hprice1: 2000 sqrft, 3 bdrms):
# reg_hp <- lm(log(price) ~ log(sqrft) + bdrms, data = hprice1)
# round(exp(predict(reg_hp, data.frame(sqrft = 2000, bdrms = 3))), 2)
#
# Example 2 (wage1: 12 educ, 10 exper, 3 tenure):
# round(exp(b[1] + b["educ"]*12 + b["exper"]*10 + b["tenure"]*3), 2)

# C. Algebraic OLS properties & Point of Sample Means (Study Guide, Quiz 10 Q4 & Q6):
#    - Residuals average to zero: mean(resid(reg)) == 0
#    - Residuals have 0 sample covariance with every X_j: sum(X_j * resid(reg)) == 0
#    - OLS plane always passes through sample means: ybar = b0 + b1*x1bar + b2*x2bar
b0 <- 4.2; b1 <- 1.9; x1bar <- 3.6; b2 <- -0.6; x2bar <- 10.4
round(b0 + b1 * x1bar + b2 * x2bar, 2)  # 4.80


# ------------------------------------------------------------------------------
# 3. MLR ASSUMPTIONS & OMITTED-VARIABLE BIAS (STUDY GUIDE, PS 13, QUIZ 10)
# ------------------------------------------------------------------------------
# A. How MLR.3 (No Perfect Collinearity) fails (Quiz 10 Q7):
#    - More IVs than observations (e.g., 5 IVs on n = 4 observations)
#    - Exact linear sum (e.g., expendA, expendB, and totexpend = expendA + expendB)
#    - Same variable in two units (e.g., income in dollars and income in thousands)
#
# B. How MLR.4 (E[U | X_1, ..., X_K] = 0) fails (PS 13 Q22, Quiz 10 Q9):
#    - An omitted variable that affects Y (beta_2 != 0) is correlated with an
#      included X_1 (e.g., ability omitted in score ~ hours), making X_1 endogenous.
#
# C. Omitted-Variable Bias Formulas (PS 13 Q21, Quiz 10 Q11, Q14, Q16-17):
#    Short reg: Y ~ X1         (slope = b1_tilde)
#    Long reg:  Y ~ X1 + X2    (slopes = b1_hat, b2_hat)
#    Aux reg:   X2 ~ X1        (slope = delta1_tilde)
#
#    b1_tilde = b1_hat + b2_hat * delta1_tilde
#    Bias(b1_tilde) = beta2 * delta1_tilde
#
#    Sign of Bias:
#      beta2 > 0 & Corr(X1, X2) > 0  =>  (+) * (+) = UPWARD bias (overstates effect)
#      beta2 > 0 & Corr(X1, X2) < 0  =>  (+) * (-) = DOWNWARD bias
#      beta2 < 0 & Corr(X1, X2) > 0  =>  (-) * (+) = DOWNWARD bias
#      beta2 < 0 & Corr(X1, X2) < 0  =>  (-) * (-) = UPWARD bias

# Compute Bias = beta2 * delta1_tilde (PS 13 Q21):
beta2 <- -3.3; delta1_tilde <- -0.48
round(beta2 * delta1_tilde, 2)   # 1.58

# Solve for multiple regression slope b1_hat from short slope b1_tilde (Quiz 10 Q11):
b1_tilde <- 0.73; b2_hat <- 1.23; delta1_tilde <- -0.33
round(b1_tilde - b2_hat * delta1_tilde, 2)  # 1.14

# Compute OVB directly from R regressions on bwght (Quiz 10 Q14):
# reg_long <- lm(bwght ~ cigs + faminc, data = bwght)
# reg_aux  <- lm(faminc ~ cigs, data = bwght)
# round(coef(reg_long)["faminc"] * coef(reg_aux)["cigs"], 4)


# ------------------------------------------------------------------------------
# 4. VARIANCES & STANDARD ERRORS BY HAND (PROBLEM SET 12 & PS 13 Q19)
# ------------------------------------------------------------------------------
# Key concepts (PS 12 Q1-3, Q7, Q15):
#   - sigmahat = sqrt(SSR / (n - K - 1)) estimates sigma (SD of population error U).
#   - R_j^2 is the R^2 from regressing target variable X_j on ALL OTHER IVs.
#   - As R_j^2 -> 1 (multicollinearity), se(bhat_j) grows without bound (-> infinity).
#   - Missing data (NA): lm() drops rows with NA in any model variable. Always compute
#     SST_j and R_j^2 on model.frame(reg) so hand SE matches summary(reg)!

# A. From given summary numbers (PS 12 Q4-6):
n <- 48; K <- 4; SSR <- 2692
df <- n - K - 1
sigma_hat <- sqrt(SSR / df)
round(c(df = df, sigma_hat = sigma_hat), 2)

n_x <- 43; Sxj <- 5.9
SSTj <- (n_x - 1) * Sxj^2
round(SSTj, 2)

sigma_hat <- 5.1; SSTj <- 363; Rj2 <- 0.74
se_bj <- sigma_hat / sqrt(SSTj * (1 - Rj2))
round(se_bj, 2)

# B. Piece-by-piece from an lm() object (PS 12 Q8-14 & PS 13 Q19):
# reg <- lm(price ~ sqrft + bdrms + lotsize, data = hprice1)
# mf  <- model.frame(reg)
# df  <- reg$df.residual
# SSR <- sum(reg$residuals^2)
# sigma_hat <- sqrt(SSR / df)
#
# xj   <- mf$bdrms
# SSTj <- sum((xj - mean(xj))^2)
# Rj2  <- summary(lm(bdrms ~ sqrft + lotsize, data = mf))$r.squared
# se_bj_hand <- sigma_hat / sqrt(SSTj * (1 - Rj2))
#
# # Verify against summary(reg):
# summary(reg)$coefficients["bdrms", "Std. Error"]


# ------------------------------------------------------------------------------
# 5. HYPOTHESIS TESTS, P-VALUES & CONFIDENCE INTERVALS (PS 13, PS 14, PS 15, Q11)
# ------------------------------------------------------------------------------
# A. CONCEPTUAL & DECISION RULES:
# 1) Why t-distribution instead of N(0,1)? (PS 13 Q1, Quiz 11 Q1)
#    (bhat_j - beta_j)/sd(bhat_j) ~ N(0,1), but replacing unknown sigma with
#    sample estimate sigmahat adds sampling variability -> t_(n-K-1).
# 2) Choosing H1 from words (Study Guide, PS 14 Q1-2):
#    - "reduces / lowers / decreases"  -> H1: beta_j < a_j (left-tailed, c < 0)
#    - "increases / raises / higher"   -> H1: beta_j > a_j (right-tailed, c > 0)
#    - "any effect / differs / != a_j" -> H1: beta_j != a_j (two-tailed, c > 0)
# 3) Why is two-sided c larger than one-sided c? (PS 14 Q4)
#    Two-sided splits alpha into alpha/2 in each tail, pushing c further out.
# 4) Sign trap on one-sided tests (PS 13 Q9, PS 14 Q8-9, Q16):
#    - For H1: beta_j > 0, a negative t (e.g., t = -2.50) FAILS TO REJECT H0.
#    - The same t can reject a one-sided test while failing a two-sided test.
# 5) Significance level & nesting (PS 13 Q10, PS 14 Q10-11, Q19, PS 15 Q2):
#    - alpha = P(Reject H0 | H0 is true).
#    - p-value = smallest alpha at which H0 is rejected. Reject H0 if p < alpha.
#    - Reject at 1% (p < 0.01) ==> ALSO reject at 5% and 10%.
#    - Reject at 5% (0.01 <= p < 0.05) ==> Reject at 5%, fail to reject at 1%.
# 6) Meaning of "Fail to reject H0" (PS 14 Q13):
#    Data lack strong enough evidence against H0 at level alpha (does NOT prove
#    beta_j = 0, and is NOT a 95% chance H0 is true).
# 7) Confidence intervals & duality with two-sided tests (PS 15 Q4-5, Q7-8, Q11):
#    - 99% CI is wider than 95% CI because qt(0.995, df) > qt(0.975, df).
#    - If a_j is INSIDE the (1 - alpha) CI -> fail to reject H0: beta_j = a_j at alpha.
#    - If a_j is OUTSIDE the (1 - alpha) CI -> reject H0: beta_j = a_j at alpha.
#    - If two-sided p = 0.03 -> 0 is NOT in 95% CI, 0 IS in 99% CI.

# B. STANDALONE CALCULATOR (PS 13 Q4,6,8; PS 14 Q5-7; PS 15 Q6):
bhat  <- 0.17      # Estimate
se    <- 1.15      # Standard error
a_j   <- 0         # Null value in H0: beta_j = a_j (watch sign if a_j < 0!)
df    <- 10        # Degrees of freedom
alpha <- 0.05      # Significance level (0.01, 0.05, or 0.10)

t_stat  <- (bhat - a_j) / se
c_right <- qt(1 - alpha, df = df)            # Reject H1: beta_j > a_j  if t_stat > c_right
c_left  <- qt(alpha, df = df)                # Reject H1: beta_j < a_j  if t_stat < c_left
c_two   <- qt(1 - alpha / 2, df = df)        # Reject H1: beta_j != a_j if abs(t_stat) > c_two

p_right <- 1 - pt(t_stat, df = df)
p_left  <- pt(t_stat, df = df)
p_two   <- 2 * (1 - pt(abs(t_stat), df = df))

ci_low  <- bhat - c_two * se
ci_high <- bhat + c_two * se

round(c(
  t_stat  = t_stat,
  c_right = c_right,
  c_left  = c_left,
  c_two   = c_two,
  p_right = p_right,
  p_left  = p_left,
  p_two   = p_two,
  ci_low  = ci_low,
  ci_high = ci_high
), 2)


# ------------------------------------------------------------------------------
# 6. ALL-IN-ONE MODEL TESTER FOR ANY lm() REGRESSION (PS 13-15 WORKFLOW)
# ------------------------------------------------------------------------------
test_coef <- function(reg, var_name, a_j = 0, alpha = 0.05) {
  s    <- summary(reg)$coefficients
  bhat <- s[var_name, "Estimate"]
  se   <- s[var_name, "Std. Error"]
  df   <- reg$df.residual  # Exact df accounting for dropped NAs
  
  t_stat  <- (bhat - a_j) / se
  c_right <- qt(1 - alpha, df = df)
  c_left  <- qt(alpha, df = df)
  c_two   <- qt(1 - alpha / 2, df = df)
  
  p_right <- 1 - pt(t_stat, df = df)
  p_left  <- pt(t_stat, df = df)
  p_two   <- 2 * (1 - pt(abs(t_stat), df = df))
  
  ci_low  <- bhat - c_two * se
  ci_high <- bhat + c_two * se
  
  out <- c(
    df      = df,
    bhat    = bhat,
    se      = se,
    t_stat  = t_stat,
    c_right = c_right,
    c_left  = c_left,
    c_two   = c_two,
    p_right = p_right,
    p_left  = p_left,
    p_two   = p_two,
    ci_low  = ci_low,
    ci_high = ci_high
  )
  return(round(out, 2))
}

# --- Ready-to-Run Dataset Recipes from PS 13, PS 14 & PS 15 ---
# PS 13 Q11-13 (ceosal1):
# reg_ceo1 <- lm(log(salary) ~ log(sales) + roe, data = ceosal1)
# test_coef(reg_ceo1, "roe", a_j = 0, alpha = 0.05)

# PS 13 Q14-16 (bwght):
# reg_bw <- lm(bwght ~ cigs + faminc, data = bwght)
# test_coef(reg_bw, "cigs", a_j = 0, alpha = 0.01)

# PS 14 Q14-16 (sleep75):
# reg_sleep <- lm(sleep ~ totwrk + educ + age, data = sleep75)
# test_coef(reg_sleep, "educ", a_j = 0, alpha = 0.05)

# PS 14 Q17-19 (discrim - has NAs, uses reg$df.residual):
# reg_discrim <- lm(log(psoda) ~ prpblck + log(income) + prppov, data = discrim)
# test_coef(reg_discrim, "prpblck", a_j = 0, alpha = 0.01)

# PS 14 Q20-21 (hprice1 - non-zero null a_j = 1):
# reg_hprice <- lm(log(price) ~ log(assess), data = hprice1)
# test_coef(reg_hprice, "log(assess)", a_j = 1, alpha = 0.05)

# PS 15 Q9-14 (ceosal2 - p-values, non-zero null a_j = 0.2, and confint):
# reg_ceo2 <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
# test_coef(reg_ceo2, "log(mktval)", a_j = 0, alpha = 0.05)
# test_coef(reg_ceo2, "log(sales)", a_j = 0.2, alpha = 0.05)
# confint(reg_ceo2, level = 0.95)["log(sales)", ]
# confint(reg_ceo2, level = 0.99)["log(mktval)", ]
```[cite: 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 18]

Everything from **Problem Sets 12–15**, **Quizzes 10–11**, and the **Final Exam Study Guide** is now consolidated into this single toolkit so you have one clean, reliable script to run during tomorrow's exam[cite: 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 18]. Good luck!