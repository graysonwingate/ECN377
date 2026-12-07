# E[aX + b] = aE[X] + b
EX <- 5
a <- 3
b <- 3
results <- a * EX + b
results

# E[aX + bY] = aE[X] + bE[Y] 
EX <- 8
EY <- 3
a <- 2
b <- 2
results <- a * EX + b * EY
results

# E[aX + bY -c] = aE[X] + bE[Y] - c
EX <- 5
EY <- 8
a <- 4
b <- 3
c <- 4
results <- (a * EX) + (b * EY) - c
results

# Var(X) = E[X^2] - (E[X])^2
EX <- 6
EX2 <- 41
results <- EX2 - (EX)^2
results

# Var(aX + b) = a^2Var(X) 
varx <- 8
a <- 2
results <- a^2 * varx
results

# sd(x) = sqrt(Var(X)) 
varx <- 8
results <- sqrt(varx)
results

# Var(X + Y) = Var(X) + Var(Y) 
varx <- 2
vary <- 2
results <- varx + vary
results

# Cov(X,Y) = E[XY] - E[X] * E[Y]
EXY <- 26
EX <- 4
EY <- 5
results <- EXY - EX * EY
results

# Cov(X,Y) = E[XY] - E[X] * E[Y]
x <- c(2, 3, 1)
y <- c(2, 1, 3)
EX <- mean(x)
EY <- mean(y)
EXY <- mean(x * y)
covXY <- EXY - EX * EY
covXY

# Cov(a1X + b1, a2Y + b2) = a1*a2*Cov(X,Y) 
covXY <- 0
a1 <- 3
a2 <- 5
results <- a1 * a2 * covXY
results

# Cor(X,Y) = Cov(X,Y) / (sd(X) * sd(Y)) 
covXY <- -2
sdx <- 3
sdy <- 2
results <- covXY / (sdx * sdy)
results

# 20 - Var(aX + bY) = a^2 * var(X) * var(Y) + 2*a*b*cov(XY)
varx <- 6
vary <- 2
covXY <- 0
a <- 1
b <- 1
results <- a^2 * varx + b^2 * vary + 2 * a * b * covXY
results

# E[Y | X = x] 
Y <- c(8, 5, 0, 11)
EY_given_x <- mean(Y)
EY_given_x

# E[Y | X = x]
Y <- c(1, 6, 1)
p <- c(0.2, 0.3, 0.5)
EY_given_x <- sum(Y * p)

# E[aY + b | X = x] = aE[Y | X = x] + b
EY_given_x <- 7
a <- 2
b <- 3
results <- a * EY_given_x + b
results


# ==============================================================================
# PROBLEM SET 12: VARIANCES, STANDARD ERRORS & GAUSS-MARKOV (MLR.1 - MLR.5)
# ==============================================================================

# df = n - K - 1 (where K = number of independent variables / IVs)
n <- 48
K <- 4
df <- n - K - 1
df

# sigmahat = sqrt(SSR / (n - K - 1)) -- estimates sigma, SD of error U
SSR <- 2692
n <- 48
K <- 4
sigma_hat <- sqrt(SSR / (n - K - 1))
sigma_hat

# SSTj = (n - 1) * Sxj^2
n <- 43
Sxj <- 5.9
SSTj <- (n - 1) * Sxj^2
SSTj

# se(Bjhat) = sigmahat / sqrt(SSTj * (1 - Rj^2))
# Note: Rj^2 comes from regressing Xj on all other IVs; as Rj^2 -> 1, se -> infinity (multicollinearity)
sigma_hat <- 5.1
SSTj <- 363
Rj2 <- 0.74
se_bj <- sigma_hat / sqrt(SSTj * (1 - Rj2))
se_bj

# hprice1 se(bdrms) by hand (avoiding NA mismatch by using rows kept in regression)
data("hprice1")
reg_hp <- lm(price ~ sqrft + bdrms + lotsize, data = hprice1)
mf_hp <- model.frame(reg_hp)
df_hp <- reg_hp$df.residual
SSR_hp <- sum(reg_hp$residuals^2)
sigma_hat_hp <- sqrt(SSR_hp / df_hp)
SST_bdrms <- sum((mf_hp$bdrms - mean(mf_hp$bdrms))^2)
Rj2_bdrms <- summary(lm(bdrms ~ sqrft + lotsize, data = mf_hp))$r.squared
se_bdrms_hand <- sigma_hat_hp / sqrt(SST_bdrms * (1 - Rj2_bdrms))
se_bdrms_hand
summary(reg_hp)$coefficients[3, 2]


# ==============================================================================
# PROBLEM SET 13: SAMPLING DISTRIBUTION OF OLS & ONE-SIDED TESTS
# ==============================================================================

# df = n - K - 1
n <- 169
K <- 3
df <- n - K - 1
df

# t-statistic for H0: Bj = 0 -> t = Bjhat / se(Bjhat)
bjhat <- 2.35
sebjhat <- 0.71
t_stat <- bjhat / sebjhat
t_stat

# wage1 t-statistic for tenure from summary(reg)$coefficients (col 1 = est, col 2 = se)
data("wage1")
reg_w1 <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
s_w1 <- summary(reg_w1)$coefficients
s_w1[4, 1] / s_w1[4, 2]

# Right-tailed critical value (H1: Bj > 0): qt(1 - alpha, df = df)
qt(0.95, df = 27)

# Left-tailed critical value (H1: Bj < 0): qt(alpha, df = df)
qt(0.05, df = 36)

# ceosal1 test H0: Broe = 0 vs H1: Broe > 0 at 5% level
data("ceosal1")
reg_ceo <- lm(log(salary) ~ log(sales) + roe, data = ceosal1)
summary(reg_ceo)$coefficients
qt(0.95, df = reg_ceo$df.residual)

# bwght test H0: Bcigs = 0 vs H1: Bcigs < 0 at 1% level
data("bwght")
reg_bw <- lm(bwght ~ cigs + faminc, data = bwght)
s_bw <- summary(reg_bw)$coefficients
s_bw[2, 3]
qt(0.01, df = reg_bw$df.residual)

# Rescaling slope when X changes from percent (40) to decimal (0.40) -> divides X by 100, multiplies slope by 100
slope_pct <- 0.224
results <- slope_pct * 100
results

# Sample size scaling: if sample is k times as large (SST1 k times as large, R1^2 unchanged), SD divides by sqrt(k)
sd_orig <- 1.84
k_size <- 4
results <- sd_orig / sqrt(k_size)
results

# Auxiliary regression Rj^2 for tenure in wage1
aux_ten <- lm(tenure ~ educ + exper, data = wage1)
summary(aux_ten)$r.squared

# Predicted price in levels from log(price) regression (use exp() on predicted log value)
reg_lnhp <- lm(log(price) ~ log(sqrft) + bdrms, data = hprice1)
new_hp <- data.frame(sqrft = 2000, bdrms = 3)
pred_price <- exp(predict(reg_lnhp, new_hp))
pred_price

# Omitted variable bias: Bias(B1tilde) = B2 * delta1tilde
# MLR4 fails when omitted variable is in U and correlated with included X (endogeneity)
B2 <- -3.3
delta1tilde <- -0.48
bias_b1 <- B2 * delta1tilde
bias_b1


# ==============================================================================
# QUIZ 10 FORMULAS: LOG-LEVEL PREDICTIONS, OLS PROPERTIES & OVB
# ==============================================================================

# Percent change in predicted Y from log-level model: 100 * (b1*dx1 + b2*dx2)
results <- 100 * (0.026 * 4 + (-0.013) * 4)
results

# Percent change in predicted wage when exper rises by 2 and tenure rises by 1 (educ fixed)
b_w1 <- reg_w1$coefficients
pct_wage_chg <- 100 * (b_w1[3] * 2 + b_w1[4] * 1)
pct_wage_chg

# Predicted hourly wage in dollars at educ = 12, exper = 10, tenure = 3
pred_wage <- exp(b_w1[1] + b_w1[2] * 12 + b_w1[3] * 10 + b_w1[4] * 3)
pred_wage

# OLS passes through point of sample means: ybar = b0 + b1*x1bar + b2*x2bar
# Residuals average to 0 and have 0 sample covariance with each Xj
ybar_calc <- 4.2 + 1.9 * 3.6 - 0.6 * 10.4
ybar_calc

# Solve for long slope b1hat from b1tilde = b1hat + b2hat * delta1tilde
b1tilde <- 0.73
b2hat <- 1.23
delta1tilde_q10 <- -0.33
b1hat_q10 <- b1tilde - b2hat * delta1tilde_q10
b1hat_q10

# Compute b2hat * delta1tilde directly from regressions on bwght
reg_bw_long <- lm(bwght ~ cigs + faminc, data = bwght)
reg_bw_aux <- lm(faminc ~ cigs, data = bwght)
ovb_bw <- coef(reg_bw_long)["faminc"] * coef(reg_bw_aux)["cigs"]
ovb_bw


# ==============================================================================
# QUIZ 11 FORMULAS: SAMPLING DISTRIBUTION, T-STATS, SCALING & LOG PREDICTIONS
# ==============================================================================

# (Bjhat - Bj) / se(Bjhat) follows t_(n-K-1) because se replaces unknown sigma with sigmahat
n <- 169
K <- 3
df <- n - K - 1
df

bjhat <- 2.35
sebjhat <- 0.71
t_stat_q11 <- bjhat / sebjhat
t_stat_q11

# Slope rescaling (percent -> decimal) and log(price) prediction with exp()
0.224 * 100
exp(predict(reg_lnhp, data.frame(sqrft = 2000, bdrms = 3)))


# ==============================================================================
# PROBLEM SET 14: ONE/TWO-SIDED TESTS, CRITICAL VALUES & NON-ZERO NULLS (a_j)
# ==============================================================================

# Two-sided critical value at 5% level (alpha = 0.05 -> 1 - alpha/2 = 0.975)
df <- 20
alpha <- 0.05
c_two_5 <- qt(1 - alpha / 2, df = df)
c_two_5

# Two-sided critical value at 1% level (alpha = 0.01 -> 1 - alpha/2 = 0.995)
df <- 24
alpha <- 0.01
c_two_1 <- qt(1 - alpha / 2, df = df)
c_two_1

# t-statistic for non-zero null H0: Bj = a_j -> t = (Bjhat - a_j) / se(Bjhat)
# Note: summary(reg)$coefficients t value column ONLY tests a_j = 0
bjhat <- 1.61
sebjhat <- 0.16
a_j <- 1
t_non_zero <- (bjhat - a_j) / sebjhat
t_non_zero

# sleep75: H0: Beduc = 0 vs H1: Beduc < 0 at 5% level
data("sleep75")
reg_slp <- lm(sleep ~ totwrk + educ + age, data = sleep75)
summary(reg_slp)$coefficients["educ", "t value"]
qt(0.05, df = reg_slp$df.residual)
qt(1 - 0.05 / 2, df = reg_slp$df.residual)

# discrim: H0: Bprpblck = 0 vs H1: Bprpblck != 0 at 1% level (use reg$df.residual, not nrow(discrim))
data("discrim")
reg_disc <- lm(log(psoda) ~ prpblck + log(income) + prppov, data = discrim)
summary(reg_disc)$coefficients["prpblck", "t value"]
qt(1 - 0.01 / 2, df = reg_disc$df.residual)
qt(1 - 0.05 / 2, df = reg_disc$df.residual)

# hprice1: H0: B1 = 1 vs H1: B1 != 1 in log(price) ~ log(assess)
reg_assess <- lm(log(price) ~ log(assess), data = hprice1)
s_ass <- summary(reg_assess)$coefficients["log(assess)", ]
t_ass <- (s_ass["Estimate"] - 1) / s_ass["Std. Error"]
t_ass
qt(1 - 0.05 / 2, df = reg_assess$df.residual)


# ==============================================================================
# PROBLEM SET 15: P-VALUES & CONFIDENCE INTERVALS
# ==============================================================================

# Conceptual rules:
# - p-value = smallest significance level alpha at which we would reject H0 (Reject if p < alpha)
# - 99% CI is wider than 95% CI because c = qt(0.995, df) > qt(0.975, df)
# - Two-sided p-value = 0.03 -> 0 is NOT in 95% CI (reject at 5%), 0 IS in 99% CI (fail to reject at 1%)
# - If a_j is inside (1 - alpha) CI -> fail to reject H0: Bj = a_j at level alpha; outside -> reject H0

# Confidence interval bounds by hand: Bjhat +/- qt(1 - alpha/2, df) * se(Bjhat)
bjhat <- 0.17
sebjhat <- 1.15
df <- 10
c_val <- qt(0.975, df = df)
lower_bound <- bjhat - c_val * sebjhat
upper_bound <- bjhat + c_val * sebjhat
lower_bound
upper_bound

# ceosal2: two-sided p-value for H0: Blog(mktval) = 0 directly from summary()
data("ceosal2")
reg_ceo2 <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
p_val_mktval <- summary(reg_ceo2)$coefficients["log(mktval)", "Pr(>|t|)"]
p_val_mktval

# ceosal2: t-statistic and two-sided p-value for non-zero null H0: Blog(sales) = 0.2
coef_table <- summary(reg_ceo2)$coefficients
b_sales <- coef_table["log(sales)", "Estimate"]
se_sales <- coef_table["log(sales)", "Std. Error"]
t_stat_sales <- (b_sales - 0.2) / se_sales
t_stat_sales

p_val_sales <- 2 * (1 - pt(abs(t_stat_sales), df = reg_ceo2$df.residual))
p_val_sales

# Confidence intervals directly from lm() using confint()
ci_95 <- confint(reg_ceo2, level = 0.95)
ci_95["log(sales)", ]
ci_99 <- confint(reg_ceo2, level = 0.99)
ci_99["log(mktval)", ]
```[cite: 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 17, 18]

*(Quick note on PS 15 Q2: in your comment `# 2 - two-sided p-value for Ho : Bj = 0 is p = 0.2`, if $p = 0.20$ you fail to reject at both 5% and 1%, whereas if $p = 0.02$ you reject at 5% but not at 1%—so keep an eye on the decimal place on the exam!)*[cite: 18]