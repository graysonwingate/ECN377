# ==============================================================================
# ECN 377 EXAM 1 & EXAM 2 CHEAT SHEET (FOUNDATIONS -> MULTIPLE REGRESSION & OVB)
# Covers: Probability Tables, Expectation/Variance/Covariance Rules, Sample Stats,
#         Simple OLS, Goodness of Fit (SST/SSE/SSR/R^2), Functional Forms,
#         Multiple Regression, MLR.1-MLR.5, and Omitted-Variable Bias.
# ==============================================================================

library(wooldridge)

# ------------------------------------------------------------------------------
# 1. PROBABILITY TABLES: E[X], E[X^2], Var(X), Cov(X,Y), Cor(X,Y) (PS 3-5)
# ------------------------------------------------------------------------------
x <- c(5, 3, 2)
y <- c(4, 2, 2)
p <- c(0.2, 0.3, 0.5)   # Probabilities must sum to 1

EX    <- sum(x * p)
EY    <- sum(y * p)
EX2   <- sum(x^2 * p)
EY2   <- sum(y^2 * p)
EXY   <- sum(x * y * p)

VarX  <- EX2 - EX^2
VarY  <- EY2 - EY^2
sdX   <- sqrt(VarX)
sdY   <- sqrt(VarY)
CovXY <- EXY - EX * EY
CorXY <- CovXY / (sdX * sdY)

# Population simple regression slope from a probability distribution (PS 5 #19):
beta1_pop <- CovXY / VarX

round(c(EX = EX, VarX = VarX, CovXY = CovXY, CorXY = CorXY, beta1 = beta1_pop), 2)


# ------------------------------------------------------------------------------
# 2. LINEARITY & ALGEBRA RULES FOR E[], Var(), Cov(), Cor() (PS 4)
# ------------------------------------------------------------------------------
# Expectation rules:
#   E[a*X + b]           = a*E[X] + b
#   E[a*X + b*Y - c]     = a*E[X] + b*E[Y] - c
#   E[a*Y + b | X = x]   = a*E[Y | X = x] + b

# Variance & SD rules:
#   Var(X)               = E[X^2] - (E[X])^2
#   Var(a*X + b)         = a^2 * Var(X)      (adding constant b does NOT change Var!)
#   sd(a*X + b)          = abs(a) * sd(X)
#   Var(a*X + b*Y)       = a^2*Var(X) + b^2*Var(Y) + 2*a*b*Cov(X, Y)
#   (If X and Y are uncorrelated / Cov = 0: Var(X + Y) = Var(X) + Var(Y))

# Covariance & Correlation rules:
#   Cov(X, Y)            = E[X*Y] - E[X]*E[Y]
#   Cov(a1*X + b1, a2*Y + b2) = a1 * a2 * Cov(X, Y)
#   Cor(X, Y)            = Cov(X, Y) / (sd(X) * sd(Y))

# Quick calculator for Var(a*X + b*Y):
varX <- 6; varY <- 5; covXY <- 0; a <- 3; b <- 3
Var_comb <- a^2 * varX + b^2 * varY + 2 * a * b * covXY
round(Var_comb, 2)


# ------------------------------------------------------------------------------
# 3. SAMPLE STATISTICS, SUBGROUP MEANS & PERCENT CHANGE (PS 2-4, 7)
# ------------------------------------------------------------------------------
# Percent change formula:
x_old <- 41; x_new <- 78
pct_change <- ((x_new - x_old) / x_old) * 100
round(pct_change, 2)

# Sample mean, variance, SD, covariance, correlation (divides by n - 1):
x <- c(1, 4, 6)
y <- c(4, 3, 3)
mean(x)
var(x)       # sum((x - mean(x))^2) / (length(x) - 1)
sd(x)        # sqrt(var(x))
cov(x, y)    # sum((x - mean(x))*(y - mean(y))) / (length(x) - 1)
cor(x, y)    # cov(x, y) / (sd(x) * sd(y))

# Subgroup / conditional sample mean E[Y | X = x]:
# mean(wage1$wage[wage1$female == 1], na.rm = TRUE)


# ------------------------------------------------------------------------------
# 4. SIMPLE OLS BY HAND & GOODNESS OF FIT (SST, SSE, SSR, R^2) (PS 5-7)
# ------------------------------------------------------------------------------
x <- c(5, 6, 8)
y <- c(0, 6, 8)

# OLS Slope & Intercept:
b1 <- sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)
# Equivalent: b1 <- cov(x, y) / var(x)
b0 <- mean(y) - b1 * mean(x)

# Fitted values & Residuals:
yhat <- b0 + b1 * x
uhat <- y - yhat        # Positive residual (uhat > 0) => OLS UNDER-predicted Yi (Yi > yhat_i)

# Algebraic OLS properties (always hold with an intercept):
#   sum(uhat) == 0   and   mean(uhat) == 0
#   sum(x * uhat) == 0
#   Line passes through point of means: mean(y) == b0 + b1 * mean(x)

# Sum of Squares & R^2:
SST <- sum((y - mean(y))^2)     # Total variation in Y  [also (n - 1)*var(y)]
SSE <- sum((yhat - mean(y))^2)  # Explained variation in Y
SSR <- sum(uhat^2)              # Unexplained (residual) variation in Y
# Identity: SST = SSE + SSR

R2            <- SSE / SST      # Equivalent: 1 - (SSR / SST)
unexplained_Y <- SSR / SST      # Fraction of Y variation NOT explained by X (= 1 - R^2)

round(c(b0 = b0, b1 = b1, SST = SST, SSE = SSE, SSR = SSR, R2 = R2), 2)

# Solving for missing SST / SSE / SSR / R^2 from summary numbers (PS 6 #16-20):
# Given SST and R^2:
SST_in <- 302; R2_in <- 0.25
SSR_out <- SST_in * (1 - R2_in)
SSE_out <- SST_in * R2_in
round(c(SSR = SSR_out, SSE = SSE_out), 2)


# ------------------------------------------------------------------------------
# 5. FUNCTIONAL FORMS & PREDICTIONS (EXAM 2 / MASTER SCRIPT)
# ------------------------------------------------------------------------------
# 1) LEVEL-LEVEL:  y = b0 + b1*x
#    Delta_yhat = b1 * dx
#
# 2) LOG-LEVEL:    log(y) = b0 + b1*x
#    %Delta_yhat ≈ 100 * b1 * dx
#    Level prediction: yhat = exp(b0 + b1*x)
#
# 3) LEVEL-LOG:    y = b0 + b1*log(x)
#    Delta_yhat ≈ (b1 / 100) * pct_change_x
#
# 4) LOG-LOG:      log(y) = b0 + b1*log(x)
#    %Delta_yhat ≈ b1 * pct_change_x   (b1 = elasticity)
#    Level prediction: yhat = exp(b0 + b1*log(x))

# Quick functional form calculators:
b1 <- 0.045
dx <- 2
pct_x <- 10
round(c(
  level_level_dy   = b1 * dx,
  log_level_pct_dy = 100 * b1 * dx,
  level_log_dy     = (b1 / 100) * pct_x,
  log_log_pct_dy   = b1 * pct_x
), 2)


# ------------------------------------------------------------------------------
# 6. MULTIPLE REGRESSION, MLR.1-MLR.5 & OMITTED-VARIABLE BIAS (EXAM 2)
# ------------------------------------------------------------------------------
# Predicted value & ceteris paribus predicted change:
#   yhat       = b0 + b1*x1 + b2*x2 + b3*x3
#   delta_yhat = b1*dx1 + b2*dx2 + b3*dx3

# Key MLR Assumptions:
#   MLR.3 (No Perfect Collinearity): Fails if one IV is an exact linear combo of others
#     (e.g., expendA, expendB, totexpend = expendA + expendB; income in $ and $1000s;
#      or having K >= n, e.g., 5 IVs with 4 observations).
#   MLR.4 (Zero Conditional Mean, E[U | X1,...,Xk] = 0): Fails when an omitted variable
#     affects Y (beta2 != 0) AND is correlated with an included Xj (endogeneity).
#   MLR.5 (Homoskedasticity): Var(U | X1,...,Xk) = sigma^2 (constant error variance).

# Omitted-Variable Bias (OVB):
#   Short reg: Y ~ X1         (slope = b1_tilde)
#   Long reg:  Y ~ X1 + X2    (slopes = b1_hat, b2_hat)
#   Aux reg:   X2 ~ X1        (slope = delta1_tilde)
#
#   Formula: b1_tilde = b1_hat + b2_hat * delta1_tilde
#   Bias:    Bias(b1_tilde) = beta2 * delta1_tilde
#
#   Sign Table:
#     beta2 > 0 & Corr(X1, X2) > 0  =>  (+) * (+) = UPWARD (positive) bias
#     beta2 > 0 & Corr(X1, X2) < 0  =>  (+) * (-) = DOWNWARD (negative) bias
#     beta2 < 0 & Corr(X1, X2) > 0  =>  (-) * (+) = DOWNWARD (negative) bias
#     beta2 < 0 & Corr(X1, X2) < 0  =>  (-) * (-) = UPWARD (positive) bias
#   Zero bias if EITHER beta2 = 0 (X2 has no effect on Y) OR Corr(X1, X2) = 0.

beta2 <- -3.3; delta1_tilde <- -0.48
round(beta2 * delta1_tilde, 2)


# ------------------------------------------------------------------------------
# 7. STANDARD DATASET RECIPES (PS 7 & MASTER SCRIPT)
# ------------------------------------------------------------------------------
# data("wage1")
# reg_w <- lm(wage ~ educ, data = wage1)
# nrow(wage1)                       # sample size n
# b0 <- coef(reg_w)[1]              # intercept
# b1 <- coef(reg_w)[2]              # slope
# b0 + b1 * 14                      # predicted wage at educ = 14
# b1 * 2                            # predicted wage change for +2 years educ
# SSR <- sum(reg_w$residuals^2)     # sum of squared residuals
# summary(reg_w)$r.squared          # R^2
```[cite: 14, 15, 16]

Having both this **Exam 1 & 2 Foundations** script and the **Exam 3 / Days 20–26 Inference** script open side-by-side in RStudio covers every single problem type on your comprehensive final. Good luck tomorrow!