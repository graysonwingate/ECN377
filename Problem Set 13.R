# 1 - under MLR1-6, (Bjhat - Bj) / sd(Bjhat) has a N(0,1) distribution, but (Bjhat - Bj) / se(Bjhat) has a t distribution. Why?
# standard error replaces the unknown sigma with the estimate, sigmahat, which varies from sample to sample

# 2 - what happens as n grows (B1hat unbiased and standard deviation shrinks as n grows. t-statistic divides by standard error)
# histogram of B1hat concentrated around the true B1, which histogram of t kept its width and looked more and more like N(0,1)

# 3 - multiple regression with K = 3 IVs estimated on n = 169 observations. How many degrees of freedom?
n <- 169
K <- 3
df <- n - K - 1
df

# 4 - estimate is Bjhat = 2.35 with se(Bjhat) = 0.71. Find t-statistic for Ho : Bj = 0 -- hint: t = Bjhat / se(Bjhat), same sign as Bjhat
bjhat <- 2.35
sebjhat <- 0.71
bjhat / sebjhat

# 5 - for wage1, find the t-statistic for tenure by dividing its estimate by its standard error -- hint: s <- summary(reg)$coefficients is table w/ one row per coefficient (intercept, educ, exper, tenure), Column1 is estimate and column2 is standard error
data("wage1")
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
s[4, 1] / s[4, 2]

# 6 - for test of Ho : Bj = 0 against H1 : Bj > 0 at the 5% level with df = 27, find critical value
qt(0.95, df = 27)

# 7 - you test Ho : Bj = 0 against H1 : Bj > 0 at 5% level w/ df = 25, so c = 1.71. The t-statistic is t = 1.52, what do you conclude? 
# fail to reject Ho, because t < c

# 8 - for test of Ho : Bj = 0 against H1 : Bj < 0 at 5% level with df = 36, find critical value
qt(0.05, df = 36)

# 9 - you test Ho : Bj = 0 against H1 : Bj < 0 at 5% level w/ df = 30, so c = -1.70. two researchers w/ different samples get t = -2.10 and t = -1.20, what do you conclude?
# Reject Ho when t = -2.10 (t < c); fail to reject when t = -1.20 (t > c)

# 10 - what does a significance level of alpha = 0.05 mean?
# If Ho is true, there's a 5% chance that the test rejects it

# 11 - You want to test Ho : Broe = 0 against H1 : Broe > 0, find t-statistic for roe
data("ceosal1")
reg <- lm(log(salary) ~ log(sales) + roe, data = ceosal1)
summary(reg)$coefficients

# 12 - For test in problem 11, find the critical value c at 5% level using df = n - K - 1
n <- nrow(ceosal1)
K <- 2
df <- n - K - 1
df
qt(0.95, df = 206)

# 13 - using problems 11 and 12, what do you conclude at 5% level?
# since 4.52 > 1.65, reject Ho at 5% significance level because higher roe is associated with higher salary, holding sales fixed

# 14 - for bwght, you want to test Ho : Bcigs = 0 against H1 : Bcigs < 0 at 1% level. Find t-statistic for cigs
data(bwght)
reg <- lm(bwght ~ cigs + faminc, data = bwght)
summary(reg)$coefficients
s[2, 3]

# 15 - for bwght problem 14, find critical value at 1% level using df = n - K - 1
n <- nrow(bwght)
K <- 2
df <- n - K - 1
df
qt(0.01, df = 1385)

# 16 using problems 14 and 15, what do you conclude at 1% level?
# since -5.06 < -2.33 (t < c), reject Ho; more cigarettes per day associated w/ lower birth weight, holding faminc fixed

# 17 - regression of number of hours a student studies per week measured in percent (40 means 40%), has slope 0.224. If aid share were measured as decimal instead (so 0.40 means 40%), what would slope be?
0.224 * 100

# 18 - under MLR1-5, reg has sd(B1hat) = 1.84. if sample were approx. 4 times as large, with SST1 4 times as large and R1^2 unchanged, what would sd(B1hat) be?
1.84 / sqrt(4)

# 19 - for wage1, with Xj = tenure, find Rj^2, the R^2 that enters se(Bjhat) = sigmahat / sqrt(SSTj(1 - Rj^2))
data("wage1")
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
aux <- lm(tenure ~ educ + exper, data = wage1)
summary(aux)$r.squared

# 20 - for hprice1, what is predicted price of 2000 sq ft. house with 3 bedrooms (in thousands of dollars). 
data("hprice1")
reg <- lm(log(price) ~ log(sqrft) + bdrms, data = hprice1)
summary(reg)
data <- data.frame(sqrft = 2000, bdrms = 3)
exp(predict(reg, data))

# 21 - in population, score = B0 + B1hours + B2job + U, where hours is weekly study hours, job is weekly hours at paid job, and B2 = -3.3. omit job and regress score on hours alone. Slope from regressing job on hours is deltatilde1 = -0.48. what is Bias(B1tilde)
-3.3 * -0.48

# 22 - in score = B0 + B1hours + U, ability is part of U. more able students study more hours (positive but not perfect correlation). which statements are correct?
# MLR4 fails, because ability is in U and moves with hours, so E[U | hours] does not = 0 