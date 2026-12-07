# 1 - what is p-value of test of Ho : Bj = 0
## smallest significance level alpha at which we would reject Ho 

# 2 - two-sided p-value for Ho : Bj = 0 is p = 0.2. what do you conclude? 
## reject Ho at the 5% level, but not at the 1% level

# 4 - in any regression, how does 99% confidence interval for Bj compare with 95% confidence interval? 
## it is wider because c = qt(0.995, df) is larger than qt(0.975, df)

# 5 - two sided p-value for Ho : Bj = 0 is p = 0.03. does 0 lie in the 95% confidence interval for Bj? in 99% CI?
## 0 is not in the 95% confidence interval, but it is in the 99% interval

# 6 - estimate is Bjhat = 0.17 with se(bjhat) = 1.15 from a regression with df = 10. find the upper bound of the 95% interval for Bj
bjhat <- 0.17
sebjhat <- 1.15
df <- 10
c_val <- qt(0.975, df = df)
upper_bound <- bjhat + c_val * sebjhat
upper_bound

# 7 - 95% confidence interval for Bjhat is [-0.30, 0.10]. which conclusions about two-sided tests at the 5% level are correct?
## fail to reject Ho : Bj = 0; reject Ho : Bj= 0.2

# 8 - the 99% confidence interval for Bj is [-0.05, 0.40]. which conclusion about Ho : Bj = 0 against H1 : Bj /= 0 follows from this interval? 
## fail to reject Ho at the 1% level

# 9 - find the two-sided p-value for Ho : Blog(mktval) = 0 
data("ceosal2")
reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
summary(reg)$coefficients
p_val <- summary(reg)$coefficients["log(mktval)", "Pr(>|t|)"]
p_val

# 10 - using problem 9, what do you conclude about Ho : Blog(mktval) = 0 against a two-sided alternative?
## reject at the 5% level but not at the 1% level

# 11 - what does the 99% confidence interval for Blog(mktval) say about Ho : Blog(mktval) = 0 
## 0 is in the interval: fail to reject Ho at the 1% level which matches problem 10 

# 12 - in the same regression as 10, Blog(sales) is elasticity of salary with respect to sales. find t-statistic for Ho : Blog(sales) = 0.2
coef_table <- summary(reg)$coefficients
b_sales <- coef_table["log(sales)", "Estimate"]
se_sales <- coef_table["log(sales)", "Std. Error"]
t_stat <- (b_sales - 0.2) / se_sales
t_stat

# 13 - find the two-sided p-value for the test in problem 12
p_val <- 2 * (1 - pt(abs(t_stat), df = reg$df.residual))
p_val

# 14 - find the lower bound of the 95% confidence interval for Blog(sales)
ci_95 <- confint(reg, level = 0.95)
ci_95["log(sales)", ]
