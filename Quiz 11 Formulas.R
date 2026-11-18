# 1 - under MLR1-6, (Bjhat - Bj) / sd(Bjhat) has a N(0,1) distribution, but (Bjhat - Bj) / se(Bjhat) has a t distribution. Why?
# standard error replaces the unknown sigma with the estimate, sigmahat, which varies from sample to sample

# 3 - multiple regression with K = 3 IVs estimated on n = 169 observations. How many degrees of freedom?
n <- 169
K <- 3
df <- n - K - 1
df

# 4 - estimate is Bjhat = 2.35 with se(Bjhat) = 0.71. Find t-statistic for Ho : Bj = 0 -- hint: t = Bjhat / se(Bjhat), same sign as Bjhat
bjhat <- 2.35
sebjhat <- 0.71
bjhat / sebjhat

# 7 - you test Ho : Bj = 0 against H1 : Bj > 0 at 5% level w/ df = 25, so c = 1.71. The t-statistic is t = 1.52, what do you conclude? 
# fail to reject Ho, because t < c

# 14 - for bwght, you want to test Ho : Bcigs = 0 against H1 : Bcigs < 0 at 1% level. Find t-statistic for cigs
data(bwght)
reg <- lm(bwght ~ cigs + faminc, data = bwght)
summary(reg)$coefficients
s[2, 3]

# 17 - regression of number of hours a student studies per week measured in percent (40 means 40%), has slope 0.224. If aid share were measured as decimal instead (so 0.40 means 40%), what would slope be?
0.224 * 100

# 20 - for hprice1, what is predicted price of 2000 sq ft. house with 3 bedrooms (in thousands of dollars). 
data("hprice1")
reg <- lm(log(price) ~ log(sqrft) + bdrms, data = hprice1)
summary(reg)
data <- data.frame(sqrft = 2000, bdrms = 3)
exp(predict(reg, data))