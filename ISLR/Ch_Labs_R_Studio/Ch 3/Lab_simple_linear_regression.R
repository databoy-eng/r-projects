library(MASS)
library(ISLR)

# Simple Linear Regression
# lm(y~x,data=)

fix(Boston)
names(Boston)
lm.fit=lm(medv~lstat, data=Boston)
lm.fit
summary(lm.fit)
lm.fit$coefficients
coef(lm.fit)
names(lm.fit)
confint(lm.fit)
predict(lm.fit,data.frame(lstat=c(5,10,15)), interval = 'confidence')
predict(lm.fit,data.frame(lstat=c(5,10,15)), interval = 'prediction')
plot(lstat~medv, data = Boston)
abline(lm.fit)







