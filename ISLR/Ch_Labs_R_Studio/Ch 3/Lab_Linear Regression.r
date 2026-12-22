library(MASS)
library(ISLR)

names(Boston)

lm.fit = lm(medv~lstat, data = Boston)

lm.fit

summary(lm.fit)

names(lm.fit)

lm.fit$coefficients

confint(lm.fit, level = 0.95)

summary(lm.fit)$coefficients

predict(lm.fit, data.frame(lstat=c(5,10,15)), interval = 'confidence')

predict(lm.fit, data.frame(lstat=c(5,10,15)), interval = 'prediction')

plot(lstat~medv, Boston)

plot(medv ~ lstat, data = Boston)
abline(lm.fit)

library(ggplot2)

ggplot(data = Boston, aes(x = lstat, y = medv)) +
  geom_point() + 
  geom_smooth(method = "lm") + 
  theme_bw()

plot(medv ~ lstat, data = Boston)
abline(lm.fit, lwd = 3)

plot(medv ~ lstat, data = Boston)
abline(lm.fit, lwd = 3, col = 'red')

plot(medv~lstat, Boston, col = 'red')

plot(medv~lstat,  data = Boston, pch = 20)

plot(medv~lstat,  data = Boston, pch = '+')

plot(1:20, 1:20, pch = 1:20)

ggplot(data = Boston, aes(x = lstat, y = medv)) +
  geom_point() +
  geom_smooth(method = "lm", color = "red") +
  theme_bw()


