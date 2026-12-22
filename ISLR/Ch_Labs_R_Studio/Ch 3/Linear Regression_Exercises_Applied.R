Chapter 3: Linear Regression: Exercises: Applied
================================================
  
  8a.

Auto = read.csv('file:///C:/Users/Manny/Desktop/Auto.csv', header=T, na.strings="?")
Auto = na.omit(Auto)
summary(Auto)
attach(Auto)
lm.fit = lm(mpg ~ horsepower)
summary(lm.fit)

mean(mpg, na.rm=T)
4.906/mean(mpg, na.rm=T) * 100.0
summary(lm.fit)$r.sq
summary(lm.fit)$r.sq * 100.0
predict(lm.fit, data.frame(horsepower=c(98)), interval="confidence")
predict(lm.fit, data.frame(horsepower=c(98)), interval="prediction")
plot(horsepower, mpg)
abline(lm.fit)
pairs(Auto(1:8))
Auto[c(1,8)]
pairs(Auto)
Auto[-c(name)]
pairs[-c(1,1:8)]
library(dplyr)
cor(subset(Auto, select=-name))
lm.fit1 = lm(mpg~.-name, data=Auto)
summary(lm.fit1)
-c(-name, data=Auto)
Auto = c(-name)
Auto1 = c(-name, data=Auto))
lm.fit1 = lm(mpg~.-name, data=Auto)
summary(lm.fit1)
coefficients(lm.fit1)["year"]



plot(lm.fit1)
plot(coefficients(lm.fit1)["year"])
year
plot(year)
year
par(mfrow=c(2,2))
plot(lm.fit1)
plot(predict(lm.fit1), rstudent(lm.fit1))
lm.fit2 = lm(mpg~cylinders*displacement+displacement*weight)
summary(lm.fit2)


lm.fit3 = lm(mpg~log(weight)+sqrt(horsepower)+acceleration+I(acceleration^2))
summary(lm.fit3)
par(mfrow=c(2,2))
plot(lm.fit3)
plot(predict(lm.fit3), rstudent(lm.fit3))
log(mpg)
lm.fit2<-lm(log(mpg)~cylinders+displacement+horsepower+weight+acceleration+year+origin,data=Auto)
summary(lm.fit2)
par(mfrow=c(2,2)) 
plot(lm.fit2)
plot(predict(lm.fit2),rstudent(lm.fit2))

lm.fit2<-lm(log(mpg)
            