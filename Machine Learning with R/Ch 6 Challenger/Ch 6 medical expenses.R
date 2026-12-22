##### Chapter 6: Medical Expenses -------------------

#### Part 1: Insurance -------------------

## Understanding insurance ----
## Example: Pedicting Medical Expenses ----
insurance <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/Machine_Learning_with_R_code/chapter 6/insurance.csv')
str(insurance)

summary(insurance$age + insurance$sex)
summary(insurance$charges)
hist(insurance$charges)
table(insurance$region)
cor(insurance[c('age', 'bmi', 'children', 'charges')])
pairs(insurance[c('age', 'bmi', 'children', 'charges')])
pairs(insurance[c('age', 'bmi', 'children', 'charges')])      
install.packages('psych')
library(psych)
pairs.panels(insurance[c('age', 'bmi', 'children', 'charges')])      
ins_model <- lm(charges ~ age + children + bmi + sex + smoker + region, data = insurance)
ins_model <- lm(charges ~ ., data = insurance)
ins_model
summary(ins_model)
insurance$age2 <- insurance$age^2
insurance$bmi30 <- ifelse(insurance$bmi >= 30, 1, 0)
ins_model2 <- lm(charges ~ age + age2 + children + bmi + sex + 
                 bmi30*smoker + region, data = insurance)
summary(ins_model2)
tee <- c(1, 1, 1, 2, 2, 3, 4, 5, 5, 6, 6, 7, 7, 7, 7)
at1 <- c(1, 1, 1, 2, 2, 3, 4, 5, 5)
at2 <- c( 6, 6, 7, 7, 7, 7)
bt1 <- c(1, 1, 1, 2, 2, 3, 4)
bt2 <- c( 5, 5, 6, 6, 7, 7, 7, 7)
sdr_a <- sd(tee) - (length(at1) / length(tee) * sd(at1) +
                      length(at2) / length(tee) * sd(at2))
sdr_b <- sd(tee) - (length(bt1) / length(tee) * sd(bt1) +
                      length(bt2) / length(tee) * sd(bt2))
sdr_a
sdr_b


