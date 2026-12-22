##### Chapter 6: Example - estimatingt equality of wines with regression trees and model trees -------------------

wine <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/Machine_Learning_with_R_code/chapter 6/whitewines.csv')
str(wine)
hist(wine$quality)
wine_train <- wine[1:3750, ]
wine_test  <- wine[3751:4898, ]
install.packages("rpart")
library('rpart')
m.rpart <- rpart(quality ~ ., data = wine_train)
m.rpart
install.packages('rpart.plot')
library(rpart.plot)
rpart.plot(m.rpart, digits = 3)
rpart.plot(m.rpart, digits = 4, fallen.leaves = TRUE,
           type = 3, extra =)
p.rpart <- predict(m.rpart, wine_test)
summary(p.rpart)
summary(wine_test$quality)
cor(p.rpart, wine_test$quality)
MAE <- function(actual, predicted) {
  mean(abs(actual - predicted))
}
MAE(p.rpart, wine_test$quality)
mean(wine_train$quality)
mean_abserror(5.87, wine_test$quality) # did not work
library(RWeka)
m.m5p <- M5P(quality ~ ., data = wine_train)
m.m5p
summary(m.m5p) # did not match text
p.m5p <- predict(m.m5p, wine_test)# did not match text
summary(p.m5p) # did not match text
cor(p.m5p, wine_test$quality) # did not match text
MAE( wine_test$quality, p.m5p) # did not match text

