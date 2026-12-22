##### Chapter 5: Classification using Decision Trees and Rules -------------------

## C5.0 algorithm uses entropy for measuring purity-choosing the best split ----

# e.g. calculate entropy of a two-class segment
-0.60 * log2(0.60) - 0.40 * log2(0.40)

curve(-x * log2(x) - (1 - x) * log2(1 - x),
      col = "red", xlab = "x", ylab = "Entropy", lwd = 4)
## Step 1: Collecting data ----
## Step 2: Exploring and preparing the data ----
## Identifying Risky Bank Loans ----
# import the data
credit <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/credit.csv', TRUE)
str(credit)

# look at a couple of table output features of loans that seem likely to predict a default
table(credit$checking_balance)
table(credit$savings_balance)

# review features of the loan
summary(credit$months_loan_duration)
summary(credit$amount)

# default on loan results
table(credit$default)

## Data preparation 
# create a random sample for training and test data
# use set.seed to use the same random number sequence as the tutorial

set.seed(12345)
credit_rand <- credit[order(runif(1000)),]

# confirming we have the same data frame sorted differently
summary(credit$amount)
summary(credit_rand$amount)

# examining the first few values with the head function
head(credit$amount)
head(credit_rand$amount)

# split into training & test data frames
credit_train <- credit_rand[1:900, ]
credit_test  <- credit_rand[901:1000, ]
 
# check the proportion of class variable
prop.table(table(credit_train$default))
prop.table(table(credit_test$default))

## Step 3: Training a model on the data ----
# build the simplest decision tree
# use C5.algorithm

install.packages('C50')
library(C50)
credit_model <- C5.0(credit_train[-17], as.factor(credit_train$default))

# basic data about the tree
credit_model

# display decustuibs
summary(credit_model)

## Step 4: Evaluating model performance ----
# create a factor vector of predictions on test data
credit_pred <- predict(credit_model, credit_test)
library(gmodels)

# cross tabulation of predicted versus actual classes
CrossTable(credit_test$default, credit_pred,
           prop.chisq = FALSE, prop.c = FALSE, prop.r = FALSE,
           dnn = c('actual default', 'predicted default'))

## Step 5: Improving model performance ----
# adding adaptive boosting to improve the accuaracy by adding additional 'trials' parameter
# boosted decision tree with 10 trials
credit_boost10 <- C5.0(credit_train[-17], as.factor(credit_train$default),trials = 10)

credit_boost10
summary(credit_boost10)

credit_boost10_pred10 <- predict(credit_boost10, credit_test)
CrossTable(credit_test$default, credit_boost10, credit_test,
           prop.chisq = FALSE, prop.c = FALSE, prop.r = FALSE,
           dnn = c('actual default', 'predicted default'))

CrossTable(credit_test$default, credit_boost10_pred10,
           prop.chisq = FALSE, prop.c = FALSE, prop.r = FALSE,
           dnn = c('actual default', 'predicted default'))

## Making some mistakes more costly than others
# assigning penalties for different types of errors

# build the matrix
error_cost <- matrix(c(0,1,4,0), nrow = 2)
error_cost

# apply the cost matrix 
credit_cost <- C5.0(credit_train[-17], as.factor(credit_train$default), costs = error_cost)
credit_cost_pred <- predict(credit_cost, credit_test)
CrossTable(credit_test$default, credit_cost_pred,
           prop.chisq = FALSE, prop.c = FALSE, prop.r = FALSE,
           dnn = c('actual default', 'predicted default'))






