## identifyinng poisonous mushroom with rule learners
# Step 1 collecting data
UCI machine Learning REpositiory http://archive.ics.uci.edu/ml/datasets/Mushrom

# Step 2 - exploring and preparing data


mushrooms <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/ML_with_R_code/chapter 5/mushrooms.csv', stringsAsFactors = TRUE)


str(mushrooms)
mushrooms$veil.type <- NULL
table(mushrooms$type)

# Step - 3 training a model on the data
install.packages('RWeka')
library(RWeka)

mushroom_1R <- OneR(type ~ ., data = mushrooms)
mushroom_1R
summary(mushroom_1R)

mushroom_JRip <- JRip(type ~ ., data = mushrooms)
mushroom_JRip


