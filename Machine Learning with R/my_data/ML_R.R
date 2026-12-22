# Machine Learning with R 

install.packages('RWeka')
library('RWeka')


subject_name <- c('John Doe', 'Jane Doe','Steve Graves')
temperature <- c(98.1,98.6,101.4)
flu_status <- c(FALSE,FALSE,TRUE)

temperature[2]
temperature[2:3]
temperature[-2]
temperature[c(TRUE,TRUE,FALSE)]

gender <- factor(c('MALE', 'FEMALE', "MALE"))            
gender
blood <- factor(c("O","AB","A"),
                levels = c("A","B","AB","O"))

blood

subject_name[1]
[1] "John Doe"
flu_status[1]


subject_name <- c('John Doe', 'Jane Doe','Steve Graves')
temperature <- c(98.1,98.6,101.4)
flu_status <- c(FALSE,FALSE,TRUE)
gender <- factor(c('MALE', 'FEMALE', "MALE"))

subject_name temperature flu_status gender
1     John Doe        98.1      FALSE   MALE
2     Jane Doe        98.6      FALSE FEMALE
3 Steve Graves       101.4       TRUE   MALE



subject_name[1]
subject1 <- list(fullname = subject_name[1],
                temperature = temperature[1],
                flu_status = flu_status[1],
                gender = gender[1],
                blood = blood[1])

subject1
subject2
subject1$temperature

pt_data <- data.frame(subject_name, temperature, flu_status, gender, blood, stringsAsFactors = FALSE)
pt_data
pt_data$subject_name
pt_data$temperature
pt_data[c("temperature", "subject_name")]
pt_data[2,3]
pt_data[1:3]
pt_data[,3]
pt_data[,1]
pt_data[,]

subject_name <- c('John Doe', 'Jane Doe','Steve Graves')
temperature <- c(98.1,98.6,101.4)
flu_status <- c(FALSE,FALSE,TRUE)
gender <- factor(c('MALE', 'FEMALE', "MALE"))

subject_name temperature flu_status gender
1     John Doe        98.1      FALSE   MALE
2     Jane Doe        98.6      FALSE FEMALE
3 Steve Graves       101.4       TRUE   MALE

m <- matrix(c('a','b','c','d'), nrow = 2)
m

m <- matrix(c('a','b','c','d'), nrow = 2, ncol = 2)
m

m <- matrix(c('a','b','c','d'), nrow = 4)
m
m <- matrix(c('a','b','c','d'), nrow = 2)
m

m <- matrix(c('a','b','c','d'), ncol = 2)
m
m <- matrix(c('a','b','c','d','e','f'), ncol = 2)
m
m <- matrix(c('a','b','c','d','e','f'), nrow = 2)
m
m[1, ]
m

m <- matrix(c('a','b','c','d','e','f'), ncol = 2)
m

load("mydata.RData")

save(x,y,z, file = "mydata.RData")

pt_data <- read.csv("pt_data.csv",stringsAsFactors = FALSE)
write.csv(pt_data, file = "pt_data.csv")
pt_data

install.packages("RODBC")
library(RODBC)
mydb <- odbcConnect("my_dsn")
mydb <- odbcConnect("my_dsn", uid = "my_username"
  pwd = "my_password")

patient_query <- "select * from patient_data where alive = 1"
patient_data <- sqlQuery(channel = mydb, query = patient_query, stringsAsFactors = FALSE)


usedcars <- read.csv("usedcars.csv", stringsAsFactors = FALSE)

Cars Dataset - usedcars.csv


install.packages("ggplot2")
library("ggplot2")
-------------------------------------------------------------------------------------------------------------------------------------------------------------

usedcars <- read.csv("file:///C:/Users/Manny/Desktop/usedcars.csv", stringsAsFactors = FALSE)

usedcars <- read.csv("file:///C:/Users/Manny/Desktop/usedcars.csv")
usedcars
head(usedcars)

str(usedcars)

summary(usedcars$year)
summary(usedcars[c('price','mileage')])

(36000 + 44000 + 56000) /3
mean(c(36000, 44000, 56000))
min(36000, 44000, 56000)
max(36000, 44000, 56000)
range(36000, 44000, 56000)
diff(36000, 44000, 56000)
diff(range(36000, 44000, 56000))
range(usedcars$price)
year(usedcars$price)
min(usedcars$year)
max(usedcars$year)
range(usedcars$year)
diff(range(usedcars$price))
boxplot(usedcars$price, main='Boxplot of Used Car Prices',
      ylab('Price ($)')
boxplot(usedcars$price, main="Boxplot of Used Car Prices",
              ylab("Price ($)")      
        
        boxplot(usedcars$price, main='Boxplot of Used Car Mileage',
                ylab('Odometer (mi.)')

hist(usedcars$price, main='Histogram of Used Car Prices',
      ylab('Price ($)')

     hist(usedcars$price, main='Histogram of Used Car Prices',
          ylab('Price ($)')

 var(usedcars$price)         
sd(usedcars$price)          
var(usedcars$mileage)          
sd(usedcars$mileage)
mean(usedcars$price)
min(usedcars$year)
12962-9840
16804-12962
12962-341
12932*34.1
(12932*34.1)-12932
12962/2     
6481/2
9840+3240

table(usedcars$year)
table(usedcars$model)
table(usedcars$color)
model_table <- table(usedcars$model)
prop.table(model_table)

color_table <- table(usedcars$color)
color_pct <- prop.table(color_table * 100)
round(color_pct, digits = 1)

plot(x = usedcars$mileage, y = usedcars$price,
     main = 'Scatterplot of Price vs Mileage',
     xlab = 'Used Car Odometer (mi.)',
     ylab = 'Used Car Price ($)')

install.packages('gmodels')
library(gmodels)
usedcars$conservative <- usedcars$color %in% c('black', 'Gray', 'Silver', 'White')
table(usedcars$conservative)
CrossTable(x = usedcars$model, y = usedcars$conservative)

# Example
usedcars <- read.csv("file:///C:/Users/Manny/Desktop/usedcars.csv")
usedcars <- read.csv("file:///C:/Users/Manny/Desktop/usedcars.csv", stringsAsFactors = FALSE)
-----------------------------------------------------------------------------------------------------------------------------------------------------------

str(wbcd)
head(wbcd, 3)
str(wbcd)

wbcd <- wbcd [-1]
table(wbcd$diagnosis)
wbcd$diagnosis <- factor(wbcd$diagnosis, levels = c('B', 'M'),
                         labels = c('Benign', 'Malignant'))
-------------------------------------------------------------------------------------------------------------------------------------
wbcd <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/wisc_bc_data.csv', stringsAsFactors = FALSE)
wbcd <- wbcd [-1]
table(wbcd$diagnosis)
wbcd$diagnosis <- factor(wbcd$diagnosis, levels = c('B', 'M'),
                         labels = c('Benign', 'Malignant'))
round(prop.table(table(wbcd$diagnosis)) * 100, digits = 1)

summary(wbcd[c('radius_mean','area_mean','smoothness_mean')])
normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}

normalize(c(1,2,3,4,5))
normalize(c(10,20,30,40,50))
wbcd_n <- as.data.frame(lapply(wbcd[4:31], normalize))

_____________________________________________________________________________________________________________________________________________________________________________

##### Chapter 3: Classification using Nearest Neighbors --------------------

## Example: Classifying Cancer Samples ----
## Step 2: Exploring and preparing the data ---- 

# import the CSV file
wbcd <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/wisc_bc_data.csv', stringsAsFactors = FALSE)

wbcd <- read.csv('file:///C:/Users/Manny/Desktop/W/wisc_bc_data.csv', stringsAsFactors = FALSE)

# examine the structure of the wbcd data frame
str(wbcd)

# drop the id feature
wbcd <- wbcd[-1]

# table of diagnosis
table(wbcd$diagnosis)

# recode diagnosis as a factor
wbcd$diagnosis <- factor(wbcd$diagnosis, levels = c("B", "M"),
                         labels = c("Benign", "Malignant"))

# table or proportions with more informative labels
round(prop.table(table(wbcd$diagnosis)) * 100, digits = 1)

# summarize three numeric features
summary(wbcd[c("radius_mean", "area_mean", "smoothness_mean")])

# create normalization function
normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}

# test normalization function - result should be identical
normalize(c(1, 2, 3, 4, 5))
normalize(c(10, 20, 30, 40, 50))

# normalize the wbcd data
wbcd_n <- as.data.frame(lapply(wbcd[4:31], normalize))

# confirm that normalization worked
summary(wbcd_n$area_mean)

# create training and test data
wbcd_train <- wbcd_n[1:469, ]
wbcd_test <- wbcd_n[470:569, ]

# create labels for training and test data

wbcd_train_labels <- wbcd[1:469, 1]
wbcd_test_labels <- wbcd[470:569, 1]

## Step 3: Training a model on the data ----

# load the "class" library
library(class)

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test,
                      cl = wbcd_train_labels, k = 21)

## Step 4: Evaluating model performance ----

# load the "gmodels" library
library(gmodels)

# Create the cross tabulation of predicted vs. actual
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred,
           prop.chisq = FALSE)

## Step 5: Improving model performance ----

# use the scale() function to z-score standardize a data frame
wbcd_z <- as.data.frame(scale(wbcd[-1]))

# confirm that the transformation was applied correctly
summary(wbcd_z$area_mean)

# create training and test datasets
wbcd_train <- wbcd_z[1:469, ]
wbcd_test <- wbcd_z[470:569, ]
wbcd_train_labels <- wbcd_z[1:469, 1]
wbcd_test_labels <- wbcd_z[470:569, 1]

# re-classify test cases
wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test,
            
# Create the cross tabulation of predicted vs. actual
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred,
           prop.chisq = FALSE)          cl = wbcd_train_labels, k = 21)


# try several different values of k
wbcd_train <- wbcd_n[1:469, ]
wbcd_test <- wbcd_n[470:569, ]

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test, cl = wbcd_train_labels, k=1)
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred, prop.chisq=FALSE)

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test, cl = wbcd_train_labels, k=5)
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred, prop.chisq=FALSE)

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test, cl = wbcd_train_labels, k=11)
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred, prop.chisq=FALSE)

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test, cl = wbcd_train_labels, k=15)
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred, prop.chisq=FALSE)

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test, cl = wbcd_train_labels, k=21)
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred, prop.chisq=FALSE)

wbcd_test_pred <- knn(train = wbcd_train, test = wbcd_test, cl = wbcd_train_labels, k=27)
CrossTable(x = wbcd_test_labels, y = wbcd_test_pred, prop.chisq=FALSE)
___________________________________________________________________________________________________________________________________________________________

##### Chapter 4: Classification using Naive Bayes

## Step 1: Collecting data
# Collection at http://www.dt.fee.unicamp.br/~tiago/smsspamcollection/.

## Step 2: Exploring and preparing data
# import the csv file
sms_raw <- read.csv('file:///C:/Users/Manny/Desktop/Machine Learning with R/sms_spam.csv', stringsAsFactors = FALSE)

# examine the structure of the sms_raw data frame
str(sms_raw)

# convert spam/ham to a factor
sms_raw <- factor(sms_raw$type)

# examine the type variable with str and table functions
str(sms_raw)
table(sms_raw)


### Data preparationn - processing text data for analysis

## install tm text mnining package
install.packages('tm')
library(tm)

# build a corpus using the text mining (tm) package
sms_corpus <- Corpus(VectorSource(sms_raw$text))

# examine smscorpus
print(sms_corpus)

# clean up the corpus using tm_map()
corpus_clean <- tm_map(sms_corpus, tolower)

corpus_clean <- tm_map(corpus_clean, removeNumbers) # remove numbers
corpus_clean <- tm_map(corpus_clean, removeWords, stopwords()) # remove stop words
corpus_clean <- tm_map(corpus_clean, removePunctuation) # remove punctuation
corpus_clean <- tm_map(corpus_clean, stripWhitespace) # remove whitespace

# create a document-term sparse matrix
sms_dtm <- DocumentTermMatrix(corpus_clean)

## Data prepartion - creating training and test datasets

# spliting the raw training & test
sms_raw_train <- sms_raw[1:4181]
sms_raw_test  <- sms_raw[4170:5574]

# spliting the dtm training & test
sms_dtm_train <- corpus_clean[1:4181]
sms_dtm_test <- corpus_clean[4182:5574]

# splitting corpus training & test
sms_corpus_train <- corpus_clean[1:4181]
sms_corpus_test <- corpus_clean[4182:5574]

# compare th eproportion of spam in the training & test data frames
prop.table(table(sms_raw_train))
prop.table(table(sms_raw_test))
 
# word cloud visualization
install.packages('wordcloud')
library(wordcloud)
wordcloud(sms_corpus_clean, min.freq = 50, random.order = FALSE)

# subset the training data into spam and ham groups
spam <- subset(sms_raw, type == "spam")
ham  <- subset(sms_raw, type == "ham")

wordcloud(spam$text, max.words = 40, scale = c(3, 0.5))
wordcloud(ham$text, max.words = 40, scale = c(3, 0.5))

sms_dtm_freq_train <- removeSparseTerms(sms_dtm_train, 0.999)
sms_dtm_freq_train

# indicator features for frequent words
findFreqTerms(sms_dtm_train, 5)

# save list of frequent terms for later in Dictionary function
sms_dict <- Dictionary(findFreqTerms(sms_dict, 5))

# limit training & test matixes to only words in preceding dictionary
sms_train <- DocumentTermMatrix(sms_corpus_train,
                                list(dictinary = sms_dict))
sms_train <- DocumentTermMatrix(sms_corpus_train,
                                list(dictinary = sms_dict))

# convert to factor variable that indicates yes or no
convert_counts <- function(x) {
  x <- ifelse(x > 0, 1, 0)
  x <- factor(x, levels = c(0,1), labels = c(""No"", ""Yes""))
  return(x)
}
  
# apply() convert_counts() to columns of train/test data
sms_train <- apply(sms_dtm_freq_train, MARGIN = 2, convert_counts)
sms_test  <- apply(sms_dtm_freq_test, MARGIN = 2, convert_counts)

## Step 3 - training a model on the data

install.packages('elo71')
library(elo71)

# naive Bayes classification syntax
sms_classifier <- naiveBayes(sms_train, sms_raw_train$type)

## Step 4 - evalluatin model performance

# generate & compare predictions to the true values
sms_test_pred <- predict(sms_test_pred, sms_raw_test$type)

# compare the predicted values to the actual values
library(gmodels)
CrossTable(sms_test_pred, sms_raw_test$type,
           prop.chisq = FALSE, prop.t = FALSE,
           dnn = c('predicted','actual')

# build a naive Bayes model & set laplace = 1
sms_classifier2 <- naiveBayes(sms_classifier2, sms_train$type,
                              laplace = 1)
# make predicitons
sms_test_pred2 <- predict(sms_classifier2, sms_test)

# finally compare the predicted classes to the actual classfications using a cross tabulation
CrossTable(sms_test_pred, sms_raw_test$type,
           prop.t = FALSE, prop.r = FALSE,
           dnn = c('predicted', 'actual'))


