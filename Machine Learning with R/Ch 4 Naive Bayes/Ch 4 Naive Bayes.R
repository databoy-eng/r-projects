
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


