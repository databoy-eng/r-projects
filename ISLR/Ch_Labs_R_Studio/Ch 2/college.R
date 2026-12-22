college <- read.csv('file:///C:/Users/Manny/Desktop/College.csv', stringsAsFactors = FALSE)
fix(college)
college=college[,-1]
fix(college)
summary(college)
pairs(college[,1:10])


library(ISLR)
data("College")
summary(college)
pairs(College[,1:10])
par(mfrow=c(4,4), mar=c(2,2,1,0))
for (i in 2:17)
  boxplot(College[, i]~College[,1], xlab = "", main=colnames(College)[i])  
Elite <- rep('No', nrow(College))
Elite[College$Top10perc>50]='Yes'
Elite=as.factor(Elite)
summary(Elite)
summary(College[, c("Top10perc", "Elite")])
plot(College$Outstate, College$Private)
boxplot(Outstate ~ Elite, data=College)
