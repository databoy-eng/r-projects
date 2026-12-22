##### Chapter 6: Regression Methods -------------------

#### Part 1: Linear Regression -------------------

## Understanding regression ----
## Example: Space Shuttle Launch Data ----
launch <- read.csv("file:///C:/Users/Manny/Desktop/Machine Learning with R/ML_with_R_code/chapter 6/challenger.csv")

# estimating beta manually
b <- cov(launch$temperature, launch$distress_ct) /
  var(launch$temperature)
b

# estimate alpha using the mean funciton manually
a <- mean(launch$distress_ct) - b * mean(launch$temperature)
a

# calculating the correlation between the launch temp & the number of 0-rings failures
r <- cov(launch$temperature, launch$distress_ct) / (sd(launch$temperature) * sd(launch$distress_ct))
r
cor(launch$temperature, launch$distress_ct)

# creating a simple regression
reg <- function(y, x) {
  x <- as.matrix(x)
  x <- cbind(Intercept = 1, x)
  solve(t(x) %*% x) %*% t(x) %*% y
}

# examine the launch data
str(launch)

# test regression model with simple linear regression
reg(y = launch$distress_ct, x = launch[3])

# use regression model with multiple regression
reg(y = launch$distress_ct, x = launch[3:5])







