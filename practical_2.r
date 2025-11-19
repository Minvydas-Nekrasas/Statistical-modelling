library(haven)
setwd("C:\\Users\\minvy\\OneDrive\\Desktop\\ERASMUS\\Statistical modelling")
data <-read_dta("hypdrug.dta")

install.packages("scatterplot3d")
library(scatterplot3d)

scatterplot3d(data$x1, data$x2, data$y,
              xlab = "x1", ylab = "x2", zlab = "y",
              main = "3D Scatter Plot",
              pch = 19, color = "blue")
b = lm(y~x1, data = data); summary(b)
plot(data$x1, data$y)
abline(b)
c = lm(y~x2, data); summary(c)
plot(data$x2, data$y)
abline(c)

a = lm(y~x1+x2, data)
summary(a) #t-test are in summary Pr(>|t|)
#23.0107+23.6386*x1-0.7147*x2
#4.
hist(residuals(a))
confint(a) #confidence intervals (they both dont include 0, so they are relevant)
plot(a)
plot(a, 4) #cook's distance
# R-squared only explains 20% of individual variation
23.0107+23.6386*2-0.7147*80
new <- data.frame(x1 = c(2), x2 = c(80))
predict(a, newdata = new, interval = "prediction")

cor(data[,c(1,2,3)]) # simple correlation
#install.packages("ppcor") for partial correlation
library(ppcor)
pcor(data[,c(1,2,3)])

# Exercise 2
library(readxl)
dataxl <- read_excel("BodyFat.xlsx")
a1 = lm(Fat~triceps, data = dataxl); summary(a1)
a2 = lm(Fat~thight, data = dataxl); summary(a2)
a3 = lm(Fat~midarm, data = dataxl); summary(a3)
plot(dataxl$triceps, dataxl$Fat)
abline(a1)

plot(dataxl$thight, dataxl$Fat)
abline(a2)

plot(dataxl$midarm, dataxl$Fat)
abline(a3)

am = lm(Fat~triceps+thight+midarm, data = dataxl); summary(am)
1.0233+96.5690*triceps+0.6292*thight+0.6760*midarm

cor(dataxl[,c(1,2,3,4)]) # simple correlation, if higher correlation (for two predictors) is >0.8 exclude one of predictors
library(ppcor)
pcor(dataxl[,c(1,2,3,4)])

am2 = lm(Fat~triceps+midarm, data = dataxl); summary(am2)
plot(am2)
plot(am2, 4)

# you can use usdm library and check VIF. Make sure that VIF is close to 1.
# Its about the causal question. If you want the best prediction (in ML) then you can use as much of
# predictors as you can. Then you not care about the assumptions of multiple regression.

# Exercise 3
library(readxl)
bmi_data <- read_excel("bmi.xlsx")
# Forward
mod1 = lm(BMI~Cholesterol, data = bmi_data); summary(mod1)
mod2 = step(mod1, scope=~.+Age+Glucose,direction="forward"); summary(mod2) # AIC should be lowest numbers

#Backward


