library(haven)
setwd("C:\\Users\\minvy\\OneDrive\\Desktop\\ERASMUS\\Statistical modelling")
data <-read_dta("lbirth.dta")
lm = glm(low ~ age, data = data, family = "binomial"); summary(lm)
#logit(p/(1-p)) = beta_0 + beta_1 * AGE
lm$deviance
boxplot(age~low, data = data)
data$fit = fitted(lm)
scatter.smooth(y=data$fit, x=data$age) # use this with logistic regression

# exercise 2
lm0 = glm(low ~ 1,data = data, family = "binomial"); summary(lm0) # reference
lm2 = glm(low ~ lwt, data = data, family = "binomial"); summary(lm2)
lm3 = glm(low ~ smoke, data = data, family = "binomial"); summary(lm3)
lm4 = glm(low ~ ptl, data = data, family = "binomial"); summary(lm4)
lm5 = glm(low ~ ht, data = data, family = "binomial"); summary(lm5)
lm6 = glm(low ~ ui, data = data, family = "binomial"); summary(lm6)
lm7 = glm(low ~ factor(race), data = data, family = "binomial"); summary(lm7)

# both work
library(epiDisplay)
lrtest(lm, lm0)

library(mdscore)
lr.test(lm, lm0) # check with reference

model3 = glm(low ~ age + lwt + smoke + ptl + ht + ui + factor(race), data = data); summary(model3)
data$fit2 <- fitted(model3)
library(pROC)
roc_obj <- roc(data$low, data$fit2)
plot(roc_obj, col = "blue", lwd = 2, main = "ROC Curve for Model3")
