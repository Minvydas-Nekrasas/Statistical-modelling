library(haven)
setwd("C:\\Users\\minvy\\OneDrive\\Desktop\\ERASMUS\\Statistical modelling")
#2
data <-read_dta("smoking.dta")
data$smoking[data$smoking == 0] = 4
data$smoking[data$smoking == 1] = 2 # no must be smaller than yes
lm = glm(event ~ factor(-smoking), data = data, family = "binomial"); summary(lm)
table(data$smoking, data$event)
(odds_2 <- 166 / 1176)
(odds_4 <- 50 / 513)

OR <- odds_2 / odds_4
log(OR)

#3
data2 = data.frame(Dose = c(1,2,3,4,5,6), NKilled = c(28,53,93,126,172,197), NTotal = c(250,250,250,250,250,250))
lm2 <- glm(NKilled/NTotal ~ factor(Dose), data = data2, family = "binomial"); summary(lm2)
data2$Prop <- data2$NKilled / data2$NTotal
data2$Odds <- data2$Prop / (1 - data2$Prop)
data2


# Null model: intercept only
lm0 <- glm(NKilled/NTotal ~ 1,
           data = data2, family = "binomial")
G = anova(lm0, lm2)
G
p_value = pchisq()
install.packages("epiDisplay")
library(epiDisplay)
lrtest(lm0, lm2)
data2$Observed <- data2$NKilled / data2$NTotal
data2$Predicted <- predict(lm2, type = "response")
data2[, c("Dose", "Observed", "Predicted")]

