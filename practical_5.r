library(haven)
setwd("C:\\Users\\minvy\\OneDrive\\Desktop\\ERASMUS\\Statistical modelling")
data <-read_dta("nasal.dta") # 1 is the same as no 1 at all (if 0 then there is no intercept)
model <- glm(deaths ~ 1 + factor(agegr) + offset(log(personyr)), #offset(): its estimator is fixed at exactly 1
             family = "poisson",
             data = data); summary(model) # mortality: Typically expressed as deaths per person-year. We use poisson distribution, because its count data and we need to estimate it with maximum-likelihood
#model2 <- lm(log(deaths) ~ factor(agegr) + offset(log(personyr)), data = data); summary(model2) OLS

#log(deaths) = beta_0 + beta_1*agegr + log(personyr)

#deviance
model$deviance


#likelihood ratio test for duration
model2 <- glm(deaths ~ 1 + factor(duration) + offset(log(personyr)), #offset(): its estimator is fixed at exactly 1
             family = poisson(link = "log"),
             data = data); summary(model2)
library(mdscore)
model0 <- glm(deaths ~ 1 + offset(log(personyr)), #offset(): its estimator is fixed at exactly 1
             family = poisson(link = "log"),
             data = data); summary(model2)
lrt = lr.test(model0, model2); lrt # h_0 the model with the added variable is worse
# or
anova(model0, model2, test = "Chisq")

#5 Decide whether each of the three explanatory variables (AGEGR, YEAR, DURATION) is important in the presence of the other two. 
full_mod <- glm(deaths ~ 1 + factor(agegr) + factor(year) + factor(duration) + offset(log(personyr)),
                family = poisson(link = "log"),
                data = data); summary(full_mod)
model_d <- glm(deaths ~ 1 + factor(agegr) + factor(year) + offset(log(personyr)),
                family = poisson(link = "log"),
                data = data); summary(full_mod)

anova(model_d, full_mod, test = "Chisq")  # test duration

# etc.
anova(model_y,  full_mod, test = "Chisq")  # test year
anova(model_a,   full_mod, test = "Chisq")  # test agegr

conf = confint.default(model0, level = 0.95) # adjusted
exp(conf)
1-pchisq(model0$deviance, model$df.residual) # H_0 observed fitted count = 0
# or
r = resid(model0, type = "pearson")
1-pchisq(sum(r), model$df.residual)

# exercise 2
# Create the data frame
vitamin_data <- data.frame(
  Vitamin = c("C", "C", "C", "C", "C", "E", "E", "E", "E", "E"),
  Category = c(1, 2, 3, 4, 5, 1, 2, 3, 4, 5),
  Events = c(507, 217, 76, 55, 24, 570, 129, 71, 28, 81),
  PY = c(124373, 57268, 19357, 17013, 7711, 143117, 33950, 19536, 6942, 22176)
)
poisson_model <- glm(
  Events ~ Vitamin + Category,
  offset = log(PY),
  family = "poisson",
  data = vitamin_data
); summary(poisson_model)


C_data <- subset(vitamin_data, Vitamin == "C")
E_data <- subset(vitamin_data, Vitamin == "E")

# Poisson regression for Vitamin C
model_C <- glm(
  Events ~ factor(Category),
  offset = log(PY),
  family = poisson(link = "log"),
  data = C_data
); summary(model_C)

# Poisson regression for Vitamin E
model_E <- glm(
  Events ~ factor(Category),
  offset = log(PY),
  family = poisson(link = "log"),
  data = E_data
); summary(model_E)

# Calculate Rate Ratios (RR) by exponentiating coefficients
RR_C <- exp(coef(model_C))
c(1, RR_C[-1]) # SINCE RR = R_0/R_0 = 1
RR_E <- exp(coef(model_E))
c(1, RR_E[-1])

# C)
# None of the coefficients in vitamin c and e are signifficant.

# Exercise  3

data2 <-na.omit(read_dta("brucellosis.dta")) # data has NA so you have to ommit them! because poisson regression would not be correct, but not anymore since they updated the glm!:)
model_br <- glm(
  cases ~ 1 + offset(log(totpop)) + caprev + shprev + goprev, # you can make every variable from -1 to 1 with scale(caprev) etc. It is easier to compare
  family = "poisson",
  data = data2
); summary(model_br); anova(model_br, test = "Chisq")
# b)
# In Poisson regression, one key assumption is that the variance equals the mean. 
# If the variance of the outcome is larger than the mean, the data are overdispersed.
# For Vitamin C
dispersion <- model_br$deviance / model_br$df.residual
dispersion # 114.97 > 1 which means over-dispersion (approx 1 is good for poisson and <1 is under-dispersion)

# c)
library(MASS)

model_nb <- glm.nb(
  cases ~ caprev + shprev + goprev + offset(log(totpop)),
  data = data2
); summary(model_nb); anova(model_nb, test = "Chisq") # only cattle is significant in negative binomial
confint.default(model_nb, level = 0.95)



library(lme4)
# Fit Poisson GLMM with random intercept for region
model_poisson_re <- glmer(
  cases ~ caprev + offset(log(totpop)) + (1 | region),
  family = poisson(link = "log"),
  data = data2
); summary(model_poisson_re)
1-pchisq(122.6,9)