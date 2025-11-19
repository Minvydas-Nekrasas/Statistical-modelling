install.packages("haven")
library(haven)
setwd("C:\\Users\\minvy\\OneDrive\\Desktop\\ERASMUS\\Statistical modelling")
data <-read_dta("blpress.dta")
bp <-as.data.frame(data)
names(bp)
bp[1:20,]
bp[,1:2]
bp$AGE
bp$PRESSURE[10]
bp$WEIGHT[bp$WEIGHT>129]
length(bp$WEIGHT[bp$WEIGHT>129])

mean(bp$PRESSURE)
median(bp$PRESSURE)

var(bp$PRESSURE)
sd(bp$PRESSURE)

summary(bp$PRESSURE)
hist(bp$PRESSURE, xlab="Blood pressure", main="Histogram of blood pressure")

agecat=cut(bp$AGE, c(0,16,20,30))

table(agecat)
t1<-table(agecat)
prop.table(t1)

barplot(t1)

barplot(t1, main="Age", xlab="Categories of Age",ylab="Frequency",
          names.arg=c("<= 16","16-20",">20"),border="blue", density=c(10,20,30))

#assignment
bp$AGE[15]
summary(bp$AGE)
summary(bp$WEIGHT)
hist(bp$WEIGHT, xlab="Weight", ylab = "Frequency", main="Histogram of Weight")
weightcat=cut(bp$WEIGHT, c(0,120,140,160))
table_weight <- table(weightcat)
barplot(table_weight, xlab = "Categories of Age", ylab = "friequency", 
        main = "Weight", names.arg=c("<= 120","120-140",">140"))
mean(bp$WEIGHT[bp$WEIGHT<=140])

plot(bp$WEIGHT,bp$PRESSURE, xlab="Age", ylab="Blood pressure" ,
     pch=20,cex=1.8,col="blue") #what is the difference between pch and cex?

a=lm(PRESSURE~WEIGHT,data=bp)
summary(a)
abline(a)

library(ggplot2)
ggplot(bp) +
  aes(x=WEIGHT, y=PRESSURE) +
  geom_point(colour="blue") +
  theme_minimal()
cor(bp$WEIGHT,bp$PRESSURE,method="pearson")
cor.test(bp$WEIGHT,bp$PRESSURE,method="pearson")

library(broom)
j=augment(a)
a.metrics=data.frame(j);head(a.metrics)

ggplot(a.metrics, aes(x=WEIGHT, y=PRESSURE)) +
  xlab("Weight (lb)") +
  ylab("Blood pressure (mmHg)")+
  geom_point() +
  stat_smooth(method = lm, se = FALSE) +
  geom_segment(aes(xend = bp$WEIGHT, yend = .fitted), color = "red", linewidth =
                 0.3)
anova(a)

new.weight=data.frame(WEIGHT = c(149))
predict(a, newdata = new.weight, interval = "prediction")
predict(a, newdata = new.weight, interval = "confidence")

par(mfrow = c(2, 2))
plot(a)

plot(a, which=2)
qqnorm(residuals(a))
qqline(residuals(a),col="red")

hist(residuals(a))
hist(rstandard(a))

bp$LPRESSURE=log(bp$PRESSURE)
a.trans=lm(LPRESSURE~WEIGHT,data=bp) #log transformation
plot(a.trans,2); hist(residuals(a.trans))

library(MASS)
bc <- boxcox(a)
lambda <- bc$x[which.max(bc$y)]

powerTransform <- function(y, lambda1, lambda2 = NULL, method = "boxcox") {
  boxcoxTrans <- function(x, lam1, lam2 = NULL) {
    # if we set lambda2 to zero, it becomes the one parameter transformation
    lam2 <- ifelse(is.null(lam2), 0, lam2)
    if (lam1 == 0L) {
      log(y + lam2)
    } else {
      (((y + lam2)^lam1) - 1) / lam1
    }
  }
  switch(method,
         boxcox = boxcoxTrans(y, lambda1, lambda2),
         tukey = y^lambda1
  )
}
a2=lm(powerTransform(PRESSURE, lambda) ~ WEIGHT, data=bp)
summary(a2)
hist(residuals(a2))
plot(a,4,id.n=3)
a.metrics[order(a.metrics$.cooksd, decreasing = TRUE), ][1:3,]

a.new=update(a,subset=c(-5,-28))
summary(a.new)

library(car)
compareCoefs(a,a.new)

#Exercise 1
# a)
library(haven)
data <-read_dta("newborn.dta")
nb <-as.data.frame(data)
plot(nb$od620,nb$od740, xlab = "od620", ylab = "od740",
     pch=20,cex=1.8,col="blue")
# b)
b=lm(od740~od620,data=nb)
abline(b)
summary(b)
nb2 <- subset(nb, id != 33)
b2=lm(od740~od620,data=nb2)
summary(b2)
# c)
library(broom)
library(ggplot2)
j=augment(b)
b.metrics=data.frame(j);head(b.metrics)

ggplot(b.metrics, aes(x=od620, y=od740)) +
  xlab("od620") +
  ylab("od740")+
  geom_point() +
  stat_smooth(method = lm, se = FALSE) +
  geom_segment(aes(xend = nb$od620, yend = .fitted), color = "red", linewidth =
                 0.3)
plot(b, which = 1) # here are 4 variants (for lm) which is CRAZY
qqnorm(residuals(b))
qqline(residuals(b),col="red")

hist(residuals(b))


