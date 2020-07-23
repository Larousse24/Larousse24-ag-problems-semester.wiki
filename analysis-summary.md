
#Install packages
library(tidyverse)
library(dplyr)
library(ggplot2) 

#Uplaod dataset
newdata<-HC_W6_RAW_2019_Winter_TREC

#select the data needed for the analysis
newdat<-select(newdata,CropTrt,Height_cm, Chlorophyll_CCI, Chlorophyll_CCI.1) 

#filter the only treatment needed 
newdatat<-filter(newdat,CropTrt == "SHSS") 

#mutate to have the average chlorophyll
newerdata<-mutate(newdatat, Chloro = (Chlorophyll_CCI.1+Chlorophyll_CCI)/2) 

#ggplot of the Chlorophyll conten and the Height(How can I make one with Croptrt and chlorophyll or Height?)
ggplot(data = newerdata) + geom_point(mapping = aes(x = Chloro, y = Height_cm))
ggplot(data = newerdata) + geom_point(mapping = aes(x = Chloro, y = Height_cm)) + 
  facet_wrap(~Chloro, nrow = 2)

#group-by based on the data
data<-group_by(newerdata, CropTrt, Height_cm, Chloro) 

#summarize to have the mean of the new data(Std is missing)
datad<-summarize (data, Mean1 = mean(Chloro, na.rm = TRUE)) 
summary(datad)

#data vizualization in graphic(week 4 and 5)
ggplot(data = datad) + geom_point(mapping = aes(x = Height_cm, y = Chloro))
ggplot(data = datad) + geom_point(mapping = aes(x = Height_cm, y = Chloro)) + 
  facet_wrap(~Height_cm, nrow = 2)

#one way anova
X<-datad$CropTrt
Y<-datad$Chloro
Z<-datad$Height_cm
?aov
fit <- aov(Y ~ Z, data = datad)
summary (fit)

#HSD test
TukeyHSD(fit)
plot(TukeyHSD(fit))

#normality(I did that just to check this assumption)
stdRes <-rstandard(fit)
qqnorm(stdRes,ylab="Standardized Residuals", xlab="Theoretical Quantiles")
qqline(stdRes, col=2,lwd=2)

#linear regression 
fit <- lm(X ~ Z + Y, data=datad)
summary(fit) 
plot(predict.lm(fit),resid,cex=2,cex.lab=1.5,cex.axis=1.15,ylim=c(-5,5), xlim=c(10,15), ylab="Residuals", xlab= "Predicted Y")
abline(a=0,b=0, col="red", lwd=3,lty="dashed")