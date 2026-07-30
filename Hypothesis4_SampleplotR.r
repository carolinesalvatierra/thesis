######

#Honors Thesis 
# Caroline Salvatierra 
# Sample data for presentation 

#step 1 set working directory 
getwd()
setwd("/Users/carolinesalvatierra/Desktop/Honors-Thesis")

#clear enviornment 
rm(list=ls())

#make results reproducible 
set.seed(123)

n <- 75 

JulianDate <- runif(n, min= 1, max=120)

#create a slight increasing trend with noise 
Glucose <- 80 + 0.2 * JulianDate +rnorm(n, mean= 0, sd=5)

dat <- data.frame(JulianDate, Glucose)
head(dat)

library(ggplot2)

ggplot(dat, aes(x= JulianDate, y=Glucose)) +
  geom_point(size=1, color="purple4") +
  geom_smooth(method="lm")+
  labs(x= "Julian Date", 
       y= "Glucose (mg/dL)",
       title= "Simulated Glucose parameter vs Intake Date ",
       subtitle = "Hypothesis 4") +
  theme_classic()
  
