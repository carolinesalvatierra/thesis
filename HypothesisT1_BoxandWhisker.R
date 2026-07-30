####

#Honors Thesis Hypothesis Testing 1
#Body condition categorically to blood parameters 
# Caroline Salvatierra 

#step 1 set working directory 
getwd()
setwd("/Users/carolinesalvatierra/Desktop/Honors-Thesis")

#clear enviornment 
rm(list=ls()) 

library(plotly)
library(ggfortify)
library(ggplot2)
library(dplyr)
library(tidyverse)

###Load in data 
dat= read.csv("cleaned_data.csv")

dat = dat[complete.cases(dat[,14:54]),]
#####Removes juveniles and yearlings from data 
dat = dat %>%
  filter(!MMoME.Stranding.Database..Age.Class %in% c("Juvenile", "Yearling"))

#dat is the rehab weanlings and pups exlcuding the yearling and juvenile from the dataset
#We want to understand how different factors impact body condition

#filter out rows that do not have categorical body condition 
dat$MMoME.Stranding.Database..Body.Condition[
dat$MMoME.Stranding.Database..Body.Condition == ""
] <- NA

#rerun filter
body <- dat[
  complete.cases(dat[, c(8, 14:54)]),
]

#Box and Whisker plot (all points shown)
ggplot(body, aes(x=MMoME.Stranding.Database..Body.Condition, y=Osm.Calc))+
  geom_boxplot(color="blue4")+
  xlab("Body Condition") + ylab("Osm.Calc")+
  ggtitle("Impact of Osm.Calc on Body Condition")+
  geom_point(size=3, color="deeppink1", alpha=0.60)+
  theme_classic() 


#only outliers displayed 
ggplot(body, aes(x=MMoME.Stranding.Database..Body.Condition, y=Osm.Calc))+
  geom_boxplot(color="blue4", 
               outlier.colour = "deeppink1", 
               outlier.size = 3, 
               outlier.alpha = 0.6)+
  xlab("Body Condition") + ylab("Osm.Calc")+
  ggtitle("Impact of Osm.Calc on Body Condition")+
  theme_classic() 

### Box and whisker RETIC 
ggplot(body, aes(x=MMoME.Stranding.Database..Body.Condition, y=RETIC))+
  geom_boxplot(color="blue4", 
               outlier.colour = "deeppink1", 
               outlier.size = 3, 
               outlier.alpha = 0.6)+
  xlab("Body Condition") + ylab("Reticulocyte")+
  ggtitle("Impact of Reticulocyte concentration on Body Condition")+
  theme_classic() 

ggplot(body, aes(x=MMoME.Stranding.Database..Body.Condition, y=RETIC))+
  geom_boxplot(color="blue4")+
  xlab("Body Condition") + ylab("Reticulocyte")+
  ggtitle("Impact of Reticulocyte on Body Condition")+
  geom_point(size=3, color="deeppink1", alpha=0.60)+
  theme_classic() 


#Start of Kruskal.test and ANOVA 
kruskal.test(Osm.Calc~MMoME.Stranding.Database..Body.Condition, 
             data= body)
