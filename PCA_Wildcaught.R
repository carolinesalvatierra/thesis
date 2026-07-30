#PCA Plot for just the wild caught data 
# Name: Caroline Salvatierra 
#Date: March 31, 2026

library(plotly)
library(ggfortify)
library(ggplot2)
library(dplyr)
library(tidyverse)

rm(list=ls())
pca_wild= read.csv("cleaned_wild.csv")

wild_comp= pca_wild[complete.cases(pca_wild[, 15:58]),]

wild_comp = wild_comp %>%
  select(-X)

complete = wild_comp[complete.cases(wild_comp[ ,14:57]),]

#Create dataframe with only blood values 
dat=complete[14:57]

pca_res= prcomp(dat, scale. = TRUE) 

p = autoplot(pca_res, data=complete, colour='Age.Class', 
             shape=FALSE, label.size=3, loadings= TRUE, 
             loadings.label= TRUE, loadings.label.size= 3) +
  theme_classic() #shows groupings without specific filter

ggplotly(p)
### with loadings/groups of variables that are most important 
#downloaded with width:650 length:500

p = autoplot(pca_res, data=complete, colour='Age.Class', 
             shape=FALSE, label.size=3) +
  theme_classic()
#plot without loadings 

###PCA with top 5 loadings 
#Filter down to top 5 loadings 
loadings = as.data.frame(pca_res$rotation)
#add variable names 
loadings$var= rownames(loadings)
#Top 5 for each PCA 1 and PC2
top_PC1= loadings[order(-abs(loadings$PC1)), ] [1:5,]
top_PC2= loadings[order(-abs(loadings$PC2)), ] [1:5,]
#Combine
top_loadings = unique(rbind(top_PC1, top_PC2))


####New plot with just top 5 loadings 
#Base plot 
p = autoplot(pca_res, data=complete, colour='Age.Class', 
             shape=TRUE, label.size=3) +
  theme_classic()+
  labs(color="Age Class")

#add in top five 
p + 
  geom_segment(data= top_loadings, 
               aes(x=0, y=0, xend= PC1, yend=PC2),
               arrow= arrow(length=unit(0.2, "cm")),
               color="red")+
  geom_text(data=top_loadings, 
            aes(x=PC1, y=PC2, label= var), 
            color="red", 
            size=3, 
            nudge_x = 0.01, 
            nudge_y = 0.06)

summary(pca_res)
pca_res$rotation
sort(abs(pca_res$rotation[,1]), decreasing=TRUE) #most important variables for PC1
# MCV, MCH, GLOB, ALB.GLOB

sort(abs(pca_res$rotation[,2]), decreasing=TRUE) #most important variables for PC2
# X..RETIC, RETIC, MPV, K
