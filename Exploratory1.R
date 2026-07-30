####

#Honors Thesis Exploratory data analyses 
# Caroline Salvatierra 
# March 4, 2026 

#step 1 set working directory 
getwd()
setwd("/Users/carolinesalvatierra/Desktop/Honors-Thesis")

#clear enviornment 
rm(list=ls())

#######
#Data cleaning 

#read csv 
dat= read.csv("FM_RehabBlood.csv")

#removes rows with empty information for genus
clean.dat= dat[!is.na(dat$MMoME.Stranding.Database..GENUS) 
               & dat$MMoME.Stranding.Database..GENUS !="",]


#summary 
summary(clean.dat)
  
#Find Field Number for individuals suspected of being an outlier 
#Want to check these records to ensure they were entered in correctly 
clean.dat$FIELD_NUM[which(clean.dat$X..EOS>22)]
clean.dat$FIELD_NUM[which(clean.dat$X..RETIC>6.5)]
clean.dat$FIELD_NUM[which(clean.dat$ALKP>675)]
clean.dat$FIELD_NUM[which(clean.dat$ALT>615)]
clean.dat$FIELD_NUM[which(clean.dat$BUN>129.75)]
clean.dat$FIELD_NUM[which(clean.dat$BUN.CREA>325)]
clean.dat$FIELD_NUM[which(clean.dat$CREA>3.5)]
    clean.dat$MMoME.Stranding.Database..OB_DATE[which(clean.dat$CREA>3)]
clean.dat$FIELD_NUM[which(clean.dat$EOS>5)]
clean.dat$FIELD_NUM[which(clean.dat$GGT>600)]
clean.dat$FIELD_NUM[which(clean.dat$NEU>42)]
clean.dat$FIELD_NUM[which(clean.dat$PLT<50)]
clean.dat$FIELD_NUM[which(clean.dat$RETIC>278)]
clean.dat$FIELD_NUM[which(clean.dat$WBC<3)]
clean.dat$FIELD_NUM[which(clean.dat$NEU<0.98)]


#check for duplicated files 
#Run due to file number MME-23-016Hg
duplicates = clean.dat[duplicated(clean.dat) | duplicated(clean.dat, fromLast= TRUE), ]

duplicates
#no duplicates found within the cleaned dataset 

#Sortandremoveduplicates  
id= unique(clean.dat$FIELD_NUM)
#Shows number of individuals without duplicates 

library(dplyr)
#cleaner code using pipe in dplyr 
blood_data_admit= clean.dat %>% #working in this data frame
  group_by(FIELD_NUM) %>% #Selects the specific column we are working with
  slice_min(order_by=Date , n=1) %>% #Takes smallest date for each individual 
  ungroup() 

blood_data_admit  
summary(blood_data_admit)

blood_data_admit <- blood_data_admit[,-c(which(colnames(blood_data_admit) == "Amylase"),
                                   which(colnames(blood_data_admit) == "Lipase"),
                                   which(colnames(blood_data_admit) == "MCHC"), 
                                   which(colnames(blood_data_admit) == "ALKP"), 
                                   which(colnames(blood_data_admit) == "ALB.GLOB"),
                                   which(colnames(blood_data_admit) == "CREAKIN"), 
                                   which(colnames(blood_data_admit) == "CONJBIL"), 
                                   which(colnames(blood_data_admit) == "HEMOL"), 
                                   which(colnames(blood_data_admit) == "LIPEM"), 
                                   which(colnames(blood_data_admit) == "RETIC.HGB"),
                                   which(colnames(blood_data_admit) == "SDMA"),
                                   which(colnames(blood_data_admit) == "UNBIL"), 
                                   which(colnames(blood_data_admit) == "TCO2"), 
                                   which(colnames(blood_data_admit) == "Hematology.Remarks"),
                                   which(colnames(blood_data_admit) == "PROG"), 
                                   which(colnames(blood_data_admit) == "AnionGap"),
                                   which(colnames(blood_data_admit) == "AST"))] 
                                   

summary(blood_data_admit)
library(tidyverse)
write_csv(blood_data_admit, "cleaned_data.csv")

blood_data_admit= read.csv("cleaned_data.csv")

#########
#Start of PCA analysis 
library(plotly)
library(ggfortify)
library(ggplot2)
library(dplyr)
library(GGally)

### Load in cleaned dataset 
blood_data_admit= read.csv("cleaned_data_rehab.csv")

#Data check for complete cases 
sum(complete.cases(blood_data_admit[,14:54]))
sum(!complete.cases(blood_data_admit[,14:54]))

#remove incomplete cases
blood_comp = blood_data_admit[complete.cases(blood_data_admit[,14:54]),]

#####Removes juveniles and yearlings from data 
blood_comp = blood_comp %>%
  filter(!MMoME.Stranding.Database..Age.Class %in% c("Juvenile", "Yearling"))

# blood_comp =just cases with complete blood value columns 
blood_comp

###Standardization- sensitive to scale related issues 
pca=blood_comp[14:54] #creates object with just blood value columns
pca_scale = scale(pca, center= TRUE, scale= TRUE)


######
#start of PCA 
pca_res= prcomp(pca_scale, scale. = TRUE)
p = autoplot(pca_res, data=blood_comp, colour='MMoME.Stranding.Database..Age.Class', 
             shape=TRUE, label.size=3)+
  labs(color= "Age Class")
ggplotly(p)

#visualize PC1 vs PC2, PC1 vs PC3, PC2 vs PC3, PC4 vs PC5
ggpairs(as.data.frame(pca_res$x[, 1:5])) #Visualize 5 PC plots 

summary(pca_res)
pca_res$rotation

#### Add in Loadings (all of them)
p = autoplot(pca_res, data=blood_comp, 
             colour='MMoME.Stranding.Database..Age.Class', loadings=TRUE, 
             loadings.label= TRUE, loadings.label.size= 3) +
  labs(color= "Age Class")
ggplotly(p) #view p (new plot using age class )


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
p= autoplot(pca_res, data= blood_comp, 
            colour= "MMoME.Stranding.Database..Age.Class", 
            shape= TRUE, 
            label.size= 3)+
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
            nudge_x = -0.06)

summary(pca_res)
pca_res$rotation
sort(abs(pca_res$rotation[,1]), decreasing=TRUE) #most important variables for PC1
#interlinked to illness or infection
#HCT, HGB, ALB, Osm.Calc, K 

sort(abs(pca_res$rotation[,2]), decreasing=TRUE)#most important variables for PC2
#distinct components of immune system 
#Mono, PCT, MPV, MCH, WBC 
#eosinophils fight parasites, monocytes mature into macrophages to 
#clear dead cells and fight infection 
#eosinophils and monocytes are specialized WBC 


autoplot(pca_res,
         data = blood_comp,
         colour = 'MMoME.Stranding.Database..Age.Class',
         loadings = TRUE,
         loadings.label = TRUE,
         loadings.label.size = 3) +
  theme_classic() #adds in eigenvectors

install.packages("factoextra")
library(factoextra)

#######
#Body condition
#Try it for body condition 
#replace blanks with N/As
blood_data_admit$MMoME.Stranding.Database..Body.Condition[
  blood_data_admit$MMoME.Stranding.Database..Body.Condition == ""
] <- NA

#rerun filter
blood_body <- blood_data_admit[
  complete.cases(blood_data_admit[, c(8, 14:54)]),
]

#graphs 
pca2=blood_body[14:54]
pca_scale2 = scale(pca2, center= TRUE, scale= TRUE)
pca_res2= prcomp(pca_scale2, scale. = TRUE)
p2= autoplot(pca_res2, data=blood_body, colour='MMoME.Stranding.Database..Body.Condition', 
             shape=TRUE, label.size=3) 
ggplotly(p2)

###ADD in loadings

#Filter down to top 5 loadings 
loadings = as.data.frame(pca_res2$rotation)
#add variable names 
loadings$var= rownames(loadings)
#Top 5 for each PCA 1 and PC2
top_PC1= loadings[order(-abs(loadings$PC1)), ] [1:5,]
top_PC2= loadings[order(-abs(loadings$PC2)), ] [1:5,]
#Combine
top_loadings = unique(rbind(top_PC1, top_PC2))


####New plot with just top 5 loadings 
#Base plot 
p2= autoplot(pca_res2, data=blood_body,
             colour='MMoME.Stranding.Database..Body.Condition', 
             shape=TRUE, label.size=3) + 
  theme_classic()+ 
  labs(color= "Body Condition")

#add in top five 
p2 + 
  geom_segment(data= top_loadings, 
               aes(x=0, y=0, xend= PC1, yend=PC2),
               arrow= arrow(length=unit(0.2, "cm")),
               color="red")+
  geom_text(data=top_loadings, 
            aes(x=PC1, y=PC2, label= var), 
            color="red", 
            size=3, 
            nudge_x = -0.06,
            nudge_y= 0.035)


pca_res2$rotation
sort(abs(pca_res2$rotation[,1]), decreasing=TRUE)
#most important variables for PC1
#HGB HCT Osm.Calc linked to dehydration (decreased values)

sort(abs(pca_res2$rotation[,2]), decreasing=TRUE)#most important variables for PC2
#May be related through shared involvement in physiological stress 
#marker of bacterial infection and kidney function 

ggpairs(as.data.frame(pca_res2$x[, 1:5])) #Visualize 5 PC plots 


#####
#Plot by month 
blood_comp$MMoME.Stranding.Database..OB_DATE <- parse_date_time(blood_comp$MMoME.Stranding.Database..OB_DATE,
                               orders = c("ymd", "mdy"))
blood_comp$MMoME.Stranding.Database..OB_DATE= as.Date(blood_comp$MMoME.Stranding.Database..OB_DATE)

month = prcomp(pca_scale, scale. = TRUE)

blood_comp$Month = month(blood_comp$MMoME.Stranding.Database..OB_DATE, label= TRUE, abbr= FALSE)


p2= autoplot(month, data=blood_comp, colour='Month', 
             shape=TRUE, label.size=3)+
  labs(color="Month")
ggplotly(p2)
