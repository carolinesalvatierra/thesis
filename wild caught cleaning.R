####

#Honors Thesis Exploratory data analyses
##### Wild Caught Data Cleaning 
# Caroline Salvatierra 

#step 1 set working directory 
getwd()
setwd("/Users/carolinesalvatierra/Desktop/Honors-Thesis")

#clear enviornment 
rm(list=ls())

#read csv 
wild= read.csv("wild_caught_data.csv")


#removes rows with empty information for genus/ but all rows had genus
#and species for this dataset 



#summary 
summary(wild)


#Make sure there each observation is unique  
wild_clean= wild %>% #working in this data frame
  group_by(FIELD_NUM) %>% #Selects the specific column we are working with
  slice_min(order_by=Ob_Date , n=1) %>% #Takes smallest date for each individual 
  ungroup() 

blood_data_admit  
summary(blood_data_admit)

wild_clean <- wild[,-c(which(colnames(wild) == "Amylase"),
                                         which(colnames(wild) == "Lipase"),
                                         which(colnames(wild) == "AnionGap"), 
                                         which(colnames(wild) == "AST"), 
                                         which(colnames(wild) == "CONJBIL"),
                                         which(colnames(wild) == "CREAKIN"), 
                                         which(colnames(wild) == "Hematology.Remarks"), 
                                         which(colnames(wild) == "HEMOL"), 
                                         which(colnames(wild) == "LIPEM"), 
                                         which(colnames(wild) == "RETIC.HGB"),
                                         which(colnames(wild) == "SDMA"),
                                         which(colnames(wild) == "UNBIL"), 
                                         which(colnames(wild) == "TCO2"), 
                                         which(colnames(wild) == "PROG"))] 


summary(wild_clean)

library(tidyverse)

write_csv(wild_clean, "cleaned_wild.csv") #saved as csv 
