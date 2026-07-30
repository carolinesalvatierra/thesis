####

#Honors Thesis Exploratory data analyses 
#PCA to compare wild caught to stranded seals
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

########
#Data cleaning + combination of rehab and wild caught datasets 
#read csv 
rehab= read.csv("cleaned_data_rehab.csv") #load in cleaned rehab data
#excludes columns that had no data/not enough data 

wild= read.csv("cleaned_wild.csv") #wild caught data 
#excludes columns that had no/little data 

rehab_comp = rehab[complete.cases(rehab[,14:54]),] 
#filter blood value columns with incomplete rows, rehabed dataset 

wild_comp= wild[complete.cases(wild[, 15:58]),]

#rename columns in rehab data to match wild caught data  
rehab_comp <- rehab_comp %>%
  rename(
    Age.Class = MMoME.Stranding.Database..Age.Class,
    Sex = MMoME.Stranding.Database..Sex,
    Body_Condition = MMoME.Stranding.Database..Body.Condition,
    Length= MMoME.Stranding.Database..LENGTH,
    L_units= MMoME.Stranding.Database..L_UNITS,
    Weight= MMoME.Stranding.Database..WEIGHT, 
    W_units=MMoME.Stranding.Database..W_UNITS,
    Ob_Date=MMoME.Stranding.Database..OB_DATE,
    Species=MMoME.Stranding.Database..SPECIES,
    Genus=MMoME.Stranding.Database..GENUS,
    Code=MMoME.Stranding.Database..OB_STATUS_ID,
  )

#delete x column in the wild caught data 
wild_comp = wild_comp %>%
  select(-X)

#Combine datasets 
fulldat= bind_rows(wild_comp, rehab_comp)

# saved cleaned combined data as new csv in my working directory 
##### write_csv(fulldat, "complete_data.csv")



########
#load in data 
fulldat=read.csv("complete_data.csv")

clean_dat <- fulldat[,-c(which(colnames(fulldat) == "ALB.GLOB"),
                       which(colnames(fulldat) == "ALKP"),
                       which(colnames(fulldat)== "MCHC"))]

#filtered out columns that were only filled in one of the datasets 
complete = clean_dat[complete.cases(clean_dat[ ,14:54]),]

complete = complete %>%
  filter(!Age.Class %in% c("Juvenile", "Yearling"))

#Create dataframe with only blood values 
dat=complete[14:54]



#scale the blood values to ensure standarization 
pca_scale = scale(dat, center= TRUE, scale= TRUE)

pca_res= prcomp(pca_scale, scale. = TRUE)

p = autoplot(pca_res, data=complete) #shows groupings without specific filter
ggplotly(p)


######
#TEST- Color by dataset (MME vs.NEFSC)

new = complete %>%
  mutate(group = str_extract(FIELD_NUM, "^[A-Za-z]+"))

#check to see if it worked
unique(new$group)

###filter out just blood parm rows 
dat2=new[14:54]
#standardization 
scale= scale(dat2, center= TRUE, scale= TRUE)

# Group data by MME or NEFSC 
pca_res2 = prcomp(scale, scale. = TRUE)
p2= autoplot(pca_res2, data=new, colour= 'group', 
             shape=TRUE, label.size=3)+
  labs(color="Dataset")
ggplotly(p2)

##### 
#Loadings ALL 
#add in loadings (all of them)
p3= autoplot(pca_res2, data=new, colour= 'group', 
             shape=FALSE, label.size=3, loadings= TRUE, loadings.label=TRUE, 
             loadings.label.size =3)+
  labs(color="Dataset")

ggplotly(p3)


######
#PCA with top 5 loadings 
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
p = autoplot(pca_res2, data=new, colour= 'group', 
             shape=TRUE, label.size=3) +
  theme_classic()+
  labs(color="Dataset")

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
            nudge_x = -0.01, 
            nudge_y = 0.01)


summary(pca_res2)
pca_res2$rotation
sort(abs(pca_res2$rotation[,1]), decreasing=TRUE) #most important variables for PC1
#CA, ALB, CREA, PHOS, GGT

sort(abs(pca_res$rotation[,2]), decreasing=TRUE)#most important variables for PC2
#RETIC, X..RETIC, MPV, CL, MONO



#####
#Group by month 
library(lubridate)
#convert dates to same format 
new$Ob_Date <- parse_date_time(new$Ob_Date,
                                orders = c("ymd", "mdy"))
new$Ob_Date = as.Date(new$Ob_Date)
month = prcomp(scale, scale. = TRUE)

new$Month = month(new$Ob_Date, label= TRUE, abbr= FALSE)


p2= autoplot(month, data=new, colour='Month', 
             shape=FALSE, label.size=3)+
  labs(color="Month")
ggplotly(p2)

ggpairs(as.data.frame(pca_res2$x[, 1:5])) 


#May 28th Combined datasets looking at W/L ratio, color by MMoME vs Wild, 
#symbol by age 
#######
#first load in new dataset with W/L ratios and julian day 
wlratio= read.csv("fulldat.ratio.csv")

#change rows for wild caught animals 
wlratio <- wlratio %>%
  mutate(
    Age.Class = recode(Age.Class, "Weaned Pup" = "Pup")) 

#create new column with sample ID standardized 
wlratio = wlratio %>%
  mutate(group = str_extract(FIELD_NUM, "^[A-Za-z]+"))

#take out columns that do not have enough data 
wlratio <- wlratio[,-c(which(colnames(wlratio) == "ALB.GLOB"),
                         which(colnames(wlratio) == "ALKP"),
                         which(colnames(wlratio)== "MCHC"))]

#save this complete dataframe 
write_csv(wlratio, "cleaned.fulldat.ratio.csv")

#######
#load in
wlratio = read.csv("cleaned.fulldat.ratio.csv")
#start of PCA 

#filter out for just blood parm columns 
total=wlratio[15:56]

pca_res4 = prcomp(total, scale. = TRUE)
p2= autoplot(
  pca_res4 , 
  data=wlratio, 
  colour= "Age.Class", shape="group",
  label.size= 3 )+
  scale_color_discrete(name = "Age Class")+ 
  scale_shape_discrete(name = "Dataset")+ 
  theme_classic()
#loadings 
#Filter down to top 5 loadings 
loadings = as.data.frame(pca_res4$rotation)
#add variable names 
loadings$var= rownames(loadings)
#Top 5 for each PCA 1 and PC2
top_PC1= loadings[order(-abs(loadings$PC1)), ] [1:5,]
top_PC2= loadings[order(-abs(loadings$PC2)), ] [1:5,]
#Combine
top_loadings = unique(rbind(top_PC1, top_PC2))

p2 + geom_segment(data= top_loadings, 
                  aes(x=0, y=0, xend= PC1, yend=PC2),
                  arrow= arrow(length=unit(0.2, "cm")),
                  color="gray2")+
  geom_text(data=top_loadings, 
            aes(x=PC1, y=PC2, label= var), 
            color="gray2", 
            size=3, 
            nudge_x = 0.03, 
            nudge_y = -0.01)

#view plot 
p2

#look at loadings 
summary(pca_res4)
pca_res4$rotation
sort(abs(pca_res4$rotation[,1]), decreasing=TRUE) 

sort(abs(pca_res4$rotation[,2]), decreasing=TRUE)

#look at PC1 and PC3
ggplot(cbind(as.data.frame(pca_res4$x), wlratio), 
       aes(
         x=PC1, 
         y=PC3, 
         color= Age.Class, 
         shape= group
       )
       )+
  geom_point(size=1.5)+
  theme_classic()+
  labs(
    x= "PC1", 
    y= "PC3", 
    color = "Age Class", 
    shape= "Dataset"
  )
#Look at top loadings for PC1, PC2, and PC3
summary(pca_res4)
pca_res4$rotation
sort(abs(pca_res4$rotation[,1]), decreasing=TRUE) 
sort(abs(pca_res4$rotation[,2]), decreasing=TRUE)
sort(abs(pca_res4$rotation[,3]), decreasing=TRUE)
#top loadings HGB, Osm.Calc, TP 

######
#2 additional plots 

#1: Dataset (shape) and Month (colored) 
#Make a month column 
wlratio$Ob_Date <- as.Date(wlratio$Ob_Date)

#make a new column with short month names 
wlratio$month <- format(wlratio$Ob_Date, "%b")

#make an ordered factor to ensure the legend reads correclty 
wlratio$month <- factor(
  wlratio$month,
  levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun")
)

test= autoplot(
  pca_res4 , 
  data=wlratio, 
  colour= "month", shape="group",
  label.size= 3 )+
  scale_color_discrete(name = "Month")+ 
  scale_shape_discrete(name = "Dataset")+ 
  theme_classic()

test

ggplot(cbind(as.data.frame(pca_res4$x), wlratio), 
       aes(
         x=PC1, 
         y=PC3, 
         color= month, 
         shape= group
       )
)+
  geom_point(size=1.5)+
  theme_classic()+
  labs(
    x= "PC1", 
    y= "PC3", 
    color = "Month", 
    shape= "Dataset"
  )

#2: Dataset(shape) and Binned ratios for body condition using W/L ratios (color)

#look at weight-length ratio distribution
hist(wlratio$WL_ratio,
     breaks = 20,
     main = "Weight-Length Ratio",
     xlab = "WL Ratio")
summary(wlratio$WL_ratio)

#Quartile based categories 
wlratio$Condition <- cut(
  wlratio$WL_ratio,
  breaks = c(-Inf, 0.198, 0.255, 0.345, Inf),
  labels = c("Poor", "Fair", "Good", "Excellent")
)

#check counts 
table(wlratio$Condition)

#PCA- binned ratio vs. dataset 
binnedratio= autoplot(
  pca_res4 , 
  data=wlratio, 
  colour= "Condition", shape="group",
  label.size= 3 )+
  scale_color_discrete(name = "Binned Body Condition")+ 
  scale_shape_discrete(name = "Dataset")+ 
  theme_classic()

binnedratio

#PC1 and PC3
ggplot(cbind(as.data.frame(pca_res4$x), wlratio), 
       aes(
         x=PC1, 
         y=PC3, 
         color= Condition, 
         shape= group
       )
)+
  geom_point(size=1.5)+
  theme_classic()+
  labs(
    x= "PC1", 
    y= "PC3", 
    color = "Binned Body Condition", 
    shape= "Dataset"
  )


wlratio$Age.Class <- factor(wlratio$Age.Class) 

Model_1 = glm ( CA ~ WL_ratio + JulianDay + group, 
                data=wlratio)

Model_1
summary(Model_1) 
install.packages("car")
library(car)
Anova(Model_1, type = "II")

library(emmeans)
####plots using Anova information 
#add in predicted means based on the model 

ggplot(wlratio, aes(x=group, y=CA)) +
  geom_boxplot(color='darkblue')+
  xlab("Dataset") + ylab("Calcium") +
  geom_point(size=1, color='hotpink', alpha=0.60)+
  theme_classic()

#model-predicted means for group, averaging over WL_ratio and JulainDay 
pred= emmeans(Model_1, ~group)
pred_group= as.data.frame(pred)
pred_group

#add in error bars + predicted mean
ggplot()+
  geom_jitter(data= wlratio, 
              aes(x=group, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred_group, 
             aes(x=group, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred_group, 
                aes(x=group, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Dataset", y= "Calcium(CA)")+
  theme_classic()

ggsave("plot.png", width = 6, height = 5, dpi = 300)

library(dplyr)
#extract datasets to make new plots 
MME= wlratio %>% filter(group=="MME") 
NEFSC= wlratio %>% filter(group=="NEFSC")

#WL ratio means
pred2= emmeans(Model_1, ~WL_ratio)
pred2_ratio= as.data.frame(pred2)
pred2_ratio

#Julian day means 
pred3= emmeans(Model_1, ~JulianDay)
pred3_day= as.data.frame(pred3)
pred3_day

########
#MME models 
##weigth and length ratios 
ggplot()+
  geom_jitter(data= MME, 
              aes(x=WL_ratio, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Calcium(CA)")+
  theme_classic()

##ggsave("CA_vs_WLratio_MME.png", width = 6, height = 5, dpi = 300)


## Julian day 
ggplot()+
  geom_jitter(data= MME, 
              aes(x=JulianDay, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Julian Day", y= "Calcium(CA)")+
  theme_classic()

##ggsave("CA_vs_JulianDay_MME.png", width = 6, height = 5, dpi = 300)


########
#weight and length ratios (Wild caught)
ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=WL_ratio, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Calcium(CA)")+
  theme_classic()

##ggsave("CA_vs_WLratio_NEFSC.png", width = 6, height = 5, dpi = 300)


# Julian day (wild caught)
ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=JulianDay, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Julian Day", y= "Calcium(CA)")+
  theme_classic()

##ggsave("CA_vs_JulianDay_NEFSC.png", width = 6, height = 5, dpi = 300)

#####
#Install and load the package
install.packages("patchwork")
library(patchwork)
library(ggplot2)

# Create 5 ggplot objects using the plots for calcium
p1 <-# ggplot()+
  geom_jitter(data= wlratio, 
              aes(x=group, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred_group, 
             aes(x=group, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred_group, 
                aes(x=group, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Dataset", y= "Calcium(CA)")+
  theme_classic()

p1 = ggplot() +
  geom_jitter(data = wlratio, 
              aes(x = group, y = CA, color = group),  
              width = 0.1, alpha = 0.5, size = 2) +
  geom_point(data = pred_group, 
             aes(x = group, y = emmean, color = group),  
             size = 2.5) +
  geom_errorbar(data = pred_group, 
                aes(x = group, ymin = lower.CL, ymax = upper.CL, color = group),  
                width = 0.1, linewidth = 0.5) +
  scale_color_manual(values = c("MME" = "coral2", "NEFSC" = "navy")) + 
  labs(x = "Dataset", y = "Calcium (mg/dL)") +
  theme_classic() +
  theme(legend.position = "none")

p2 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=WL_ratio, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Calcium(mg/dL)")+
  theme_classic()
p3 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=JulianDay, y=CA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Calcium(mg/dL)")+
  theme_classic()
p4 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=WL_ratio, y=CA),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=pred2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Calcium(mg/dL)")+
  theme_classic()
p5 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=JulianDay, y=CA),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=pred3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Calcium(mg/dL)")+
  theme_classic()

# Layout: 3 plots on top row, 2 plots on bottom row
(p1 ) / (p2 | p3) / (p4 | p5)
ggsave("Calcium(fullplots).png", width = 7, height = 9, dpi = 300)

####
summary(Model_1)

Model_2 = lm ( CA ~ WL_ratio + JulianDay + group, 
                data=wlratio)
summary(Model_2)
