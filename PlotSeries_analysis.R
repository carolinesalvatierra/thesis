######
#2 additional plots 
wlratio = read.csv("cleaned.fulldat.ratio.csv")
library(plotly)
library(ggfortify)
library(ggplot2)
library(dplyr)
library(tidyverse)

wlratio$Age.Class <- factor(wlratio$Age.Class) 

wlratio$group <- factor(wlratio$group)

is.factor(wlratio$group)
levels(wlratio$group)

Model_1 = glm ( CA ~ WL_ratio + JulianDay + group, 
                data=wlratio)

Model_1
summary(Model_1) 
install.packages("car")
library(car)
Anova(Model_1, type = "II")
par(mfrow = c(2,2))
plot(Model_1)


wlratio[c(28, 49, 51), ]
9.5 9.5 9.9
mean(wlratio$CA)
wlratio[c(28, 49, 51), c("WL_ratio", "JulianDay", "group", "CA")]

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
#MME models: CA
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

#####
summary(Model_1)

Model_2 = lm ( CA ~ WL_ratio + JulianDay + group, 
               data=wlratio)
summary(Model_2)

########
#PHOS modeling 
Model_3 = glm (PHOS ~ WL_ratio + JulianDay +group, 
               data=wlratio)

summary(Model_3) 

Anova(Model_3, type = "II")

#model-predicted means for group, averaging over WL_ratio and JulainDay 
pred4= emmeans(Model_3, ~group)
pred4_group= as.data.frame(pred)
pred4_group

#WL_ratio
pred5= emmeans(Model_3, ~WL_ratio)
pred5_ratio= as.data.frame(pred2)
pred5_ratio

#Julian day means 
pred6= emmeans(Model_3, ~JulianDay)
pred6_day= as.data.frame(pred3)
pred6_day

######
#total plot 
ggplot()+
  geom_jitter(data= wlratio, 
              aes(x=group, y=PHOS),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred4_group, 
             aes(x=group, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=pred4_group, 
                aes(x=group, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Dataset", y= "Phosphate(PHOS)")+
  theme_classic()

#######
p1 = ggplot() +
  geom_jitter(data = wlratio, 
              aes(x = group, y = PHOS, color = group),  
              width = 0.1, alpha = 0.5, size = 2) +
  geom_point(data = pred4_group, 
             aes(x = group, y = emmean, color = group),  
             size = 2.5) +
  geom_errorbar(data = pred4_group, 
                aes(x = group, ymin = lower.CL, ymax = upper.CL, color = group),  
                width = 0.1, linewidth = 0.5) +
  scale_color_manual(values = c("MME" = "coral2", "NEFSC" = "navy")) + 
  labs(x = "Dataset", y = "Phosphate(mg/dL)") +
  theme_classic() +
  theme(legend.position = "none")

p2 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=WL_ratio, y=PHOS),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred5_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred5_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Phosphate(mg/dL)")+
  theme_classic()
p3 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=JulianDay, y=PHOS),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=pred6_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred6_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Phosphate(mg/dL)")+
  theme_classic()

p4 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=WL_ratio, y=PHOS),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=pred5_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred5_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Phosphate(mg/dL)")+
  theme_classic()
p5 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=JulianDay, y=PHOS),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=pred6_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=pred6_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Phosphate(mg/dL)")+
  theme_classic()

# Layout: 3 plots on top row, 2 plots on bottom row
(p1 ) / (p2 | p3) / (p4 | p5)
ggsave("Phosphate(fullplots).png", width = 7, height = 9, dpi = 300)

Model_3 = lm ( PHOS ~ WL_ratio + JulianDay + group, 
               data=wlratio)
summary(Model_3)

install.packages("jtools")
library(jtools)

effect_plot(Model_3, pred = WL_ratio, data = wlratio, interval = TRUE)
effect_plot(Model_3, pred = JulianDay, data = wlratio, interval = TRUE)
effect_plot(Model_3, pred = group, data = wlratio, interval = TRUE)


######
# ALB modeling 
 var3 = glm (ALB ~ WL_ratio + JulianDay +group, 
               data=wlratio)

summary(var3) 
summary(Model_1)
summary(Model_3)

Anova(var3, type = "II")

#model-predicted means for group, averaging over WL_ratio and JulainDay 
alb= emmeans(var3, ~group)
alb_group= as.data.frame(alb)
alb_group

#WL_ratio
alb2= emmeans(var3, ~WL_ratio)
alb2_ratio= as.data.frame(alb2)
alb2_ratio

#Julian day means 
alb3= emmeans(var3, ~JulianDay)
alb3_day= as.data.frame(alb3)
alb3_day

#####
#total plot 
ggplot()+
  geom_jitter(data= wlratio, 
              aes(x=group, y=ALB),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=alb_group, 
             aes(x=group, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=alb_group, 
                aes(x=group, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Dataset", y= "Albumin(ALB)")+
  theme_classic()

######
#Combined plots ALB 
p1 = ggplot() +
  geom_jitter(data = wlratio, 
              aes(x = group, y = ALB, color = group),  
              width = 0.1, alpha = 0.5, size = 2) +
  geom_point(data = alb_group, 
             aes(x = group, y = emmean, color = group),  
             size = 2.5) +
  geom_errorbar(data = alb_group, 
                aes(x = group, ymin = lower.CL, ymax = upper.CL, color = group),  
                width = 0.1, linewidth = 0.5) +
  scale_color_manual(values = c("MME" = "coral2", "NEFSC" = "navy")) + 
  labs(x = "Dataset", y = "Albumin(g/dL)") +
  theme_classic() +
  theme(legend.position = "none")

p2 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=WL_ratio, y=ALB),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=alb2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=alb2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Albumin(g/dL)")+
  theme_classic()
p3 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=JulianDay, y=PHOS),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=alb3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=alb3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Albumin(g/dL)")+
  theme_classic()

p4 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=WL_ratio, y=ALB),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=alb2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=alb2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Albumin(g/dL)")+
  theme_classic()
p5 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=JulianDay, y=ALB),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=alb3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=alb3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Albumin(g/dL)")+
  theme_classic()

# Layout: 3 plots on top row, 2 plots on bottom row
(p1 ) / (p2 | p3) / (p4 | p5)
ggsave("Albumin(fullplots).png", width = 7, height = 9, dpi = 300)

alb4 = lm (ALB ~ WL_ratio + JulianDay +group, 
                    data=wlratio)
summary(alb4)

#######
#Creatinine (CREA) 
load4 = glm (CREA ~ WL_ratio + JulianDay +group, 
            data=wlratio)

summary(load4)

Anova(load4, type = "II")

#model-predicted means for group, averaging over WL_ratio and JulainDay 
crea= emmeans(load4, ~group)
crea_group= as.data.frame(crea)
crea_group

#WL_ratio
crea2= emmeans(load4, ~WL_ratio)
crea2_ratio= as.data.frame(crea2)
crea2_ratio

#Julian day means 
crea3= emmeans(load4, ~JulianDay)
crea3_day= as.data.frame(crea3)
crea3_day

#total plot 
ggplot()+
  geom_jitter(data= wlratio, 
              aes(x=group, y=CREA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=crea_group, 
             aes(x=group, y=emmean), 
             size=2.5, color="navy")+
  geom_errorbar(data=crea_group, 
                aes(x=group, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "navy", linewidth=0.5)+
  labs(x= "Dataset", y= "Creatinine(CREA)")+
  theme_classic()

######
#Combined plots CREA 
p1 = ggplot() +
  geom_jitter(data = wlratio, 
              aes(x = group, y = CREA, color = group),  
              width = 0.1, alpha = 0.5, size = 2) +
  geom_point(data = crea_group, 
             aes(x = group, y = emmean, color = group),  
             size = 2.5) +
  geom_errorbar(data = crea_group, 
                aes(x = group, ymin = lower.CL, ymax = upper.CL, color = group),  
                width = 0.1, linewidth = 0.5) +
  scale_color_manual(values = c("MME" = "coral2", "NEFSC" = "navy")) + 
  labs(x = "Dataset", y = "Creatinine(mg/dL)") +
  theme_classic() +
  theme(legend.position = "none")

p2 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=WL_ratio, y=CREA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=crea2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=crea2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Creatinine(mg/dL)")+
  theme_classic()

p3 <- ggplot()+
  geom_jitter(data= MME, 
              aes(x=JulianDay, y=CREA),
              width=0.1, alpha=0.5, color= "coral2", size=2 )+
  geom_point(data=crea3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=crea3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Creatinine(mg/dL)")+
  theme_classic()

p4 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=WL_ratio, y=CREA),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=crea2_ratio, 
             aes(x=WL_ratio, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=crea2_ratio, 
                aes(x=WL_ratio, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "WL_ratio", y= "Creatinine(mg/dL)")+
  theme_classic()
p5 <- ggplot()+
  geom_jitter(data= NEFSC, 
              aes(x=JulianDay, y=CREA),
              width=0.1, alpha=0.5, color= "navy", size=2 )+
  geom_point(data=crea3_day, 
             aes(x=JulianDay, y=emmean), 
             size=2.5, color="gray30")+
  geom_errorbar(data=crea3_day, 
                aes(x=JulianDay, ymin=lower.CL, ymax=upper.CL),
                width=0.1, color= "gray30", linewidth=0.5)+
  labs(x= "Julian Day", y= "Creatinine(mg/dL)")+
  theme_classic()

# Layout: 3 plots on top row, 2 plots on bottom row
(p1 ) / (p2 | p3) / (p4 | p5)
ggsave("Creatinine(fullplots).png", width = 7, height = 9, dpi = 300)

creatine = lm (CREA ~ WL_ratio + JulianDay +group, 
               data=wlratio)

summary(creatine)
