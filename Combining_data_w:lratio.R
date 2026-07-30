#Caroline Salvatierra 
#Thesis 

#Rehab 
blood_data_admit= read.csv("cleaned_data_rehab.csv")

#remove incomplete cases
blood_comp = blood_data_admit[complete.cases(blood_data_admit[,14:54]),]

#####Removes juveniles and yearlings from data 
blood_comp = blood_comp %>%
  filter(!MMoME.Stranding.Database..Age.Class %in% c("Juvenile", "Yearling"))

#rename columns for easier manipulation
blood_comp <- blood_comp %>%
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

#create ratio variable for weight and length 
blood_comp$WL_ratio = blood_comp$Weight / blood_comp$Length

#remove N/A (1 individual without weight or length)
blood_comp = blood_comp[complete.cases(blood_comp[,14:55]),]

#Look at Variation vs. Julian date 
blood_comp$Ob_Date <- parse_date_time(blood_comp$Ob_Date,
                                      orders = c("ymd", "mdy"))

blood_comp$Ob_Date = as.Date(blood_comp$Ob_Date)

#Compute intake dates to Julian Day 
blood_comp$JulianDay <- as.numeric(format(blood_comp$Ob_Date, "%j"))

########
#wild caught data 

wild= read.csv("cleaned_wild.csv")
#remove any cases with missing information 
wild_comp= wild[complete.cases(wild[, 15:58]),]

#creates ratio of weight vs length
wild_comp$WL_ratio = wild_comp$Weight / wild_comp$Length

#remove N/A (1 individual without weight or length)
wild_comp = wild_comp[complete.cases(wild_comp[,14:59]),]

#standardize dates 
wild_comp$Ob_Date <- parse_date_time(wild_comp$Ob_Date,
                                     orders = c("ymd", "mdy"))
wild_comp$Ob_Date = as.Date(wild_comp$Ob_Date)

#Compute intake dates to Julian Day 
wild_comp$JulianDay <- as.numeric(format(wild_comp$Ob_Date, "%j"))

#Combine datasets 
ratio.dataset= bind_rows(wild_comp, blood_comp)
#save dataset 
write_csv(ratio.dataset, "fulldat.ratio.csv")
