#packages used
library(haven)
library(tidyverse)
library(summarytools)
library(mde)
library(VIM)



# Preparing data sets ------------------------------------------------------

ADHS_2009 <- read_dta("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/ADHS 2009/ADHS Datasets/adult_dental_health_survey_2009.dta") 
#11380 observations

#Selecting variables
ADHS_2009 <- ADHS_2009 %>% select("Serial", "Sex", "ageband5", "EdAttn1", "EdAttn2", "EdAttn3", "IMDE_D", "IMDW_D", "IMDNI_D", 
                                  "numcav", "BPEUR", "BPEUC", "BPEUL", "BPELL", "BPELC", "BPELR", "nummiss",
                                  "Words", "Taste", "Aching", "Foods", "Self", "Tense", "Diet", "Meals", "Relax", "Embarass", "Irritabl", "Jobs", "Less", "Functin") 

#Renaming variables to match with other datasets
OHIP_Variable <- c("Words", "Taste", "Aching", "Foods", "Self", "Tense", "Diet", "Meals", "Relax", 
                   "Embarass", "Irritabl", "Jobs", "Less", "Functin")

OHIP_items <- c("TroublePronouncing", "SenseOfTaste", "AchingInYourMouth", "UncomfortableToEat", 
                "BeenSelfConscious", "YouFeltTense", "DietBeenUnsatisfactory", "InterruptMeals", 
                "DifficultToRelax", "ABitEmbarrassed", "ABitIrritable", "YourUsualJobs", 
                "LifeInGeneral", "UnableToFunction")

ADHS_2009 <- ADHS_2009 %>% 
  rename_with(~ OHIP_items, all_of(OHIP_Variable)) %>%
  rename(Gender = Sex,
         AgeGroup = ageband5,
         CavitiesCount = numcav,
         MissingCount = nummiss)

#checking correct dataset coding
view(dfSummary(ADHS_2009))
#recoding: -9 (no answer), -8 (don`t know) as NA 
ADHS_2009 <- recode_as_na(ADHS_2009, value = c("-9", "-8"))

#corroborating hypothesis that "not applicable" coding are those not examinated: 11380-4911=6469 people examined, consistent with ADHS reports
freq(ADHS_2009$MissingCount) 
freq(ADHS_2009$CavitiesCount) # had more categories than possible to see in the abbreviated version
#-1 (item not applicable) mostly present among clinical variables 
#proportions of -1 at: 
#CavitiesCount: 4911 (43.2%), MissingCount 4911 (43.2%), dentsumm 4911 (43.2%) -> 4911, consistent with amount of people that wasn`t clinically examined
#BPEUR 10970 (96.6%), BPEUC 10935 (96.3%), BPEUL 10963 (96.5%), BPELL 10960 (96.5%), BPELC 10922 (96.2%), BPELR 10969 (96.6%)

view(ctable(x=as.factor(ADHS_2009$CavitiesCount), y=as.factor(ADHS_2009$MissingCount), prop = "r")) # All  not applicable in CavitiesCount, are not applicable in MissingCount
view(ctable(x=as.factor(ADHS_2009$BPEUC), y=as.factor(ADHS_2009$CavitiesCount), prop = "r")) # All 4911 not applicable in CavitiesCount, are not applicable in BPEUC
view(ctable(x=as.factor(ADHS_2009$BPEUC), y=as.factor(ADHS_2009$MissingCount), prop = "r")) # All 4911 not applicable in MissingCount, are not applicable in BPEUC

#creating tracking variable
sum(ADHS_2009$CavitiesCount==-1) #4911, all -1 correspond to not called
ADHS_2009 <- ADHS_2009 %>% mutate(Called = case_when(
  CavitiesCount == -1 ~ "NO",
  CavitiesCount != -1 ~ "YES")) %>%
  relocate(Called, .after = Serial)

#checking correct recoding
print(as_tibble(ADHS_2009[,c("CavitiesCount", "Called")]), n=30)
print(as_tibble(ADHS_2009[is.na(ADHS_2009$Called),][,c("CavitiesCount", "Called")]), n=30) #no missings

#Creating datasets
All_OHIP <- ADHS_2009 %>%
  select("Serial", "AgeGroup", "Gender", "EdAttn1", "EdAttn2", "EdAttn3", "IMDE_D", "IMDW_D", "IMDNI_D",all_of(OHIP_items)) %>%
  mutate(across(-Serial, as.numeric))

All_Clinical <- ADHS_2009 %>%
  filter(Called == "YES") %>%
  select(-"Called") %>%
  mutate(across(-Serial, as.numeric)) %>%
  relocate(Gender, .after = AgeGroup) #6469 matches with report by UKDA about people that was examined

#removing unnecessary elements of global environment
rm(OHIP_Variable)
rm(ADHS_2009)

# Completing OHIP dataset ------------------------------------------------------


#Adding variables Missing OHIP and Total OHIP
All_OHIP <- add_column(All_OHIP,
                       Missing_OHIP = rowSums(is.na(All_OHIP[, OHIP_items])),
                       Total_OHIP = rowSums(All_OHIP[, OHIP_items]),
                       .before = "TroublePronouncing")


#deriving education variable 
#(0=no qual, 1=educational qual, 2= prof, vocational, work related qual, 3= above degree level qual)
All_OHIP <- All_OHIP %>% mutate(Ed_Level = case_when(
  EdAttn1==2 & (EdAttn2 !=1 | is.na(EdAttn2)) & (EdAttn3 !=1| is.na(EdAttn3)) ~ 0,
  EdAttn1==1 & (EdAttn2 !=1 | is.na(EdAttn2)) & (EdAttn3 !=1| is.na(EdAttn3)) ~ 1,
  EdAttn2==1 & (EdAttn3 !=1| is.na(EdAttn3)) ~ 2,
  EdAttn3==1 ~ 3)) %>%
  relocate(Ed_Level, .after = Gender)

#checking correct recoding
print(as_tibble(All_OHIP[,c("EdAttn1", "EdAttn2", "EdAttn3", "Ed_Level")]), n=30)
print(as_tibble(All_OHIP[is.na(All_OHIP$Ed_Level),][,c("EdAttn1", "EdAttn2", "EdAttn3", "Ed_Level")]), n=30)

#Removing unnecesary variables
All_OHIP <- All_OHIP %>%
  select(-"EdAttn1", -"EdAttn2", -"EdAttn3")



#Checking missin data
#Demographic variables
aggr(All_OHIP,numbers = TRUE, sortVars = TRUE) 
#IMD variables have the highest proportion of missing data
#IMDNI_D 93.68%, IMDW_D 91.25%, IMDE_D 15.14%

#the missing data patterns with only IMD missing are the most prevalent, IMD variables dropped
All_OHIP <- All_OHIP %>% select(-"IMDE_D", -"IMDW_D", -"IMDNI_D")
aggr(All_OHIP,numbers = TRUE, sortVars = TRUE) #now less than 1% missing data 
view(dfSummary(All_OHIP))




# Completing Clinical dataset ---------------------------------------------

#removing IMD variables
All_Clinical <- All_Clinical %>% select(-"IMDE_D", -"IMDW_D", -"IMDNI_D")


#Adding variables Missing OHIP and Total OHIP
All_Clinical <- add_column(All_Clinical,
                       Missing_OHIP = rowSums(is.na(All_Clinical[, OHIP_items])),
                       Total_OHIP = rowSums(All_Clinical[, OHIP_items]),
                       .before = "TroublePronouncing")

#deriving education variable 
#(0=no qual, 1=educational qual, 2= prof, vocational, work related qual, 3= above degree level qual)
All_Clinical <- All_Clinical %>% mutate(Ed_Level = case_when(
  EdAttn1==2 & (EdAttn2 !=1 | is.na(EdAttn2)) & (EdAttn3 !=1| is.na(EdAttn3)) ~ 0,
  EdAttn1==1 & (EdAttn2 !=1 | is.na(EdAttn2)) & (EdAttn3 !=1| is.na(EdAttn3)) ~ 1,
  EdAttn2==1 & (EdAttn3 !=1| is.na(EdAttn3)) ~ 2,
  EdAttn3==1 ~ 3)) %>%
  relocate(Ed_Level, .after = Gender)


#Removing unnecesary variables
All_Clinical <- All_Clinical %>%
  select(-"EdAttn1", -"EdAttn2", -"EdAttn3")


#generating categorization of clinical variable CavitiesCount (-1 not applicable, people not called for clinical examination)
descr(All_Clinical$CavitiesCount)
hist(All_Clinical$CavitiesCount) 
# given the distribution, the best categorization is 0=0 and 1=1 or more
All_Clinical <- All_Clinical %>% mutate(Cavities = case_when(
  CavitiesCount == 0 ~ "0",
  CavitiesCount >= 1 ~ "1")) %>%
  relocate(Cavities, .after = CavitiesCount)

#checking correct recoding
print(as_tibble(All_Clinical[,c("CavitiesCount", "Cavities")]), n=30)




#generating categorization of clinical variable MissingCount (-1 not applicable, people not called for clinical examination)
descr(All_Clinical$MissingCount) # q1 = 3, median =5, q3 = 9
hist(All_Clinical$MissingCount) 
# given the distribution, the categorization could be 0=0, 1to4=1, 5to9=2, 10+=3
All_Clinical <- All_Clinical %>% 
  mutate(Missing = cut(MissingCount,
                       breaks = c(0, 1, 5, 10, Inf),
                       labels = c("0", "1", "2", "3"),
                       right = FALSE)) %>%
  relocate(Missing, .after = MissingCount)


#checking correct recoding
print(as_tibble(All_Clinical[,c("MissingCount", "Missing")]), n=30)




#Checking remaining "not applicable" in periodontal index
stview(dfSummary(All_Clinical)) #minimal differences with the frequencies observed at the beginning before recoding
#BPEUR 10970 (94%), BPEUC 10935 (93.5%), BPEUL 10963 (93.8%), BPELL 10960 (93.8%), BPELC 10922 (93.3%), BPELR 10969 (93.9%)

#checking BPE variables with age  
view(ctable(x=as.factor(All_Clinical$BPEUC), y=as.factor(All_Clinical$AgeGroup), prop = "r")) # first measurements at 35 years old (age band 3)
#-1 (Not applicable) at all ages
#checking BPE variables with Missing  
view(ctable(x=as.factor(All_Clinical$BPEUC), y=as.factor(All_Clinical$Missing), prop = "r")) # high proportion on people with no missing teeth
#BPE variables discarded
All_Clinical <- All_Clinical %>%
  select(-"BPEUR", -"BPEUC", -"BPEUL", -"BPELL", -"BPELC", -"BPELR")



#Deleting incomplete OHIP observations (Exclusion criteria for factor analyses)
All_Clinical <- All_Clinical %>% 
  filter(Missing_OHIP == 0) #6469-14 = 6455 observations


#Checking missing data
aggr(All_Clinical,numbers = TRUE, sortVars = TRUE) #no missing data on clinical variables
view(dfSummary(All_Clinical))







# Saving Datasets -------------------------------------------------


##OHIP observations
All_OHIP <- All_OHIP %>%
  rename(Age = AgeGroup)

write.csv(All_OHIP, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/ADHS 2009/OHIP_ADHS.csv") 


##Clinical observations
All_Clinical <- All_Clinical %>%
  select(-"CavitiesCount", -"MissingCount", -"Missing_OHIP") %>%
  rename(Age = AgeGroup)

write.csv(All_Clinical, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/ADHS 2009/Clinical_ADHS.csv") 











