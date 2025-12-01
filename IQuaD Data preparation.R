
library(readxl)
library(dplyr)
library(tidyverse)
library(summarytools)
library(mde)
library(data.table)

# Merging all datasets with OHIP information  -----------------------------

OHIP_Variable <- paste0("SEC_4_", 1:14, sep = "")

OHIP_items <- c("TroublePronouncing", "SenseOfTaste", "AchingInYourMouth", "UncomfortableToEat", 
                "BeenSelfConscious", "YouFeltTense", "DietBeenUnsatisfactory", "InterruptMeals", 
                "DifficultToRelax", "ABitEmbarrassed", "ABitIrritable", "YourUsualJobs", 
                "LifeInGeneral", "UnableToFunction")

PQ_Base <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/Questionnaire0Baseline.xlsx")
sum(duplicated(PQ_Base$StudyNo)) #No duplicated individuals
colnames(PQ_Base) #Only useful variables are OHIP items, StudyNo and Date of questionnaire
PQ_Base <- PQ_Base %>% 
  select ("StudyNo", "DateOfQuestionnaire", all_of(OHIP_Variable)) %>%
  rename_with(~ OHIP_items, all_of(OHIP_Variable)) %>%
  dplyr::rename(QDate = DateOfQuestionnaire)
PQ_Base <- add_column(PQ_Base,
                      Dataset = "PQ_Base",
                      Timepoint = 0,
                      .after = 2)

PQ_1Year <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/Questionnaire1Year.xlsx")
sum(duplicated(PQ_1Year$StudyNo)) #No duplicated individuals
colnames(PQ_1Year) #Only useful variables are OHIP items, StudyNo and Date of questionnaire
PQ_1Year <- PQ_1Year %>% 
  select ("StudyNo", "DateOfQuestionnaire", all_of(OHIP_Variable)) %>%
  rename_with(~ OHIP_items, all_of(OHIP_Variable)) %>%
  dplyr::rename(QDate = DateOfQuestionnaire)
PQ_1Year <- add_column(PQ_1Year,
                       Dataset = "PQ_1Year",
                       Timepoint = 1,
                       .after = 2)

PQ_2Year <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/Questionnaire2Year.xlsx")
sum(duplicated(PQ_2Year$StudyNo)) #No duplicated individuals
colnames(PQ_2Year) #Only useful variables are OHIP items, StudyNo and Date of questionnaire
PQ_2Year <- PQ_2Year %>% 
  select ("StudyNo", "DateOfQuestionnaire", all_of(OHIP_Variable)) %>%
  rename_with(~ OHIP_items, all_of(OHIP_Variable)) %>%
  dplyr::rename(QDate = DateOfQuestionnaire)
PQ_2Year <- add_column(PQ_2Year,
                       Dataset = "PQ_2Year",
                       Timepoint = 2,
                       .after = 2)

PQ_3Year <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/Questionnaire3Year.xlsx")
sum(duplicated(PQ_3Year$StudyNo)) #No duplicated individuals
colnames(PQ_3Year) #Only useful variables are OHIP items, StudyNo and Date of questionnaire
PQ_3Year <- PQ_3Year %>% 
  select ("StudyNo", "DateOfQuestionnaire", all_of(OHIP_Variable)) %>%
  rename_with(~ OHIP_items, all_of(OHIP_Variable)) %>%
  dplyr::rename(QDate = DateOfQuestionnaire)
PQ_3Year <- add_column(PQ_3Year,
                       Dataset = "PQ_3Year",
                       Timepoint = 3,
                       .after = 2)

#Merging datasets
All_PQ <- bind_rows(PQ_Base, PQ_1Year, PQ_2Year, PQ_3Year)
All_PQ <- relocate(All_PQ, "QDate", .after = "Timepoint")
All_PQ<- All_PQ %>% arrange(StudyNo, Timepoint) #6412 obs

rm(PQ_Base, PQ_1Year, PQ_2Year, PQ_3Year)
rm(OHIP_Variable)

# Including patients details ----------------------------------------------

Patients <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/Patients.xlsx") #list of included patients
sum(duplicated(Patients$StudyNo)) #No duplicated individuals, 2021 patients
colnames(Patients)
Patients <- Patients %>% 
  mutate(RandomisationDate = as.Date(RandomisationDate)) %>%
  select("StudyNo", "RandomisationDate", "Eligible") 

count(Patients %>% filter(Eligible == "2")) #144 not elegible = 1877 Elegible (reported in papers)
freq(Patients$Eligible) #No missing data, no miscoding

Patients_2 <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/ParticipantDetails.xlsx")
sum(duplicated(Patients_2$StudyNo)) #No duplicated individuals, 2021 patients
colnames(Patients_2)
Patients_2 <- Patients_2 %>% 
  mutate(DateOfBirth = as.Date(DateOfBirth),
         Gender = Sex) %>%
  select("StudyNo", "DateOfBirth", "Gender") 

#Checking if both datasets have the same patients
Patients$Patients <- "Yes" 
Patients_2$Patients_2 <-  "Yes"
Overall_Patients <- full_join(Patients, Patients_2, by = join_by(StudyNo)) #same 2021
rm(Overall_Patients)

#Final Patients dataset
Patients <- full_join(Patients, Patients_2, by = "StudyNo")
Patients <- Patients %>% 
  select(c(-"Patients", -"Patients_2")) %>%
  relocate(Eligible, .after = StudyNo)
view(dfSummary(Patients)) #Everything looks ok
rm(Patients_2) #2021 included patients

#Checking if OHIP observations only have included IDs
Patients_OHIP <-  All_PQ %>% distinct(StudyNo) #patients with OHIP 1995
Patients_OHIP$OHIP <- "Yes"
Overall_Patients <- full_join(Patients, Patients_OHIP, by = join_by(StudyNo)) #same 2021, all included IDs
count(Overall_Patients %>% filter(is.na(OHIP))) #26 patients did not send questionnaires (Do not appear on OHIP datasets)
rm(Overall_Patients, Patients_OHIP)

#Adding patients details to OHIP Observations
All_PQ <- left_join(All_PQ, Patients, by="StudyNo")
All_PQ <- All_PQ %>%
  relocate("Eligible", .after = "StudyNo") %>%
  relocate(c("RandomisationDate", "DateOfBirth", "Gender"), .after = "QDate") 
All_PQ<- All_PQ %>% arrange(StudyNo, Timepoint) #6412 obs  

#Adding age to patients dataset for baseline demographic descriptions
Patients <- add_column(Patients,
                       AgeRandom = trunc((time_length(difftime(Patients$RandomisationDate, Patients$DateOfBirth), "years"))*1)/1,
                       .before = "Gender")
Patients <- Patients %>% 
  mutate(AgeGroupRandom = cut(AgeRandom,
                        breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                        labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                        right = FALSE)) %>%
  relocate(AgeGroupRandom, .after = AgeRandom)

# Correcting values  -------------------------------------------------------

view(dfSummary(All_PQ)) #1995 distinct Ids (2021 included -26 not sending questionnaires), 1321 distinct dates

#One date is year "3013"(ID 60016, PQ_Base)
All_PQ$QDate <- as.Date(All_PQ$QDate) 
All_PQ <- All_PQ %>%
  mutate(QDate = if_else(QDate == as.Date("3013-02-15"), 
                         as.Date("2013-02-15"), QDate))
summary(All_PQ$QDate) # Qdate OK


#All OHIP values have "99" values (NA)
All_PQ <- recode_as_na(All_PQ,
                             subset_cols = all_of(OHIP_items),
                             value = c("99"))

#check if participants have duplicated time points
All_PQ %>%
  group_by(StudyNo, Timepoint) %>%
  filter(n() > 1) #No repeated timepoints

view(dfSummary(All_PQ)) #cheking if evrything is ok: 1995 distinct Ids, 1320 distinct dates




# Completing Datasets -----------------------------------------------------


#Adding variables Missing OHIP and Total OHIP
All_PQ <- add_column(All_PQ,
                     Missing_OHIP = rowSums(is.na(All_PQ[, OHIP_items])),
                     Total_OHIP = rowSums(All_PQ[, OHIP_items]),
                     .before = "TroublePronouncing")


#Completing QDate (I will need it for linking clinical variables)
All_PQ <- All_PQ %>% 
  group_by(StudyNo) %>%
  mutate(QDate_2 = case_when(
    Timepoint == 0 ~ RandomisationDate,
    Timepoint == 1 ~ (RandomisationDate + years(1)),
    Timepoint == 2 ~ (RandomisationDate + years(2)),
    Timepoint == 3 ~ (RandomisationDate + years(3)))) %>%
  ungroup() %>%
  relocate(QDate_2, .after = QDate)

All_PQ <- All_PQ %>% mutate(QDate = coalesce(QDate, QDate_2))

#Survey could not have been sent before the designated year according to randomization
All_PQ <- All_PQ %>%
  mutate(QDate = ifelse(QDate >= QDate_2, QDate, QDate_2),
         QDate = as.Date(QDate)) 

#check if QDates are correct in order  
QDate_Problem <- All_PQ %>%
  select(c("StudyNo", "Timepoint", "QDate", "QDate_2")) %>%
  group_by(StudyNo) %>% #If don`t group by StudyNo it gives me "FALSE" for timepoint 0
  mutate(QDateOK_order = ifelse(lag(QDate) < QDate, TRUE, FALSE)) %>%
  filter(any(QDateOK_order == FALSE))#for this the dataset needs to be sorted by Timepoint

#No problems with QDate
rm(QDate_Problem)


#Age
All_PQ <- add_column(All_PQ,
                     AgeOHIP = trunc((time_length(difftime(All_PQ$QDate, All_PQ$DateOfBirth), "years"))*1)/1, 
                           .before = "Gender")

All_PQ <- All_PQ %>% 
  mutate(AgeGroupOHIP = cut(AgeOHIP,
                        breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                        labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                        right = FALSE)) %>%
  relocate(AgeGroupOHIP, .after = AgeOHIP)


#removing unnecesarry variables
rm(OHIP_items)
All_PQ <- All_PQ %>% select(c(-"QDate_2", -"RandomisationDate", -"DateOfBirth"))

view(dfSummary(All_PQ)) #cheking if evrything is ok: 1995 distinct Ids



# Inclusion and exclusion OHIP -------------------------------------------------


#Starting with 1995 distinct ID (from 2021 included) and 6412 obs


#Checking if not elegible patients have OHIP observations
Not_Included <- Patients %>% filter(Eligible == "2") #144 not elegible  
Not_Included_PQ <- All_PQ %>% filter(StudyNo %in% Not_Included$StudyNo)
count(Not_Included_PQ %>% distinct(StudyNo)) #141 were not elegible but are on the OHIP files 
freq(Not_Included_PQ$Missing_OHIP) #93% are full OHIP observations, all Missing OHIP are third year controls
rm(Not_Included, Not_Included_PQ)
#Not valid as exclusion criteria
Patients <- Patients %>% select(-"Eligible")
All_PQ <- All_PQ %>% select(-"Eligible")


#Without OHIP information
All_PQ <- All_PQ %>% filter(Missing_OHIP != "14")  
view(dfSummary(All_PQ)) #1987 distinct ID, lost 8 patients in the dataset

#Ending with 6161 observations and 1987 distinct ID



# Loading Clinical Datasets to extract variables --------------------------

#I have to load the data like this otherwise it reads columns with less observations as logical vectors

Clinical_Baseline <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/ClinicalMeasurementBaseline.xlsx", 
                                          col_types = c("numeric", "date", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric"))
Clinical_Baseline$ExamDate <- as.Date(Clinical_Baseline$ExamDate) 


Clinical_FollowUp <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/IQuaD Datasets/ClinicalMeasurementFollowUp.xlsx", 
                                          col_types = c("numeric", "date", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric", "numeric", "numeric", 
                                                        "numeric"))
Clinical_FollowUp$ExamDate <- as.Date(Clinical_FollowUp$ExamDate) 

#List of gum surfaces in periodontal exam
Gum_side <- c("Mesiobuccal", "Midbuccal" , "Distobuccal", "Mesiolingual", "Midlingual", "Distolingual")
Tooth <- c(11:18, 21:28, 31:38, 41:48)
Surface_gum <- c() #list of variables

for (side in Gum_side) {
  for (number in Tooth) 
    Surface_gum <- c(Surface_gum, paste(side, number, sep = ""))
}


# Preparing Clinical Baseline Dataset ----------------------------------------------


#exploring the dataset
view(dfSummary(Clinical_Baseline)) #Exam dates seem fine, no information on cavities, all variables numerical OK

#checking if StudyNo variable is useful as linking variable for the next calculations
sum(duplicated(Clinical_Baseline$StudyNo))#No repited ID 


#Missing teeth 
Clinical_Baseline <- Clinical_Baseline %>%
  rowwise %>% 
  mutate(MissingCount = sum(c_across(starts_with("MT")) == 1, na.rm = TRUE),#counting number of missings
         isNAMissing = sum(is.na(c_across(starts_with("MT"))))) #tracking variable to know when none of the teeth was recorded
Clinical_Baseline$MissingCountOK <- Clinical_Baseline$MissingCount + Clinical_Baseline$isNAMissing #everything =32 ok
#Observations were record as 1 or NA (not 1-0), so 32 NA might just mean complete denture


#Missing teeth groups (0=0, 1to4=1, 5to9=2, 10+=3)
Clinical_Baseline <- Clinical_Baseline %>% 
  mutate(Missing = cut(MissingCount,
                       breaks = c(0, 1, 5, 10, Inf),
                       labels = c("0", "1", "2", "3"),
                       right = FALSE)) %>%
  relocate(Missing, .after = MissingCount)


#Perio
Clinical_Baseline <- Clinical_Baseline %>%
  rowwise %>% 
  mutate(Perio = if_else(any(c_across(Surface_gum) >=3, na.rm = TRUE), "1", "0"),#checking if any had BPE above 3 (as indicated in the definition of the data dictionary)
         isNAPerio = sum(is.na(c_across(Surface_gum))))  #tracking variable to know when none of the tooth was recorded,
#maximum NA surfaces was 180, meaning that at least 12 surfaces were recorded (Total 192)


#Final Dataset
Clinical_Baseline <-  Clinical_Baseline %>%
  select("StudyNo", "ExamDate", "MissingCount", "Missing", "Perio") %>%
  add_column(Clinical_Dataset = "Baseline",
             .after = "StudyNo")

view(dfSummary(Clinical_Baseline)) #No missing data on any variable



#Adding age
Clinical_Baseline <- Clinical_Baseline %>%
  left_join(Patients %>% select(StudyNo, DateOfBirth), by = "StudyNo") 
Clinical_Baseline <- Clinical_Baseline %>% 
  add_column(AgeClinical = trunc((time_length(difftime(Clinical_Baseline$ExamDate, Clinical_Baseline$DateOfBirth), "years"))*1)/1)
Clinical_Baseline <- Clinical_Baseline %>%
  mutate(AgeGroupClinical = cut(AgeClinical,
                                breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                                labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                                right = FALSE)) %>%
  relocate(c("AgeClinical", "AgeGroupClinical"), .before = MissingCount) %>%
  select(-"DateOfBirth")


# Preparing Clinical FollowUP Dataset ----------------------------------------------


#exploring the dataset
view(dfSummary(Clinical_FollowUp)) #Exam dates seem fine, no information on cavities, all variables numerical OK

#checking if StudyNo variable is useful as linking variable for the next calculations
sum(duplicated(Clinical_FollowUp$StudyNo))#No repited ID 


#Missing teeth 
Clinical_FollowUp <- Clinical_FollowUp %>%
  rowwise %>% 
  mutate(MissingCount = sum(c_across(starts_with("MT")) == 1, na.rm = TRUE),#counting number of missings
         isNAMissing = sum(is.na(c_across(starts_with("MT"))))) #tracking variable to know when none of the teeth was recorded
Clinical_FollowUp$MissingCountOK <- Clinical_FollowUp$MissingCount + Clinical_FollowUp$isNAMissing #everything =32 ok
#Observations were record as 1 or NA (not 1-0), so 32 NA might just mean complete denture


#Missing teeth groups (0=0, 1to4=1, 5to9=2, 10+=3)
Clinical_FollowUp <- Clinical_FollowUp %>% 
  mutate(Missing = cut(MissingCount,
                       breaks = c(0, 1, 5, 10, Inf),
                       labels = c("0", "1", "2", "3"),
                       right = FALSE)) %>%
  relocate(Missing, .after = MissingCount)


#Perio
Clinical_FollowUp <- Clinical_FollowUp %>%
  rowwise %>% 
  mutate(Perio = if_else(any(c_across(Surface_gum) >=3, na.rm = TRUE), "1", "0"),#checking if any had BPE above 3 (as indicated in the definition of the data dictionary)
         isNAPerio = sum(is.na(c_across(Surface_gum))))  #tracking variable to know when none of the tooth was recorded,

#3 patients had 192 missings, indicating that no surface was recorded
Clinical_FollowUp <- Clinical_FollowUp %>% mutate(Perio = case_when(
  isNAPerio >= 192 ~ NA,
  isNAPerio <= 191 ~ Perio)) #coding as NA for those that did not have any observation on any surface



#Final Dataset
Clinical_FollowUp <-  Clinical_FollowUp %>%
  select("StudyNo", "ExamDate", "MissingCount", "Missing", "Perio", "BPE1", "BPE2", "BPE3", "BPE4", "BPE5", "BPE6")
#Na Perio also doesnt't have BPE so I can't derive the variable like that either

Clinical_FollowUp <-  Clinical_FollowUp %>%
  select(-"BPE1", -"BPE2", -"BPE3", -"BPE4", -"BPE5", -"BPE6") %>%
  add_column(Clinical_Dataset = "Follow_Up",
             .after = "StudyNo")

view(dfSummary(Clinical_FollowUp)) #5 Missing ExamDates

#5 missing ExamDate
Clinical_FollowUp$ExamDate <- as.Date(Clinical_FollowUp$ExamDate) 
Clinical_FollowUp %>% filter(is.na(ExamDate)) #32026, 41012, 42003, 73010, 83003

Clinical_Baseline %>% 
  filter(StudyNo %in% c(32026, 41012, 42003, 73010, 83003)) 
#All have baseline observations:
#32026 = 2012
#41012 = 2012
#42003 = 2012 
#73010 = 2013
#83003 = 2013

#Obtaining year from OHIP observations 
All_PQ %>% 
  filter(StudyNo %in% c(32026, 41012, 42003, 73010, 83003)) 
#possible to match to last year obs because they are in different years than baseline clinical observations (Timepoint 0)
#32026 last obs = obs 3 in 2015-09-04
#41012 last obs = obs 2 in 2014-11-06
#42003 last obs = obs 2 in 2014-11-28 
#73010 last obs = obs 3 in 2016-03-09
#83003 last obs = obs 1 in 2014-07-11 

#Replacing observations in clinical dataset (1413 obs of 7 variables)
Clinical_FollowUp <- Clinical_FollowUp %>%
  mutate(ExamDate = if_else(StudyNo == 32026, as.Date("2013-08-08"), ExamDate)) %>%
  mutate(ExamDate = if_else(StudyNo == 41012, as.Date("2014-11-06"), ExamDate)) %>%
  mutate(ExamDate = if_else(StudyNo == 42003, as.Date("2014-11-28"), ExamDate)) %>%
  mutate(ExamDate = if_else(StudyNo == 73010, as.Date("2016-03-09"), ExamDate)) %>%
  mutate(ExamDate = if_else(StudyNo == 83003, as.Date("2014-07-11"), ExamDate))

view(dfSummary(Clinical_FollowUp)) #0 missing exam, 1413 obs of 6 variables


#Adding age
Clinical_FollowUp <- Clinical_FollowUp %>%
  left_join(Patients %>% select(StudyNo, DateOfBirth), by = "StudyNo") 
Clinical_FollowUp <- Clinical_FollowUp %>% 
  add_column(AgeClinical = trunc((time_length(difftime(Clinical_FollowUp$ExamDate, Clinical_FollowUp$DateOfBirth), "years"))*1)/1)
Clinical_FollowUp <- Clinical_FollowUp %>%
  mutate(AgeGroupClinical = cut(AgeClinical,
                                breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                                labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                                right = FALSE)) %>%
  relocate(c("AgeClinical", "AgeGroupClinical"), .before = MissingCount) %>%
  select(-"DateOfBirth")


# Adding clinical observations to OHIP for rasch analyses ---------------------------------------------

#Adding extra variable so I don't loose the exam date when merging with QDate
All_PQ <- All_PQ %>%
  add_column(OHIPDate = All_PQ$QDate, .after = "QDate")

Clinical_Baseline <- Clinical_Baseline %>%
  add_column(EDate = Clinical_Baseline$ExamDate, .after = "ExamDate")

Clinical_FollowUp <- Clinical_FollowUp %>%
  add_column(EDate = Clinical_FollowUp$ExamDate, .after = "ExamDate")


#Merging the OHIP observation closest to the exam date for each clinical dataset

setDT(All_PQ) #setDT allows me to use roll nearest
setDT(Clinical_Baseline)
setDT(Clinical_FollowUp) 

Clinical_1 <- All_PQ[Clinical_Baseline, on=.(StudyNo, QDate = ExamDate), roll="nearest"] #2020 values OK
Clinical_2 <- All_PQ[Clinical_FollowUp,on=.(StudyNo, QDate = ExamDate), roll="nearest"] #1413 values OK

All_Clinical <- bind_rows(Clinical_1, Clinical_2) %>% 
  arrange(StudyNo, Timepoint) %>%
  mutate(YearDiff = round(difftime(EDate, OHIPDate, units = "weeks"))) %>%
  relocate("Dataset", "Clinical_Dataset", "Timepoint", "QDate", "OHIPDate", "EDate", 
           "YearDiff", "AgeOHIP", "AgeClinical", "AgeGroupOHIP", "AgeGroupClinical", "Gender", 
           .before = "Missing_OHIP") #2020+1413 = 3433 obs OK

#Delete patients that did not have any OHIP observation
stview(dfSummary(All_Clinical)) #41 don't have OHIP dataset
All_Clinical <- All_Clinical %>%
  filter(!is.na(Dataset)) #3433-41 = 3392 observations

#Deleting incomplete OHIP observations (Exclusion criteria for factor analyses)
All_Clinical <- All_Clinical %>% 
  filter(Missing_OHIP == 0) #3392-100 = 3292 observations
n_distinct(All_Clinical$StudyNo) #1958 participants with clinical and complete OHIP observations


#Deleting patients whose clinical observations do not correlate to the OHIP observation 
#more than 2 years of difference between clinical assessment and OHIP 
All_Clinical <- All_Clinical %>%
  filter(!(Timepoint %in% c("0", "1") & Clinical_Dataset == "Follow_Up")) %>%
  filter(!(Timepoint %in% c("2", "3") & Clinical_Dataset == "Baseline")) #3157 left


#Check repeated timepoints for the same patient
All_Clinical %>% 
  group_by(StudyNo, Timepoint) %>%
  filter(n() > 1) #no repeated timepoints per patient

stview(dfSummary(All_Clinical)) #all OK, 1954 patients
rm(Clinical_1, Clinical_2, Clinical_Baseline, Clinical_FollowUp)


# Cleaning final datasets and saving -------------------------------------------------


##Patients

Patients <- Patients %>%
  select(-"RandomisationDate", -"DateOfBirth", -"AgeRandom") %>%
  dplyr::rename(Age = AgeGroupRandom)

write.csv(Patients, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/Patients_IQuaD.csv") 


##OHIP observations
All_PQ <- All_PQ %>%
  select(-"Dataset", -"QDate", -"OHIPDate", -"AgeOHIP") %>%
  dplyr::rename(Age = AgeGroupOHIP)

write.csv(All_PQ, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/OHIP_IQuaD.csv") 


##Clinical observations
All_Clinical <- All_Clinical %>%
  select(-"Dataset", -"Clinical_Dataset", -"Timepoint", -"QDate", -"OHIPDate", -"EDate", 
         -"AgeOHIP", -"AgeClinical", -"AgeGroupClinical", -"Missing_OHIP", -"MissingCount") %>%
  relocate(c("Missing", "Perio"), .after = Gender)  %>%
  dplyr::rename(Age = AgeGroupOHIP)

write.csv(All_Clinical, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/IQuaD/Clinical_IQuaD.csv") 



