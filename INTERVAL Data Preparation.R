
#Packages used
library(readxl)
library(tidyverse)
library(dplyr)
library(mde)
library(summarytools)
library(data.table)



# Merging all datasets with OHIP observations  ----------------------------

OHIP_items <- c("TroublePronouncing", "SenseOfTaste", "AchingInYourMouth", "UncomfortableToEat", 
                "BeenSelfConscious", "YouFeltTense", "DietBeenUnsatisfactory", "InterruptMeals", 
                "DifficultToRelax", "ABitEmbarrassed", "ABitIrritable", "YourUsualJobs", 
                "LifeInGeneral", "UnableToFunction")

Base <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblBaselineQuestionnaire.xlsx") 
sum(duplicated(Base$StudyNo)) #No duplicated individuals
colnames(Base)
Base <- Base %>% select ("StudyNo", "QDate", OHIP_items)
Base <- add_column(Base, 
                   Dataset = "Base", 
                   Timepoint = 0,
                   .after = 2)


Base_1YearV4 <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblBaselineQuestionnaire1YearV4.xlsx")
sum(duplicated(Base_1YearV4$StudyNo)) #No duplicated individuals
colnames(Base_1YearV4)
Base_1YearV4 <- Base_1YearV4 %>% select ("StudyNo", "QDate", OHIP_items)
Base_1YearV4 <- add_column(Base_1YearV4, 
                           Dataset = "Base_1YearV4", 
                           Timepoint = 1,
                           .after = 2)


Base_2YearV4 <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblBaselineQuestionnaire2YearV4.xlsx")
sum(duplicated(Base_2YearV4$StudyNo)) #No duplicated individual
colnames(Base_2YearV4)
Base_2YearV4 <- Base_2YearV4 %>% select ("StudyNo", "QDate", OHIP_items)
Base_2YearV4 <- add_column(Base_2YearV4, 
                           Dataset = "Base_2YearV4", 
                           Timepoint = 2,
                           .after = 2)


Base_3YearV4 <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblBaselineQuestionnaire3YearV4.xlsx")
sum(duplicated(Base_3YearV4$StudyNo)) #No duplicated individuals
colnames(Base_3YearV4)
Base_3YearV4 <-Base_3YearV4 %>% select ("StudyNo", "QDate", OHIP_items)
Base_3YearV4 <- add_column(Base_3YearV4, 
                           Dataset = "Base_3YearV4", 
                           Timepoint = 3,
                           .after = 2)


Base_V4 <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblBaselineQuestionnaireV4.xlsx")
sum(duplicated(Base_V4$StudyNo)) #No duplicated individuals
colnames(Base_V4)
Base_V4 <- Base_V4 %>% select ("StudyNo", "QDate", OHIP_items)
Base_V4 <- add_column(Base_V4, 
                      Dataset = "Base_V4", 
                      Timepoint = 0,
                      .after = 2)


PQ <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblPatientQuestionnaire.xlsx")
sum(duplicated(PQ$StudyNo)) #No duplicated individuals
colnames(PQ)
PQ <- PQ %>% select ("StudyNo","QDate", OHIP_items)
PQ <- add_column(PQ, 
                 Dataset = "PQ", 
                 Timepoint = 1,
                 .after = 2)


PQ_2year <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblPatientQuestionnaire_2year.xlsx")
sum(duplicated(PQ_2year$StudyNo)) #No duplicated individuals
colnames(PQ_2year)
PQ_2year <- PQ_2year %>% select ("StudyNo","QDate", OHIP_items)
PQ_2year <- add_column(PQ_2year, 
                       Dataset = "PQ_2year", 
                       Timepoint = 2,
                       .after = 2)


PQ_3year <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblPatientQuestionnaire_3year.xlsx")
sum(duplicated(PQ_3year$StudyNo)) #No duplicated individuals
colnames(PQ_3year)
PQ_3year <- PQ_3year %>% select ("StudyNo","QDate", OHIP_items)
PQ_3year <- add_column(PQ_3year, 
                       Dataset = "PQ_3year", 
                       Timepoint = 3,
                       .after = 2)


Followup_V5 <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblFollowupQuestionnaireV5.xlsx")
sum(duplicated(Followup_V5$StudyNo)) #3147 repeated IDs observations 
sum(duplicated(Followup_V5)) #But no duplicated records
colnames(Followup_V5)
Followup_V5 <- Followup_V5 %>% select ("StudyNo","QDate", "Timepoint", OHIP_items)
Followup_V5 <- add_column(Followup_V5, Dataset = "Followup_V5", .after = 2)


All_datasets <- bind_rows(Base, Base_1YearV4, Base_2YearV4, Base_3YearV4, Base_V4, PQ, PQ_2year, PQ_3year, Followup_V5)
All_datasets <- relocate(All_datasets, c("Dataset", "Timepoint", "QDate"), .before = "TroublePronouncing")
All_datasets <- All_datasets %>% arrange(StudyNo, Timepoint)

rm(Base, Base_1YearV4, Base_2YearV4, Base_3YearV4, Base_V4, PQ, PQ_2year, PQ_3year, Followup_V5)



# Including patients details ----------------------------------------------

Patients <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblPatients.xlsx") #list of included patients
sum(duplicated(Patients$StudyNo)) #No duplicated individuals, 2372 patients (List of included patients)
colnames(Patients)
Patients <- Patients %>% 
  select("StudyNo",  "DoB", "RandomisationDate", "ScreeningNo") %>%  
  dplyr::rename(DateOfBirth = DoB)  %>%
  mutate(DateOfBirth = as.Date(DateOfBirth),
         RandomisationDate = as.Date(RandomisationDate))

Screening <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblScreeningLog.xlsx")
sum(duplicated(Screening$ScreeningID)) #No duplicated individuals, 2547 patients (-175)
colnames(Screening)
Screening <- Screening %>% 
  select("ScreeningID", "Gender") %>%
  dplyr::rename("ScreeningNo" = "ScreeningID")

#Final Patients dataset
Patients <- left_join(Patients, Screening, by= "ScreeningNo") 
Patients <- recode_as_na(Patients,
                         subset_cols = c("Gender"),
                         value = c("99"))
Patients <- Patients %>% select(-ScreeningNo)
stview(dfSummary(Patients)) #everything looks ok
rm(Screening)


#Checking if OHIP observations only have included IDs
Patients_included <- Patients %>% distinct(StudyNo)#2372 included patients
Patients_included$Patient <- "Yes" 
Patients_OHIP <-  All_datasets %>% distinct(StudyNo) #patients with OHIP 2288
Patients_OHIP$OHIP <- "Yes"
Overall_patients <- full_join(Patients_included, Patients_OHIP, by = join_by(StudyNo)) #same 2372

Overall_patients[is.na(Overall_patients$Patient),] #21053 is not a patient but is on the OHIP files (i.e missing on the patient files)
All_datasets <- All_datasets %>% filter(StudyNo != "21053")  # 21053 deleted from all_datasets

rm(Overall_patients, Patients_included, Patients_OHIP)


#Adding patients details to OHIP Observations
All_datasets <- All_datasets %>%
  left_join(Patients, by ="StudyNo") %>%
  relocate(Gender, .before = TroublePronouncing) %>%
  relocate(RandomisationDate, .before = QDate) %>%
  relocate(DateOfBirth, .after = QDate)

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


# Correcting values -------------------------------------------------------


stview(dfSummary(All_datasets)) #2287 distinct Ids, 1937 distinct dates


#Qdate has one date "2103" (ID 43019, database Base)
All_datasets$QDate <- as.Date(All_datasets$QDate) 
All_datasets <- All_datasets %>%
  mutate(QDate = if_else(QDate == as.Date("2103-08-08"), 
                         as.Date("2013-08-08"), QDate))
summary(All_datasets$QDate) # Qdate OK


#all OHIP variables have values 99
All_datasets <- recode_as_na(All_datasets,
                             subset_cols = c(OHIP_items),
                             value = c("99"))


#check if participants have duplicated time points
repeated_values <- All_datasets %>%
  group_by(StudyNo, Timepoint) %>%
  filter(n() > 1)  #48 repeated, Many of the repeated time points are all NA without QDate
to_delete <- repeated_values %>%
  filter(if_all(all_of(OHIP_items), is.na) & is.na(QDate)) # 23 removed observations with NA in all OHIP variables
repeated_values <- setdiff(repeated_values,to_delete) #deleting rows, leaves rows that are in repeated but not in to_delete
repeated_values %>% filter(duplicated(StudyNo) | duplicated(StudyNo, fromLast = TRUE)) #only ID 23019 is repeated, but there are differences in the OHIP answers meaning that this is not duplicated
All_datasets %>% filter(StudyNo == "23019") #Timepoint from Followup_v5 2015-10-20 should be 3 instead of 2

All_datasets <- setdiff(All_datasets,to_delete) #deleting rows, leaves rows that are in all_datasets but not in to_delete
All_datasets[All_datasets$StudyNo=="23019" & All_datasets$QDate=="2015-10-20", "Timepoint"] <- 3 # recoding wrong timepoint

rm(repeated_values, to_delete)


stview(dfSummary(All_datasets)) #cheking if evrything is ok: 2281 distinct Ids, 1936 distinct dates

# Completing datasets -----------------------------------------------------

#Adding variables Missing OHIP and Total OHIP
All_datasets <- add_column(All_datasets, 
                           Missing_OHIP = rowSums(is.na(All_datasets[, OHIP_items])),
                           Total_OHIP = rowSums(All_datasets[, OHIP_items]),
                           .before = "TroublePronouncing")


#Completing QDate (I will need it for linking clinical variables)
All_datasets <- All_datasets %>% 
  group_by(StudyNo) %>%
  mutate(QDate_2 = case_when(
    Timepoint == 0 ~ RandomisationDate,
    Timepoint == 1 ~ (RandomisationDate + years(1)),
    Timepoint == 2 ~ (RandomisationDate + years(2)),
    Timepoint == 3 ~ (RandomisationDate + years(3)),
    Timepoint == 4 ~ (RandomisationDate + years(4)))) %>%
  ungroup() %>%
  relocate(QDate_2, .after = QDate)

All_datasets <- All_datasets %>% mutate(QDate = coalesce(QDate, QDate_2))

#Survey could not have been sent before the designated year according to randomization
All_datasets <- All_datasets %>%
  mutate(QDate = ifelse(QDate >= QDate_2, QDate, QDate_2),
         QDate = as.Date(QDate)) 
  
#check if QDates are correct in order  
QDate_Problem <- All_datasets %>%
  select(c("StudyNo", "Timepoint", "QDate", "QDate_2")) %>%
  group_by(StudyNo) %>% #If don`t group by StudyNo it gives me "FALSE" for timepoint 0
  mutate(QDateOK_order = ifelse(lag(QDate) < QDate, TRUE, FALSE)) %>%
  filter(any(QDateOK_order == FALSE))#for this the dataset needs to be sorted by Timepoint

# 55054 timepoint 1 and 2 have the same date, not changed
#impossible to know if participant sent both questionnaires at the same time or dates are wrong

rm(QDate_Problem)



#Age
All_datasets <- add_column(All_datasets, 
                           AgeOHIP = trunc((time_length(difftime(All_datasets$QDate, All_datasets$DateOfBirth), "years"))*1)/1,
                           .before = "Gender")

All_datasets <- All_datasets %>% 
  mutate(AgeGroupOHIP = cut(AgeOHIP,
                        breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                        labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                        right = FALSE)) %>%
  relocate(AgeGroupOHIP, .after = AgeOHIP)


#removing unnecesarry variables
rm(OHIP_items)
All_datasets <- All_datasets %>% select(c(-"QDate_2", -"RandomisationDate", -"DateOfBirth"))


stview(dfSummary(All_datasets)) #checking that nothing unwanted changed: all good




# Inclusion and exclusion OHIP -------------------------------------------------


#Starting with 8866 distinct values and 2287 distinct ID (from 2372 included)


#Without OHIP information
All_datasets <- All_datasets %>% filter(Missing_OHIP != "14")  
stview(dfSummary(All_datasets)) #2286 distinct ID, lost 1 patients in the dataset


#Ending with 8818 observations and 2286 distinct ID


# Loading clinical datasets to extract variables --------------------------

#I have to load the data llike this otherwise it reads coumns with to less observations as logical vectors
Base_Clinical_charts <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblCariesAndPeriodontalCharts.xlsx", 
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
                                                 "numeric", "numeric", "numeric"))

Base_Clinical_charts$ExamDate <- as.Date(Base_Clinical_charts$ExamDate) 

Clinical_charts_4Year <- read_excel("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/INTERVAL Datasets/tblCariesAndPeriodontalCharts_4Year.xlsx", 
                                    col_types = c("numeric", "date", "text", 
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


Clinical_charts_4Year$ExamDate <- as.Date(Clinical_charts_4Year$ExamDate) 


#List of tooth surfaces in cavities exam
Tooth_side <- c("L", "B" , "D", "O", "M")
Tooth <- c(11:18, 21:28, 31:38, 41:48)
Surface_tooth <- c()

for (letter in Tooth_side) {
  for (number in Tooth) {
    if (letter == "O" && (number %% 10 == 1 || number %% 10 == 2 || number %% 10 == 3)) {
      next
    }
    Surface_tooth <- c(Surface_tooth, paste(letter, number, sep = ""))
  }
}


#List of gum surfaces in periodontal exam
Gum_side <- c("Mesiobuccal", "Midbuccal" , "Distobuccal", "Mesiolingual", "Midlingual", "Distolingual")
Tooth <- c(11:18, 21:28, 31:38, 41:48)
Surface_gum <- c() #list of variables

for (side in Gum_side) {
  for (number in Tooth) 
    Surface_gum <- c(Surface_gum, paste(side, number, sep = ""))
}


# Preparing Base Clinical Chart Dataset  -------------------------------------------


#exploring the dataset
stview(dfSummary(Base_Clinical_charts)) #Exam dates seem fine, all variables numerical OK

#checking if ID (Observation) variable is useful as linking variable for the next calculations
sum(duplicated(Base_Clinical_charts$Id))#No repited ID 



#Number of cavities: I had to do it in a separate dataset so
#(ends_with(as.character(tooth_num) only consider the variables related to cavities and not perio

Cavities_Base <- Base_Clinical_charts %>%
  select("Id", all_of(Surface_tooth)) #148 surface variables

for (tooth_num in Tooth) {
  col_name <- paste0("Cavities_", tooth_num)
  Cavities_Base <- Cavities_Base %>%
    rowwise %>%
    mutate(!!col_name := sum(c_across(ends_with(as.character(tooth_num))) %in% c(5,6), na.rm = FALSE))
} #calculating number of surfaces per tooth with cavities (code 5 or 6),!! and := indicates to do it in a loop 

Cavities_Base <-  Cavities_Base %>%
  rowwise %>% 
  mutate(CavitiesCount = sum(c_across(starts_with("Cavities_"))), #calculating number of teeth with at least one surface with a cavity
         Cavities = if_else(any(c_across(starts_with("Cavities_")) %in% c(5,6)), "1", "0"),
         isNA = sum(is.na(c_across(all_of(Surface_tooth)))))#Deriving grouping variable

#coding as NA for those that did not have any observation on any surface (isNA = 148)
Cavities_Base <- Cavities_Base %>% 
  mutate(CavitiesCount = case_when(isNA >= 148 ~ NA, isNA <= 147 ~ CavitiesCount),
         Cavities = case_when(isNA >= 148 ~ NA, isNA <= 147 ~ Cavities)) 

Cavities_Base <-  Cavities_Base %>%
  select("Id", "CavitiesCount", "Cavities") #creating dataset to merge column

Base_Clinical_charts <- left_join(Base_Clinical_charts,  Cavities_Base, by = "Id") #adding column to original dataset
rm(Cavities_Base)



#Missing teeth 

Base_Clinical_charts <- Base_Clinical_charts %>%
  rowwise %>% 
  mutate(MissingCount = sum(c_across(starts_with("TC")) %in% c(97,98), na.rm = TRUE),#counting number of missings (usint tooth code instead of MT because MT is only available for quadrant 2 and 4)
         isNAMissing = sum(is.na(c_across(starts_with("TC")))),
         notMissing = sum(c_across(starts_with("TC")) %in% c(0,1,99), na.rm = TRUE)) #tracking variable to know when none of the teeth was recorded
Base_Clinical_charts$MissingCountOK <- Base_Clinical_charts$MissingCount + Base_Clinical_charts$isNAMissing + Base_Clinical_charts$notMissing #everything =32 ok

#coding as NA for those that did not have any observation on any tooth
Base_Clinical_charts <- Base_Clinical_charts %>% 
  mutate(MissingCount = case_when(isNAMissing >= 32 ~ NA, isNAMissing <= 31 ~ MissingCount)) 

#Missing teeth groups (0=0, 1to4=1, 5to9=2, 10+=3)
Base_Clinical_charts <- Base_Clinical_charts %>% 
  mutate(Missing = cut(MissingCount,
                       breaks = c(0, 1, 5, 10, Inf),
                       labels = c("0", "1", "2", "3"),
                       right = FALSE)) %>%
  relocate(Missing, .after = MissingCount)



#Periodontal disease: Perio yes no (any 3 or 4),  

Base_Clinical_charts <- Base_Clinical_charts %>%
  rowwise %>% 
  mutate(Perio = if_else(any(c_across(starts_with("BPE")) %in% c(3,4)), "1", "0"), #checking if any had BPE above 3 (pocket depth 3 to 5 mm)
         isNAPerio = sum(is.na(c_across(starts_with("BPE"))))) #tracking variable to know when none of the teeth was recorded

Base_Clinical_charts <- Base_Clinical_charts %>% 
  mutate(Perio = case_when(
    isNAPerio == 6 ~ NA,
    isNAPerio <= 5 ~ Perio)) #coding as NA for those that did not have any observation 



#Final clinical dataset
Base_Clinical_charts <- Base_Clinical_charts %>%
  select(c("Id", "StudyNo", "ExamDate", "CavitiesCount", "Cavities","MissingCount", "Missing", "Perio")) %>%
  add_column(Clinical_Dataset = "Base_Clinical",
             .after = "StudyNo")


#Checking repeated StudyNo (participant ID)
Base_Clinical_charts %>%
  group_by(StudyNo) %>%
  filter(n() > 1) 
#Duplicated 20004 (obs 9 and 10 same exam date and same clinical obs) 
#Duplicated 19037 (obs 75: no exam date and same clinical data than obs 76)

#deleting observation 9 and 75
Base_Clinical_charts <- Base_Clinical_charts %>%
  filter(!Id %in% c(9, 75)) %>%
  select(-"Id")#80 -2 = 78 observations

#Deleting patients without clinical observations 
Base_Clinical_charts <- Base_Clinical_charts %>%
  filter(!(is.na(Cavities) & is.na(Missing) & is.na(Perio)))

#replacing cavities count by 0 because having no cavities was an exclusion criteria
Base_Clinical_charts$CavitiesCount[is.na(Base_Clinical_charts$CavitiesCount)] <- 0 
Base_Clinical_charts$Cavities[is.na(Base_Clinical_charts$Cavities)] <- "0" 


#Checking missing data
view(dfSummary(Base_Clinical_charts)) #2 Missing exam dates

#Adding missing exam dates (2) using randomization date
Base_Clinical_charts <- Base_Clinical_charts %>%
  left_join(Patients %>% select(StudyNo, RandomisationDate), by = "StudyNo") 
Base_Clinical_charts <- Base_Clinical_charts %>%
  mutate(ExamDate = coalesce(ExamDate, RandomisationDate)) %>%
  select(-"RandomisationDate")

#Adding age
Base_Clinical_charts <- Base_Clinical_charts %>%
  left_join(Patients %>% select(StudyNo, DateOfBirth), by = "StudyNo") 
Base_Clinical_charts <- Base_Clinical_charts %>% 
  add_column(AgeClinical = trunc((time_length(difftime(Base_Clinical_charts$ExamDate, Base_Clinical_charts$DateOfBirth), "years"))*1)/1)
Base_Clinical_charts <- Base_Clinical_charts %>%
  mutate(AgeGroupClinical = cut(AgeClinical,
                              breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                              labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                              right = FALSE)) %>%
  relocate(c("AgeClinical", "AgeGroupClinical"), .before = CavitiesCount) %>%
  select(-"DateOfBirth")

# Preparing Clinical Follow Up Chart Dataset  -------------------------------------------


#exploring the dataset
stview(dfSummary(Clinical_charts_4Year)) #Exam dates seem fine, all variables numerical OK

#checking if ID (Observation) variable is useful as linking variable for the next calculations
sum(duplicated(Clinical_charts_4Year$ID))#No repited ID 

#Variables L, B, D, O, M have 99 as NA
Clinical_charts_4Year <- recode_as_na(Clinical_charts_4Year,
                                      subset_cols = c(Surface_gum, Surface_tooth),
                                      value = c("99"))


#Number of cavities: I had to do it in a separate dataset so
#(ends_with(as.character(tooth_num) only consider the variables related to cavities and not perio

Cavities_4Year <- Clinical_charts_4Year %>%
  select("ID", all_of(Surface_tooth)) #148 surface variables

for (tooth_num in Tooth) {
  col_name <- paste0("Cavities_", tooth_num)
  Cavities_4Year <- Cavities_4Year %>%
    rowwise %>%
    mutate(!!col_name := sum(c_across(ends_with(as.character(tooth_num))) %in% c(5,6), na.rm = FALSE))
} #calculating number of surfaces per tooth with cavities (code 5 or 6),!! and := indicates to do it in a loop 

Cavities_4Year <-  Cavities_4Year %>%
  rowwise %>% 
  mutate(CavitiesCount = sum(c_across(starts_with("Cavities_"))), #calculating number of teeth with at least one surface with a cavity
         Cavities = if_else(any(c_across(starts_with("Cavities_")) %in% c(5,6)), "1", "0"),
         isNA = sum(is.na(c_across(all_of(Surface_tooth)))))#Deriving grouping variable

#coding as NA for those that did not have any observation on any surface (isNA = 148)
Cavities_4Year <- Cavities_4Year %>% 
  mutate(CavitiesCount = case_when(isNA >= 148 ~ NA, isNA <= 147 ~ CavitiesCount),
         Cavities = case_when(isNA >= 148 ~ NA, isNA <= 147 ~ Cavities)) 

Cavities_4Year <-  Cavities_4Year %>%
  select("ID", "CavitiesCount", "Cavities") #creating dataset to merge column

Clinical_charts_4Year <- left_join(Clinical_charts_4Year,  Cavities_4Year, by = "ID") #adding column to original dataset
rm(Cavities_4Year)



#Missing teeth 

Clinical_charts_4Year <- Clinical_charts_4Year %>%
  rowwise %>% 
  mutate(MissingCount = sum(c_across(starts_with("MT")) == 1, na.rm = TRUE),#counting number of missings (using MT variable because TC only have 1 distinct value for all observtions)
         isNAMissing = sum(is.na(c_across(starts_with("MT"))))) #tracking variable to know when none of the teeth was recorded
Clinical_charts_4Year$MissingCountOK <- Clinical_charts_4Year$MissingCount + Clinical_charts_4Year$isNAMissing #everything =32 ok
#Observations were record as 1 or NA (not 1-0), so 32 NA might just mean complete denture


#Missing teeth groups (0=0, 1to4=1, 5to9=2, 10+=3)
Clinical_charts_4Year <- Clinical_charts_4Year %>% 
  mutate(Missing = cut(MissingCount,
                       breaks = c(0, 1, 5, 10, Inf),
                       labels = c("0", "1", "2", "3"),
                       right = FALSE)) %>%
  relocate(Missing, .after = MissingCount)



#Periodontal disease: Perio yes no (There is no BPE variables) 
#working in a separate dataset
Perio_4year <- Clinical_charts_4Year %>%
  select("ID", all_of(Surface_gum)) #192 surfaces

Perio_4year <- Perio_4year %>%
  rowwise %>% 
  mutate(Perio = if_else(any(c_across(Surface_gum) >=3, na.rm = TRUE), "1", "0"),#checking if any had BPE above 3 (as indicated in the definition of the data dictionary)
         isNA = sum(is.na(c_across(Surface_gum)))) #tracking variable to know when none of the tooth was recorded
  
Perio_4year <- Perio_4year %>% mutate(Perio = case_when(
  isNA >= 192 ~ NA,
  isNA <= 191 ~ Perio)) #coding as NA for those that did not have any observation on any surface

Perio_4year <-  Perio_4year %>%
  select("ID", "Perio") #creating dataset to merge column

Clinical_charts_4Year <- left_join(Clinical_charts_4Year,  Perio_4year, by = "ID") #adding column to original dataset
rm(Perio_4year)


#Final clinical dataset
Clinical_charts_4Year <- Clinical_charts_4Year %>%
  select(c("ID", "StudyNo", "ExamDate", "CavitiesCount", "Cavities","MissingCount", "Missing", "Perio")) %>%
  add_column(Clinical_Dataset = "Clinical_4Year",
             .after = "StudyNo")


#Checking repeated StudyNo (participant ID)
Clinical_charts_4Year %>%
  group_by(StudyNo) %>%
  filter(n() > 1) 
#67015, 60016, 42032 (all have one full NA observation and another complete data observation)

#deleting observation 1341, 1361 and 2546
Clinical_charts_4Year <- Clinical_charts_4Year %>%
  filter(!ID %in% c(1341, 1361, 2546)) %>%
  select(-"ID")#1629 - 3 = 1626 observations

#Deleting patients without clinical observations 
Clinical_charts_4Year <- Clinical_charts_4Year %>%
  filter(!(is.na(Cavities) & is.na(Missing) & is.na(Perio)))

#Checking missing data
view(dfSummary(Base_Clinical_charts)) #No Missing exam dates


#Adding age
Clinical_charts_4Year <- Clinical_charts_4Year %>%
  left_join(Patients %>% select(StudyNo, DateOfBirth), by = "StudyNo") 
Clinical_charts_4Year <- Clinical_charts_4Year %>% 
  add_column(AgeClinical = trunc((time_length(difftime(Clinical_charts_4Year$ExamDate, Clinical_charts_4Year$DateOfBirth), "years"))*1)/1)
Clinical_charts_4Year <- Clinical_charts_4Year %>%
  mutate(AgeGroupClinical = cut(AgeClinical,
                                breaks = c(18, 25, 35, 45, 55, 65, 75, 85, Inf),
                                labels = c("1", "2", "3", "4", "5", "6", "7", "8"),
                                right = FALSE)) %>%
  relocate(c("AgeClinical", "AgeGroupClinical"), .before = CavitiesCount) %>%
  select(-"DateOfBirth")



# Adding clinical observations to OHIP for rasch analyses ---------------------------------------------


#Adding extra variable so I don't loose the exam date when merging with QDate
All_datasets <- All_datasets %>%
  add_column(OHIPDate = All_datasets$QDate, .after = "QDate")

Base_Clinical_charts <- Base_Clinical_charts %>%
  add_column(EDate = Base_Clinical_charts$ExamDate, .after = "ExamDate")

Clinical_charts_4Year <- Clinical_charts_4Year %>%
  add_column(EDate = Clinical_charts_4Year$ExamDate, .after = "ExamDate")


#Merging the OHIP observation closest to the exam date for each clinical dataset

setDT(All_datasets) #setDT allows me to use roll nearest
setDT(Base_Clinical_charts)
setDT(Clinical_charts_4Year) 

Clinical_1 <- All_datasets[Base_Clinical_charts, on=.(StudyNo, QDate = ExamDate), roll="nearest"] #78 values OK
Clinical_2 <- All_datasets[Clinical_charts_4Year,on=.(StudyNo, QDate = ExamDate), roll="nearest"] #1626 values OK

All_Clinical <- bind_rows(Clinical_1, Clinical_2) %>% 
  arrange(StudyNo, Timepoint) %>%
  mutate(YearDiff = round(difftime(EDate, OHIPDate, units = "weeks"))) %>%
  relocate("Dataset", "Clinical_Dataset", "Timepoint", "QDate", "OHIPDate", "EDate", 
           "YearDiff", "AgeOHIP", "AgeClinical", "AgeGroupOHIP", "AgeGroupClinical", "Gender", 
           .before = "Missing_OHIP") #76+1626 = 1702 obs OK

#Delete patients that did not have any OHIP observation
stview(dfSummary(All_Clinical)) #8 don't have OHIP dataset
All_Clinical <- All_Clinical %>%
  filter(!is.na(Dataset)) #1702-8 = 1694 observations

#Deleting incomplete OHIP observations (Exclusion criteria for factor analyses)
All_Clinical <- All_Clinical %>% 
  filter(Missing_OHIP == 0) #1694-47 = 1647 observations
n_distinct(All_Clinical$StudyNo) #1586 participants with clinical and complete OHIP observations


#Deleting patients whose clinical observations do not correlate to the OHIP observation 
#more than 2 years of difference between clinical assessment and OHIP 
All_Clinical <- All_Clinical %>%
  filter(!(Timepoint %in% c("0", "1", "2") & Clinical_Dataset == "Clinical_4Year")) %>%
  filter(!(Timepoint %in% c("3", "4") & Clinical_Dataset == "Base_Clinical")) #1577
n_distinct(All_Clinical$StudyNo) #1586-1520=66 participants with clinical and complete OHIP observations


#Check repeated timepoints for the same patient
All_Clinical %>% 
  group_by(StudyNo, Timepoint) %>%
  filter(n() > 1) %>%
  ungroup()  

stview(dfSummary(All_Clinical)) #all OK
rm(Clinical_1, Clinical_2, Base_Clinical_charts, Clinical_charts_4Year)



# Cleaning final datasets and saving -------------------------------------------------


##Patients

Patients <- Patients %>%
  select(-"RandomisationDate", -"DateOfBirth", -"AgeRandom") %>%
  dplyr::rename(Age = AgeGroupRandom)

write.csv(Patients, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/Patients_INTERVAL.csv") 


##OHIP observations
All_datasets <- All_datasets %>%
  select(-"Dataset", -"QDate", -"OHIPDate", -"AgeOHIP") %>%
  dplyr::rename(Age = AgeGroupOHIP)

write.csv(All_datasets, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/OHIP_INTERVAL.csv") 


##Clinical observations
All_Clinical <- All_Clinical %>%
  select(-"Dataset", -"Clinical_Dataset", -"Timepoint", -"QDate", -"OHIPDate", -"EDate", 
         -"AgeOHIP", -"AgeClinical", -"AgeGroupClinical", -"Missing_OHIP", -"CavitiesCount", -"MissingCount") %>%
  relocate(c("Cavities", "Missing", "Perio"), .after = Gender) %>%
  dplyr::rename(Age = AgeGroupOHIP)


write.csv(All_Clinical, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/Clinical_INTERVAL.csv") 




