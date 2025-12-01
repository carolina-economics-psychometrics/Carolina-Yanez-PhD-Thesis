
# Libraries
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(summarytools)
library(mlogit)
library(stringr)
library(readxl)
library(reshape2)
library(gmnl)
library(plm)   # Panel data models (Random Effects)
library(nlme)  # GLS estimation
library(ggplot2)

#Remember to ctrl+f find the word "submit" from the dataset in the excel file and "delete all"
#Remember to ctrl+f find the word the word " (in seconds)" from dataset in the excel file and "delete all"
#In csv it is necessary to delete the first row
#Remember to delete those who did not fill the consent form (probably opened the survey and then did not respond)


# Preparing data ---------------------------------------------------------

#Dataset
OHIP_valuation <- read_csv("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/4 Total sample/Main Sample Data.csv",
                           show_col_types = FALSE)


OHIP_valuation <- OHIP_valuation %>%
  mutate(across(where(is.character), str_trim)) %>%
  mutate(Respondent_ID = 1:nrow(OHIP_valuation)) %>%
  mutate(Age_Group = cut(Age,
                         breaks = c(-Inf, 1960, 1970, 1980, 1990, 2000, 2007, Inf),
                         labels = c("65+", "55-64", "45-54", "35-44", "25-34", "18-24", "18-"),
                         right = FALSE)) %>%
  relocate("Age_Group", .after = Age)  %>%
  filter(Consent_Form == "Statement_1,Statement_2,Statement_3,Statement_4,Statement_5,Statement_6")


Attributes <- c("Relax", "Embarrassed", "Words", "Taste", "Meals", "Pain")

General_Survey <- c("Respondent_ID", "ResponseId", "Duration", "Finished", "gc")

Section_1_Variables_DCE <- c("Age", "Age_Group", "Gender", "Residency",
                             "Previous_Problems", "Worst_Problem_Others", "Worst_Problem_You", "Duration_Worst_Probl",
                             "OHIP_6_Relax", "OHIP_6_Embarrassed", "OHIP_6_Words", "OHIP_6_Taste", "OHIP_6_Meals", "OHIP_6_Pain")

Section_1_Variables_DCETTO <- c("Age", "Age_Group", "Gender", "Residency",
                                "Previous_Problems", "Worst_Problem_Others", "Worst_Problem_You", "Duration_Worst_Probl",
                                "OHIP_6_Relax", "OHIP_6_Embarrassed", "OHIP_6_Words", "OHIP_6_Taste", "OHIP_6_Meals", "OHIP_6_Pain", 
                                "Time_Tolerate", "Time_Trading")

DCE_Block1 <- c("DCE_warm_up_Time_Page", "DCE_warm_up_1", 
                "DCE_B1_T2_Time_Page", "DCE_B1_T2",
                "DCE_B1_T7_Time_Page", "DCE_B1_T7",
                "DCE_B1_T12_Time_Page", "DCE_B1_T12",
                "DCE_B1_T14_Time_Page", "DCE_B1_T14",
                "DCE_B1_T15_Time_Page", "DCE_B1_T15",
                "DCE_B1_T18_Time_Page", "DCE_B1_T18",
                "DCE_B1_T21_Time_Page", "DCE_B1_T21",
                "DCE_B1_T26_Time_Page", "DCE_B1_T26",
                "DCE_B1_T27_Time_Page", "DCE_B1_T27",
                "DCE_B1_T31_Time_Page", "DCE_B1_T31",
                "DCE_B1_T33_Time_Page", "DCE_B1_T33",
                "DCE_Dominance_Time_Page", "DCE_Dominance",
                "DCE_B1T2_Consis_Time_Page", "DCE_B1T2_Consistent")

  
DCE_Block2 <- c("DCE_warm_up_Time_Page", "DCE_warm_up_1",
                "DCE_B2_T4_Time_Page", "DCE_B2_T4",
                "DCE_B2_T5_Time_Page", "DCE_B2_T5",
                "DCE_B2_T9_Time_Page", "DCE_B2_T9",
                "DCE_B2_T10_Time_Page", "DCE_B2_T10",
                "DCE_B2_T16_Time_Page", "DCE_B2_T16",
                "DCE_B2_T17_Time_Page", "DCE_B2_T17",
                "DCE_B2_T24_Time_Page", "DCE_B2_T24",
                "DCE_B2_T28_Time_Page", "DCE_B2_T28",
                "DCE_B2_T29_Time_Page", "DCE_B2_T29",
                "DCE_B2_T30_Time_Page", "DCE_B2_T30",
                "DCE_B2_T32_Time_Page", "DCE_B2_T32",
                "DCE_Dominance_Time_Page", "DCE_Dominance",
                "DCE_B2T4_Consis_Time_Page", "DCE_B2T4_Consistent")

DCE_Block3 <- c("DCE_warm_up_Time_Page", "DCE_warm_up_1",
                "DCE_B3_T1_Time_Page", "DCE_B3_T1",
                "DCE_B3_T3_Time_Page", "DCE_B3_T3",
                "DCE_B3_T6_Time_Page", "DCE_B3_T6",
                "DCE_B3_T8_Time_Page", "DCE_B3_T8",
                "DCE_B3_T11_Time_Page", "DCE_B3_T11",
                "DCE_B3_T13_Time_Page", "DCE_B3_T13",
                "DCE_B3_T19_Time_Page", "DCE_B3_T19",
                "DCE_B3_T20_Time_Page", "DCE_B3_T20",
                "DCE_B3_T22_Time_Page", "DCE_B3_T22",
                "DCE_B3_T23_Time_Page", "DCE_B3_T23",
                "DCE_B3_T25_Time_Page", "DCE_B3_T25",
                "DCE_Dominance_Time_Page", "DCE_Dominance",
                "DCE_B3T1_Consis_Time_Page", "DCE_B3T1_Consistent")
  
DCETTO_Block1 <- c("DCETTO_Warm_up_Time_Page", "DCETTO_Warm_up_1",
                   "DCETTO_B1_T1_Time_Page", "DCETTO_B1_T2",
                   "DCETTO_B1_T3_Time_Page", "DCETTO_B1_T5",
                   "DCETTO_B1_T5_Time_Page", "DCETTO_B1_T11",
                   "DCETTO_B1_T7_Time_Page", "DCETTO_B1_T14",
                   "DCETTO_B1_T8_Time_Page", "DCETTO_B1_T17",
                   "DCETTO_B1_T11_Time_Page", "DCETTO_B1_T18",
                   "DCETTO_B1_T18_Time_Page", "DCETTO_B1_T19",
                   "DCETTO_B1_T20_Time_Page", "DCETTO_B1_T24",
                   "DCETTO_B1_T23_Time_Page", "DCETTO_B1_T26",
                   "DCETTO_B1_T29_Time_Page", "DCETTO_B1_T27",
                   "DCETTO_B1_T31_Time_Page", "DCETTO_B1_T33",
                   "DCETTO_Dom_Time_Page", "DCETTO_Dominance",
                   "DCETTO_B1T1_Con_Time_Page", "DCETTO_B1T2_Con")

DCETTO_Block2 <- c("DCETTO_Warm_up_Time_Page", "DCETTO_Warm_up_1",
                   "DCETTO_B2_T2_Time_Page", "DCETTO_B2_T1",
                   "DCETTO_B2_T6_Time_Page", "DCETTO_B2_T3",
                   "DCETTO_B2_T10_Time_Page", "DCETTO_B2_T6",
                   "DCETTO_B2_T15_Time_Page", "DCETTO_B2_T8",
                   "DCETTO_B2_T17_Time_Page", "DCETTO_B2_T12",
                   "DCETTO_B2_T19_Time_Page", "DCETTO_B2_T15",
                   "DCETTO_B2_T22_Time_Page", "DCETTO_B2_T16",
                   "DCETTO_B2_T24_Time_Page", "DCETTO_B2_T20",
                   "DCETTO_B2_T26_Time_Page", "DCETTO_B2_T25",
                   "DCETTO_B2_T30_Time_Page", "DCETTO_B2_T30",
                   "DCETTO_B2_T32_Time_Page", "DCETTO_B2_T32",
                   "DCETTO_Dom_Time_Page", "DCETTO_Dominance",
                   "DCETTO_B2T2_Con_Time_Page", "DCETTO_B2T1_Con")

  
DCETTO_Block3 <- c("DCETTO_Warm_up_Time_Page", "DCETTO_Warm_up_1",
                   "DCETTO_B3_T4_Time_Page", "DCETTO_B3_T4",
                   "DCETTO_B3_T9_Time_Page", "DCETTO_B3_T7",
                   "DCETTO_B3_T12_Time_Page", "DCETTO_B3_T9",
                   "DCETTO_B3_T13_Time_Page", "DCETTO_B3_T10",
                   "DCETTO_B3_T14_Time_Page", "DCETTO_B3_T13",
                   "DCETTO_B3_T16_Time_Page", "DCETTO_B3_T21",
                   "DCETTO_B3_T21_Time_Page", "DCETTO_B3_T22",
                   "DCETTO_B3_T25_Time_Page", "DCETTO_B3_T23",
                   "DCETTO_B3_T27_Time_Page", "DCETTO_B3_T28",
                   "DCETTO_B3_T28_Time_Page", "DCETTO_B3_T29",
                   "DCETTO_B3_T33_Time_Page", "DCETTO_B3_T31",
                   "DCETTO_Dom_Time_Page", "DCETTO_Dominance",
                   "DCETTO_B3T4_Con_Time_Page", "DCETTO_B3T4_Consis")
  
  
Debriefing <- c("Fatigue", "Understanding", "Difficulty", "Usefulness")		


Section_3_Variables <- c("Consultation_Reasons", "Registered", "Oral_Care_Option", "Selfrating_Health_5",
                         "Teeth_Currently", "Unresolved_Issues_1", "Unresolved_Issues_2",
                         "OHIP_14_Words", "OHIP_14_Taste", "OHIP_14_Pain", "OHIP_14_Uncomfortable",
                         "OHIP_14_Self", "OHIP_14_Tense", "OHIP_14_Diet", "OHIP_14_Meals", "OHIP_14_Relax",
                         "OHIP_14_Embarrassed", "OHIP_14_Irritable", "OHIP_14_Jobs", "OHIP_14_Life", "OHIP_14_Function",
                         "Ethnicity", "Education", "Income", "Device", "Further_Comments")
         

# Dividing data and checking Repeated -------------------------------------------------------

DCE_all_Variables <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block1, DCE_Block2, DCE_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_warm_up_1)) 

DCE_Block1_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block1, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B1T2_Consistent)) # finish DCE

DCE_Block2_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block2, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B2T4_Consistent)) # finish DCE

DCE_Block3_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B3T1_Consistent)) # finish DCE

DCETTO_all_Variables <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block1, DCETTO_Block2, DCETTO_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_Warm_up_1)) 

DCETTO_Block1_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block1, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B1T2_Con))

DCETTO_Block2_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block2, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B2T1_Con)) 

DCETTO_Block3_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B3T4_Consis)) 


Repeated <- bind_rows(
  select(DCE_Block1_Data, Respondent_ID),
  select(DCE_Block2_Data, Respondent_ID),
  select(DCE_Block3_Data, Respondent_ID),
  select(DCETTO_Block1_Data, Respondent_ID),
  select(DCETTO_Block2_Data, Respondent_ID),
  select(DCETTO_Block3_Data, Respondent_ID)) # 625 finished DCE and DCETTO

Repeated %>%
  group_by(Respondent_ID) %>%
  filter(n() > 1) %>%
  ungroup()

Repeated <- bind_rows(
  select(DCE_all_Variables, Respondent_ID),
  select(DCETTO_all_Variables, Respondent_ID)) #655 assigned to DCE and DCETTO

Repeated %>%
  group_by(Respondent_ID) %>%
  filter(n() > 1) %>%
  ungroup()

rm(DCE_Block1, DCE_Block2, DCE_Block3, DCE_Block1_Data, DCE_Block2_Data, DCE_Block3_Data,
   DCETTO_Block1, DCETTO_Block2, DCETTO_Block3, DCETTO_Block1_Data, DCETTO_Block2_Data, DCETTO_Block3_Data)


# Assessing and eliminating Dropping out ------------------------------------------------------

#Dropping in section 1

Dropping <- anti_join(OHIP_valuation, Repeated, by = "Respondent_ID") # 70 dropped in section 1

rm(Repeated, OHIP_valuation, Dropping)


## Dropping in DCE

# Number of choice tasks before quiting DCE
DCE_all_Variables <- DCE_all_Variables %>%
  rowwise %>% 
  mutate(Task_n = sum(c_across((starts_with("DCE") & !ends_with("Page"))) %in% c("A","B"), na.rm = TRUE)) %>%
  mutate(Quit = if_else(Task_n == 14, "No", "Yes")) #1 warm_up, 11 tasks, 1 dominance, 1 consistency = 14

freq(DCE_all_Variables$Task_n)
freq(DCE_all_Variables$Quit)  

# Eliminating those who dropped
DCE_all_Variables <- DCE_all_Variables %>%
  filter(Quit == "No") #323 ok


## Dropping in DCETTO


# number of choice tasks before quitting DCETTO
DCETTO_all_Variables <- DCETTO_all_Variables %>%
  rowwise %>% 
  mutate(Task_n = sum(c_across((starts_with("DCETTO") & !ends_with("Page"))) %in% c("A","B"), na.rm = TRUE)) %>%
  mutate(Quit = if_else(Task_n == 14, "No", "Yes")) #1 warm_up, 11 tasks, 1 dominance, 1 consistency = 14

freq(DCETTO_all_Variables$Task_n)
freq(DCETTO_all_Variables$Quit)

# Eliminating people who drop out
DCETTO_all_Variables <- DCETTO_all_Variables %>%
  filter(Quit == "No") #302 ok



# Eliminating speeders ----------------------------------------------------

# DCE
DCE_all_Variables <- DCE_all_Variables %>% 
  filter(Duration >= 360) #323-321 = -2 speeders


# DCETTO
DCETTO_all_Variables <- DCETTO_all_Variables %>% 
  filter(Duration >= 360) # 302 = no speeders


# Checking Quotas and descriptive analyses ---------------------------------------------------------


OHIP_6 <- c("OHIP_6_Relax", "OHIP_6_Embarrassed", "OHIP_6_Words", "OHIP_6_Taste", "OHIP_6_Meals", "OHIP_6_Pain")

OHIP_14 <- c("OHIP_14_Words", "OHIP_14_Taste", "OHIP_14_Pain", "OHIP_14_Uncomfortable",
             "OHIP_14_Self", "OHIP_14_Tense", "OHIP_14_Diet", "OHIP_14_Meals", "OHIP_14_Relax",
             "OHIP_14_Embarrassed", "OHIP_14_Irritable", "OHIP_14_Jobs", "OHIP_14_Life", "OHIP_14_Function")


## Checking Quotas and descriptive analyses DCE arm

freq(DCE_all_Variables$Age_Group)
freq(DCE_all_Variables$Gender)
freq(DCE_all_Variables$Residency)
freq(DCE_all_Variables$Ethnicity)
freq(DCE_all_Variables$Education)
freq(DCE_all_Variables$Income)
freq(DCE_all_Variables$Device)
freq(DCE_all_Variables$Registered)
freq(DCE_all_Variables$Consultation_Reasons)
freq(DCE_all_Variables$Oral_Care_Option)
descr(DCE_all_Variables$Selfrating_Health_5)
freq(DCE_all_Variables$Teeth_Currently)
freq(DCE_all_Variables$Unresolved_Issues_1)

DCE_OHIP <- DCE_all_Variables %>%
  select(Respondent_ID, all_of(OHIP_6), all_of(OHIP_14)) %>% 
  mutate(across(matches("OHIP_6"), ~ case_when(. == "Never" ~ 1,
                                               . == "Occasionally" ~ 2,
                                               . == "Often" ~ 3))) %>% 
  mutate(across(matches("OHIP_14"), ~ case_when(. == "Never" ~ 1, 
                                                . == "Hardly_ever" ~ 2,
                                                . == "Occasionally" ~ 3,
                                                . == "Fairly_Often" ~ 4,
                                                . == "Very_Often" ~ 5))) %>%
  rowwise() %>%
  mutate(Total_6 = sum(c_across(starts_with("OHIP_6"))),
         Total_14 = sum(c_across(starts_with("OHIP_14")))) %>%
  ungroup()

view(dfSummary(DCE_OHIP))
descr(DCE_OHIP$Total_14)



##Checking Quotas and descriptive analyses DCETTO arm

freq(DCETTO_all_Variables$Age_Group)
freq(DCETTO_all_Variables$Gender)
freq(DCETTO_all_Variables$Residency)
freq(DCETTO_all_Variables$Ethnicity)
freq(DCETTO_all_Variables$Education)
freq(DCETTO_all_Variables$Income)
freq(DCETTO_all_Variables$Device)
freq(DCETTO_all_Variables$Registered)
freq(DCETTO_all_Variables$Consultation_Reasons)
freq(DCETTO_all_Variables$Oral_Care_Option)
descr(DCETTO_all_Variables$Selfrating_Health_5)
freq(DCETTO_all_Variables$Teeth_Currently)
freq(DCETTO_all_Variables$Unresolved_Issues_1)


freq(DCETTO_all_Variables$Time_Tolerate)


DCETTO_all_Variables <- DCETTO_all_Variables %>%
  mutate(Time_Trading = factor(Time_Trading, levels= c("None",
                                               "<1_Year",
                                               "1_Year",
                                               "2_Years",
                                               "3_Years",
                                               "4_Years",
                                               "5_Years",
                                               "6_Years",
                                               "7_Years",
                                               "8_Years",
                                               "9_Years",
                                               "10_Years",
                                               "<10_Years")))

ggplot(data = DCETTO_all_Variables, aes(x = Time_Trading)) + 
  geom_bar(fill = "grey")  + 
  theme_classic() +
  ylab("Frequency") +
  xlab("Years Willling to Trade") +
  scale_y_continuous(limits = c(0,150), breaks = seq(0, 150, by = 25)) +
  scale_x_discrete(labels = c("None",
                              "<1",
                              "1",
                              "2",
                              "3",
                              "4",
                              "5",
                              "6",
                              "7",
                              "8",
                              "9",
                              "10",
                              ">10")) +
  geom_text(stat = "count", aes(label = paste0(after_stat(count),"\n","(",scales::percent(after_stat(count)/sum(after_stat(count))),")"),
                              vjust = -0.5), size = 3.5)
DCETTO_OHIP <- DCETTO_all_Variables %>%
  select(Respondent_ID, all_of(OHIP_6), all_of(OHIP_14)) %>% 
  mutate(across(matches("OHIP_6"), ~ case_when(. == "Never" ~ 1,
                                               . == "Occasionally" ~ 2,
                                               . == "Often" ~ 3))) %>% 
  mutate(across(matches("OHIP_14"), ~ case_when(. == "Never" ~ 1, 
                                                . == "Hardly_ever" ~ 2,
                                                . == "Occasionally" ~ 3,
                                                . == "Fairly_Often" ~ 4,
                                                . == "Very_Often" ~ 5))) %>%
  rowwise() %>%
  mutate(Total_6 = sum(c_across(starts_with("OHIP_6"))),
         Total_14 = sum(c_across(starts_with("OHIP_14")))) %>%
  ungroup()
  

view(dfSummary(DCETTO_OHIP))
descr(DCETTO_OHIP$Total_14)



##Checking quotas and descriptive analyses complete survey

OHIP_valuation <- bind_rows(
  select(DCE_all_Variables, c(Age_Group, Gender, Residency, Duration, Ethnicity, Education, Income, Device, Consultation_Reasons, Registered, Oral_Care_Option, Selfrating_Health_5, Teeth_Currently, Unresolved_Issues_1)),
  select(DCETTO_all_Variables,c(Age_Group, Gender, Residency, Duration, Ethnicity, Education, Income, Device, Consultation_Reasons, Registered, Oral_Care_Option, Selfrating_Health_5, Teeth_Currently, Unresolved_Issues_1))) #623 OK


freq(OHIP_valuation$Age_Group)
freq(OHIP_valuation$Gender)
freq(OHIP_valuation$Residency)
freq(OHIP_valuation$Ethnicity)
freq(OHIP_valuation$Education)
freq(OHIP_valuation$Income)
freq(OHIP_valuation$Device)
freq(OHIP_valuation$Registered)
freq(OHIP_valuation$Consultation_Reasons)
freq(OHIP_valuation$Oral_Care_Option)
descr(OHIP_valuation$Selfrating_Health_5)
freq(OHIP_valuation$Teeth_Currently)
freq(OHIP_valuation$Unresolved_Issues_1)

descr(OHIP_valuation$Duration) 

OHIP_Both <- bind_rows(DCE_OHIP, DCETTO_OHIP)

view(dfSummary(OHIP_Both))
descr(OHIP_Both$Total_14)


# Preparing DCE Dataset ---------------------------------------------------

DCE_Utilities <- DCE_all_Variables %>%
  select("Respondent_ID", starts_with("DCE_B1_T"), starts_with("DCE_B2_T"), starts_with("DCE_B3_T")) %>%
  select(-ends_with("Page"))  

DCE_Utilities <- reshape2::melt(DCE_Utilities, id.vars = c("Respondent_ID")) %>%
  na.omit() 
n_distinct(DCE_Utilities$variable) #33, no lost taskchoice

DCE_Utilities <- DCE_Utilities%>%
  mutate(Observation_ID = 1:nrow(DCE_Utilities)) 

DCE_Utilities_2 <- DCE_Utilities %>%
  group_by(Respondent_ID, variable, Observation_ID) %>%
  expand(value = c("A", "B")) %>%
  left_join(DCE_Utilities, by = c("Respondent_ID", "variable", "Observation_ID")) %>%
  mutate(Choice = if_else(value.y == value.x, 1, 0)) %>%
  ungroup()

DCE_Utilities <- DCE_Utilities_2 %>%
  select(Respondent_ID, variable, Observation_ID, value.x, Choice) %>%
  dplyr::rename(Choice_Task_ID = variable,
                Alternative_ID = value.x)

rm(DCE_Utilities_2)



# Populating the design

DCE_Experimental_Design <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCE_Experimental_Design.xlsx")


DCE_all_States <- DCE_Utilities %>%
  left_join(DCE_Experimental_Design, by = c("Choice_Task_ID", "Alternative_ID"))


DCE_Experimental_Design <- reshape2::melt(DCE_Experimental_Design, id.vars = c("Choice_Task_ID", "Alternative_ID")) %>%
  mutate(ASC = paste0("ASC_", Alternative_ID),
         Dummy = paste0(variable, "_", value)) %>%
  mutate(ASC_Value = 1,
        Dummy_Value = 1) %>%
  select(-variable, -value) %>%
  pivot_wider(names_from = ASC, values_from = ASC_Value, values_fill = list(ASC_Value = 0)) %>%
  pivot_wider(names_from = Dummy, values_from = Dummy_Value, values_fill = list(Dummy_Value = 0))
   

DCE_Utilities <- DCE_Utilities %>%
  left_join(DCE_Experimental_Design, by = c("Choice_Task_ID", "Alternative_ID"))

rm(DCE_Experimental_Design)


# Final format

DCE_Model_Data <- mlogit.data(DCE_Utilities, 
                             choice = "Choice",
                             shape = "long",
                             chid.var = "Observation_ID",
                             id.var = "Respondent_ID",
                             alt.var = "Alternative_ID")  


# Preparing DCE TTO Dataset ---------------------------------------------------------


DCETTO_Utilities <- DCETTO_all_Variables %>%
  select("Respondent_ID", starts_with("DCETTO_B1_T"), starts_with("DCETTO_B2_T"), starts_with("DCETTO_B3_T")) %>%
  select(-ends_with("Page"))  

DCETTO_Utilities <- reshape2::melt(DCETTO_Utilities, id.vars = c("Respondent_ID")) %>%
  na.omit() 
n_distinct(DCETTO_Utilities$variable) #33, no lost task choice

DCETTO_Utilities <- DCETTO_Utilities%>%
  mutate(Observation_ID = 1:nrow(DCETTO_Utilities)) 

DCETTO_Utilities_2 <- DCETTO_Utilities %>%
  group_by(Respondent_ID, variable, Observation_ID) %>%
  expand(value = c("A", "B")) %>%
  left_join(DCETTO_Utilities, by = c("Respondent_ID", "variable", "Observation_ID")) %>%
  mutate(Choice = if_else(value.y == value.x, 1, 0)) %>%
  ungroup()

DCETTO_Utilities <- DCETTO_Utilities_2 %>%
  select(Respondent_ID, variable, Observation_ID, value.x, Choice) %>%
  dplyr::rename(Choice_Task_ID = variable,
                Alternative_ID = value.x)

rm(DCETTO_Utilities_2)


# Populating the design

DCETTO_Experimental_Design <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/NewDesign_DCETTO.xlsx")

DCETTO_all_States <- DCETTO_Utilities %>%
  left_join(DCETTO_Experimental_Design, by = c("Choice_Task_ID", "Alternative_ID"))


DCETTO_ED_TimeCategorical <- reshape2::melt(DCETTO_Experimental_Design, id.vars = c("Choice_Task_ID", "Alternative_ID"))%>%
  mutate(ASC = paste0("ASC_", Alternative_ID),
         Dummy = paste0(variable, "_", value)) %>%
  mutate(ASC_Value = 1,
         Dummy_Value = 1) %>%
  select(-variable, -value) %>%
  pivot_wider(names_from = ASC, values_from = ASC_Value, values_fill = list(ASC_Value = 0)) %>%
  pivot_wider(names_from = Dummy, values_from = Dummy_Value, values_fill = list(Dummy_Value = 0)) 

DCETTO_Utilities_TimeCategorical <- DCETTO_Utilities %>%
  left_join(DCETTO_ED_TimeCategorical, by = c("Choice_Task_ID", "Alternative_ID"))

DCETTO_ED_TimeContinous <- DCETTO_ED_TimeCategorical %>%
  left_join(DCETTO_Experimental_Design, by = c("Choice_Task_ID", "Alternative_ID")) %>%
  select(!starts_with("Time_"), -all_of(Attributes))       

DCETTO_Utilities_TimeContinous <- DCETTO_Utilities %>%
  left_join(DCETTO_ED_TimeContinous, by = c("Choice_Task_ID", "Alternative_ID"))


rm(DCETTO_Utilities, DCETTO_Experimental_Design, DCETTO_ED_TimeCategorical, DCETTO_ED_TimeContinous)


# Final format

DCETTO_TimeCategorical_Model_Data <- mlogit.data(DCETTO_Utilities_TimeCategorical,
                                               choice = "Choice",
                                               shape = "long",
                                               chid.var = "Observation_ID",
                                               id.var = "Respondent_ID",
                                               alt.var = "Alternative_ID")  


DCETTO_Utilities_TimeContinous <- DCETTO_Utilities_TimeContinous %>%
  mutate(Time.Relax_1 = Time*Relax_1,
         Time.Relax_2 = Time*Relax_2,
         Time.Relax_3 = Time*Relax_3,
         Time.Embarrassed_1 = Time*Embarrassed_1,
         Time.Embarrassed_2 = Time*Embarrassed_2,
         Time.Embarrassed_3 = Time*Embarrassed_3,
         Time.Words_1 = Time*Words_1,
         Time.Words_2 = Time*Words_2,
         Time.Words_3 = Time*Words_3,
         Time.Taste_1 = Time*Taste_1,
         Time.Taste_2 = Time*Taste_2,
         Time.Taste_3 = Time*Taste_3,
         Time.Meals_1 = Time*Meals_1,
         Time.Meals_2 = Time*Meals_2,
         Time.Meals_3 = Time*Meals_3,
         Time.Pain_1 = Time*Pain_1,
         Time.Pain_2 = Time*Pain_2,
         Time.Pain_3 = Time*Pain_3)

DCETTO_TimeContinous_Model_Data <- mlogit.data(DCETTO_Utilities_TimeContinous,
                                               choice = "Choice",
                                               shape = "long",
                                               chid.var = "Observation_ID",
                                               id.var = "Respondent_ID",
                                               alt.var = "Alternative_ID")  




# Debriefing --------------------------------------------------------------


Debriefing <- c("Fatigue", "Understanding", "Difficulty", "Usefulness")		

cal_debriefing <- function(dataset, variables){
  
  Results <- lapply(variables, function(var) {
    n_10 <- sum(dataset[[var]] == 10, na.rm = TRUE)
    p_10 <- round(n_10 / nrow(dataset) * 100, 2)
    Percent <- paste(n_10, " (", p_10, "%)", sep = "")
    n_0 <- sum(dataset[[var]] == 0, na.rm = TRUE)
    p_0 <- round(n_0 / nrow(dataset) * 100, 2)
    Percent2 <- paste(n_0, " (", p_0, "%)", sep = "")
    M <- round(mean(dataset[[var]], na.rm = TRUE), 2) 
    SD <- round(sd(dataset[[var]], na.rm = TRUE), 2) 
    Mean <- paste(M, " (", SD, ")", sep = "")
    
    return(data.frame(Variable = var,  Mean = Mean, PercentLow = Percent2, PercentExtrm = Percent))})
  
  Debriefing <- bind_rows(Results)
  
  return(Debriefing)
}

cal_debriefing(DCE_all_Variables, Debriefing)

cal_debriefing(DCETTO_all_Variables, Debriefing)


# Non-traders calculations --------------------------------------------------------

DCE_ED_non_traders <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCE_Experimental_Design_Wide.xlsx")

DCE_non_traders <- DCE_all_States %>%
  filter(Choice == 1) %>%
  select(-all_of(Attributes)) %>%
  left_join(DCE_ED_non_traders, by = "Choice_Task_ID") %>%
  mutate(Relax_Traded = case_when(
    (Alternative_ID == "A" & (Relax_A > Relax_B)) ~ "No",
    (Alternative_ID == "B" & (Relax_A < Relax_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Embarrassed_Traded = case_when(
    (Alternative_ID == "A" & (Embarrassed_A > Embarrassed_B)) ~ "No",
    (Alternative_ID == "B" & (Embarrassed_A < Embarrassed_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Words_Traded = case_when(
    (Alternative_ID == "A" & (Words_A > Words_B)) ~ "No",
    (Alternative_ID == "B" & (Words_A < Words_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Taste_Traded = case_when(
    (Alternative_ID == "A" & (Taste_A > Taste_B)) ~ "No",
    (Alternative_ID == "B" & (Taste_A < Taste_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Meals_Traded = case_when(
    (Alternative_ID == "A" & (Meals_A > Meals_B)) ~ "No",
    (Alternative_ID == "B" & (Meals_A < Meals_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Pain_Traded = case_when(
    (Alternative_ID == "A" & (Pain_A > Pain_B)) ~ "No",
    (Alternative_ID == "B" & (Pain_A < Pain_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  select(-ends_with(c("_A", "_B")))

rm(DCE_ED_non_traders)


DCE_NT <- DCE_non_traders %>%
  group_by(Respondent_ID) %>%
  summarise(Relax_NT = sum(Relax_Traded == "No", na.rm = TRUE),
            Embarrassed_NT = sum(Embarrassed_Traded == "No", na.rm = TRUE),
            Words_NT = sum(Words_Traded == "No", na.rm = TRUE),
            Taste_NT = sum(Taste_Traded == "No", na.rm = TRUE),
            Meals_NT = sum(Meals_Traded == "No", na.rm = TRUE),
            Pain_NT = sum(Pain_Traded == "No", na.rm = TRUE),
            Side_Pref_A = if_else(all(Alternative_ID == "A"), "Yes", "No"),
            Side_Pref_B = if_else(all(Alternative_ID == "B"), "Yes", "No")) %>%
  ungroup()


DCE_non_traders <- DCE_non_traders %>%
  left_join(DCE_NT, by = "Respondent_ID") %>%
  mutate(Relax_Trade_Test = if_else(Relax_NT == 11, "Fail", "Pass"),
         Embarrassed_Trade_Test = if_else(Embarrassed_NT == 11, "Fail", "Pass"),
         Words_Trade_Test = if_else(Words_NT == 11, "Fail", "Pass"),
         Taste_Trade_Test = if_else(Taste_NT == 11, "Fail", "Pass"),
         Meals_Trade_Test = if_else(Meals_NT == 11, "Fail", "Pass"),
         Pain_Trade_Test = if_else(Pain_NT == 11, "Fail", "Pass")) %>%
  mutate(Lex_Preference = if_else((Relax_Trade_Test == "Pass" &
                                     Embarrassed_Trade_Test == "Pass" &
                                     Words_Trade_Test == "Pass" &
                                     Taste_Trade_Test == "Pass" &
                                     Meals_Trade_Test == "Pass" &
                                     Pain_Trade_Test == "Pass"), "Pass", "Fail" )) %>%
  mutate(Side_Preference = case_when(
    Side_Pref_A == "Yes" ~ "Yes",
    Side_Pref_B == "Yes" ~ "Yes",
    TRUE ~ "No"))

rm(DCE_NT)






#DCE TTO

DCETTO_ED_non_traders <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/NewDesign_DCETTO_Wide.xlsx")

DCETTO_non_traders <- DCETTO_all_States %>%
  filter(Choice == 1) %>%
  select(-all_of(Attributes), -Time) %>%
  left_join(DCETTO_ED_non_traders, by = "Choice_Task_ID") %>%
  mutate(Relax_Traded = case_when(
    (Alternative_ID == "A" & (Relax_A > Relax_B)) ~ "No",
    (Alternative_ID == "B" & (Relax_A < Relax_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Embarrassed_Traded = case_when(
    (Alternative_ID == "A" & (Embarrassed_A > Embarrassed_B)) ~ "No",
    (Alternative_ID == "B" & (Embarrassed_A < Embarrassed_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Words_Traded = case_when(
    (Alternative_ID == "A" & (Words_A > Words_B)) ~ "No",
    (Alternative_ID == "B" & (Words_A < Words_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Taste_Traded = case_when(
    (Alternative_ID == "A" & (Taste_A > Taste_B)) ~ "No",
    (Alternative_ID == "B" & (Taste_A < Taste_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Meals_Traded = case_when(
    (Alternative_ID == "A" & (Meals_A > Meals_B)) ~ "No",
    (Alternative_ID == "B" & (Meals_A < Meals_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Pain_Traded = case_when(
    (Alternative_ID == "A" & (Pain_A > Pain_B)) ~ "No",
    (Alternative_ID == "B" & (Pain_A < Pain_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  mutate(Time_Traded = case_when(
    (Alternative_ID == "A" & (Time_A > Time_B)) ~ "No",
    (Alternative_ID == "B" & (Time_A < Time_B)) ~ "No",
    TRUE ~ "Yes")) %>%
  select(-ends_with(c("_A", "_B")))

rm(DCETTO_ED_non_traders)


DCETTO_NT <- DCETTO_non_traders %>%
  group_by(Respondent_ID) %>%
  summarise(Relax_NT = sum(Relax_Traded == "No", na.rm = TRUE),
            Embarrassed_NT = sum(Embarrassed_Traded == "No", na.rm = TRUE),
            Words_NT = sum(Words_Traded == "No", na.rm = TRUE),
            Taste_NT = sum(Taste_Traded == "No", na.rm = TRUE),
            Meals_NT = sum(Meals_Traded == "No", na.rm = TRUE),
            Pain_NT = sum(Pain_Traded == "No", na.rm = TRUE),
            Time_NT = sum(Time_Traded == "No", na.rm = TRUE),
            Side_Pref_A = if_else(all(Alternative_ID == "A"), "Yes", "No"),
            Side_Pref_B = if_else(all(Alternative_ID == "B"), "Yes", "No")) %>%
  ungroup()


DCETTO_non_traders <- DCETTO_non_traders %>%
  left_join(DCETTO_NT, by = "Respondent_ID") %>%
  mutate(Relax_Trade_Test = if_else(Relax_NT == 11, "Fail", "Pass"),
         Embarrassed_Trade_Test = if_else(Embarrassed_NT == 11, "Fail", "Pass"),
         Words_Trade_Test = if_else(Words_NT == 11, "Fail", "Pass"),
         Taste_Trade_Test = if_else(Taste_NT == 11, "Fail", "Pass"),
         Meals_Trade_Test = if_else(Meals_NT == 11, "Fail", "Pass"),
         Pain_Trade_Test = if_else(Pain_NT == 11, "Fail", "Pass"),
         Time_Trade_Test = if_else(Time_NT == 11, "Fail", "Pass")) %>%
  mutate(Lex_Preference = if_else((Relax_Trade_Test == "Pass" &
                                    Embarrassed_Trade_Test == "Pass" &
                                    Words_Trade_Test == "Pass" &
                                    Taste_Trade_Test == "Pass" &
                                    Meals_Trade_Test == "Pass" &
                                    Pain_Trade_Test == "Pass"), "Pass", "Fail" )) %>%
  mutate(Side_Preference = case_when(
    Side_Pref_A == "Yes" ~ "Yes",
    Side_Pref_B == "Yes" ~ "Yes",
    TRUE ~ "No"))

rm(DCETTO_NT)



Trading_Variables <- c("Relax_NT", "Embarrassed_NT", "Words_NT", "Taste_NT", "Meals_NT", "Pain_NT",
                       "Relax_Trade_Test", "Embarrassed_Trade_Test", "Words_Trade_Test", "Taste_Trade_Test", "Meals_Trade_Test", "Pain_Trade_Test",
                       "Lex_Preference", "Side_Pref_A", "Side_Pref_B","Side_Preference")

# Data Quality --------------------------------------------------------

#Variable_NT: Amount of people that did not trade that variable in x amount of choices. 
#Variable_Trade_Test: Amount of people that never traded for that variable


# DCE

DCE_Data_Quality <- DCE_all_Variables %>%
  left_join(DCE_non_traders, by = "Respondent_ID") %>%
  group_by(Respondent_ID) %>%
  slice(1) %>%
  ungroup()

DCE_Data_Quality <- DCE_Data_Quality %>% 
  mutate(Dominance = if_else(DCE_Dominance == "A", "Pass", "Fail")) %>%
  mutate(Consistency = case_when(
    DCE_B1_T2 == DCE_B1T2_Consistent ~ "Pass",
    DCE_B2_T4 == DCE_B2T4_Consistent ~ "Pass",
    DCE_B3_T1 == DCE_B3T1_Consistent ~ "Pass",
    TRUE ~ "Fail")) %>%
  mutate(Understand = if_else(Understanding == 10, "Fail", "Pass")) %>%
  rowwise %>% 
  mutate(Total_Time = sum(c_across(ends_with("Time_Page")), na.rm = TRUE),
         Mean_Time = mean(c_across(ends_with("Time_Page")), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency == "Pass" & 
                              Lex_Preference == "Pass" &
                              Side_Preference == "No"), "Pass", "Fail")) %>%
  select(Respondent_ID, Understand,
         Duration, Total_Time, Mean_Time,  
         all_of(Trading_Variables),  
         Dominance, Consistency, Overall) 

view(dfSummary(DCE_Data_Quality))



# DCE TTO

DCETTO_Data_Quality <- DCETTO_all_Variables %>%
  left_join(DCETTO_non_traders, by = "Respondent_ID") %>%
  group_by(Respondent_ID) %>%
  slice(1) %>%
  ungroup()

DCETTO_Data_Quality <- DCETTO_Data_Quality %>% 
  mutate(Dominance = if_else(DCETTO_Dominance == "A", "Pass", "Fail")) %>%
  mutate(Consistency = case_when(
    DCETTO_B3_T4 == DCETTO_B3T4_Consis ~ "Pass",
    DCETTO_B2_T1 == DCETTO_B2T1_Con ~ "Pass",
    DCETTO_B1_T2 == DCETTO_B1T2_Con ~ "Pass",
    TRUE ~ "Fail")) %>%
  mutate(Understand = if_else(Understanding == 10, "Fail", "Pass")) %>%
  rowwise %>% 
  mutate(Total_Time = sum(c_across(ends_with("Time_Page")), na.rm = TRUE),
         Mean_Time = mean(c_across(ends_with("Time_Page")), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency == "Pass" & 
                              Lex_Preference == "Pass" &
                              Side_Preference == "No" &
                              Time_Trade_Test == "Pass"), "Pass", "Fail")) %>%
  select(Respondent_ID, Understand,
         Duration, Total_Time, Mean_Time,
         all_of(Trading_Variables),
         Time_NT, Time_Trade_Test,
         Dominance, Consistency, Overall) 


view(dfSummary(DCETTO_Data_Quality))

# proportion of Overall good data quality should be more than 50%
# proportion of non traders of time Should be less than 20%



# DCE Utilities: Conditional Multinomial logit model ---------------------------------


# Intercept ASC_B: If significant, represents bias towards selecting scenario A or B
# If positive odds of choosing b over a are greater, so biased towards left.

DCE_1 <- gmnl(Choice ~ ASC_B + 
              Relax_2 + Relax_3 +
              Embarrassed_2 + Embarrassed_3 +
              Words_2 + Words_3 + 
              Taste_2 + Taste_3 +
              Meals_2 + Meals_3 +
              Pain_2 + Pain_3| 0,
            data = DCE_Model_Data,
            model = "mnl")

summary(DCE_1) 
exp(coef(DCE_1))

# Final model
DCE_2 <- gmnl(Choice ~ 
                Relax_2 + Relax_3 +
                Embarrassed_2 + Embarrassed_3 +
                Words_2 + Words_3 + 
                Taste_2 + Taste_3 +
                Meals_2 + Meals_3 +
                Pain_2 + Pain_3| 0,
              data = DCE_Model_Data,
              model = "mnl")

summary(DCE_2) 
exp(coef(DCE_2))

#Anchoring the utilities into a 0 worst - 1 best oral health scale
Anchored_DCE_All <- as.data.frame(coef(DCE_2)) %>%
  tibble::rownames_to_column("Attribute") %>%
  dplyr::rename(coef = "coef(DCE_2)") %>%
  mutate(Level = case_when(
    grepl("_3$", Attribute) ~ 3,
    grepl("_2$", Attribute) ~ 2)) %>%
  mutate(Worst = sum(coef[Level==3])) %>%
  mutate(Anchored = coef*-1/Worst)


# Model assessment DCE
# 1. Inconsistent coefficients (Increase severity does not decrease utility)
# 2. If inconsistent coefficients then merge the 2 states
# 3. Sign and magnitude of the coefficients (5% significance level)
# 4. Robustness: Model without low quality data (Non traders, consisty fail, dominance fail, debrifing "very difficult to understand", completed the survey to fast)

DCE_Robustness_model <- DCE_Utilities %>%
  left_join(DCE_Data_Quality, by = "Respondent_ID") %>%
  filter(Overall == "Pass")

DCE_Robustness_model <- mlogit.data(DCE_Robustness_model, 
                                    choice = "Choice",
                                    shape = "long",
                                    chid.var = "Observation_ID",
                                    id.var = "Respondent_ID",
                                    alt.var = "Alternative_ID")  

DCE_Robustness_1 <- gmnl(Choice ~ ASC_B + 
                           Relax_2 + Relax_3 +
                           Embarrassed_2 + Embarrassed_3 +
                           Words_2 + Words_3 + 
                           Taste_2 + Taste_3 +
                           Meals_2 + Meals_3 +
                           Pain_2 + Pain_3| 0,
                         data = DCE_Robustness_model,
                         model = "mnl")

summary(DCE_Robustness_1)

DCE_Robustness_2 <- gmnl(Choice ~  
                           Relax_2 + Relax_3 +
                           Embarrassed_2 + Embarrassed_3 +
                           Words_2 + Words_3 + 
                           Taste_2 + Taste_3 +
                           Meals_2 + Meals_3 +
                           Pain_2 + Pain_3| 0,
                         data = DCE_Robustness_model,
                         model = "mnl")

summary(DCE_Robustness_2)

#Anchoring the utilities into a 0 worst - 1 best oral health scale
Anchored_DCE_Robustness <- as.data.frame(coef(DCE_Robustness_2)) %>%
  tibble::rownames_to_column("Attribute") %>%
  dplyr::rename(coef = "coef(DCE_Robustness_2)") %>%
  mutate(Level = case_when(
    grepl("_3$", Attribute) ~ 3,
    grepl("_2$", Attribute) ~ 2)) %>%
  mutate(Worst = sum(coef[Level==3])) %>%
  mutate(Anchored = coef*-1/Worst)




# DCETTO: Conditional multinomial logit model with time interaction --------


# checking constant proportional time trade-off assumption
# Modeling time as categorical and then plotting the coefficients

DCETTO_1 <- gmnl(Choice ~ Time_1 +
                   Time_2 + Time_3 + Time_4 + 
                   Time_5 + Time_6 + Time_7 + 
                   Time_8 + Time_9 + Time_10 | 0,
            data = DCETTO_TimeCategorical_Model_Data,
            method = "bfgs",
            model = "mnl")

summary(DCETTO_1)
exp(coef(DCETTO_1))

Plot_DCE_1 <- data.frame(Years = 1:10,
                         Preferences = coef(DCETTO_1),
                         CI = confint(DCETTO_1, level = 0.95))

ggplot(Plot_DCE_1, aes(x = Years, y = Preferences)) +
  geom_pointrange(aes(ymin = CI.2.5.., ymax = CI.97.5..), colour = "darkgrey", size = 0) +
  geom_point(colour = "black", size = 2) +  
  labs(x = "Life Years", y = "Regression Coefficients") +
  scale_x_continuous(breaks = seq(1, 10, by = 1)) +
  scale_y_continuous(limits = c(0,7.5),
                     breaks = seq(0, 7.5, by = 1)) +
  geom_text(
    label = round(Plot_DCE_1$Preferences, 3),
    nudge_x = 0, nudge_y = 0.2) + 
  theme_classic() +
  theme(axis.title.x = element_text(margin = margin(t = 15)), 
        axis.title.y = element_text(margin = margin(r = 15)),
        text = element_text(size = 16)) 


# Model with main effects (To compare with DCE and calculate maximum willingness to trade time)

DCETTO_2 <- gmnl(Choice ~
              Relax_2 + Relax_3 +
              Embarrassed_2 + Embarrassed_3 +
              Words_2 + Words_3 + 
              Taste_2 + Taste_3 +
              Meals_2 + Meals_3 +
              Pain_2 + Pain_3 +
              Time| 0,
            data = DCETTO_TimeContinous_Model_Data,
            method = "bfgs",
            model = "mnl")

summary(DCETTO_2)
exp(coef(DCETTO_2))


# Model without main effects (because they are expected to be 0)
# otherwise it would indicate preference for health states independent of time
# Intercept ASC_B: If significant, represents bias towards selecting scenario A or B
# If positive odds of choosing b over a are greater, so biased towards left.


DCETTO_3 <- gmnl(Choice ~ ASC_B +
                   Time +
                   Time.Relax_2 + Time.Relax_3 +
                   Time.Embarrassed_2 + Time.Embarrassed_3 +
                   Time.Words_2 + Time.Words_3 +
                   Time.Taste_2 + Time.Taste_3 +
                   Time.Meals_2 + Time.Meals_3 +
                   Time.Pain_2 + Time.Pain_3 | 0,
            data = DCETTO_TimeContinous_Model_Data,
            method = "bfgs",
            model = "mnl")

summary(DCETTO_3)
exp(coef(DCETTO_3))


# Final model without alternative specific constant 

DCETTO_4 <- gmnl(Choice ~ 
                   Time.Relax_2 + Time.Relax_3 +
                   Time.Embarrassed_2 + Time.Embarrassed_3 +
                   Time.Words_2 + Time.Words_3 +
                   Time.Taste_2 + Time.Taste_3 +
                   Time.Meals_2 + Time.Meals_3 +
                   Time.Pain_2 + Time.Pain_3  +
                   Time | 0,
            data = DCETTO_TimeContinous_Model_Data,
            method = "bfgs",
            model = "mnl")

summary(DCETTO_4)
exp(coef(DCETTO_4))




# Conversion to 1-0 full health-dead scale 
# Each coefficient (interaction term) is divided by the coefficient of time
# This gives the utility weight for each level of each dimension

cal_utilities <- function(model, variables, levels = c("_2", "_3")) {
  
  coefficient <- coef(model)
  results <- list() #To append results of the loop, always needed when loop

  for (var in variables) {
    for (level in levels) {
      Interaction_time <- paste0("Time.", var, level)

      Utility <- coefficient[Interaction_time] / coefficient["Time"]

      results <- append(results, 
                        list(data.frame(Variable = var, 
                                        Level = level, 
                                        Utility = round(Utility, 3))
        ))}}
  
  results_df <- dplyr::bind_rows(results)
  return(results_df)
}

cal_utilities(DCETTO_4, Attributes)



#Marginal rates of substitution from main effect model
# Willingness to trade time, dividing main effect by time main effect times the attribute level

WTTT <- as.data.frame(wtp.gmnl(DCETTO_2, wrt = "Time")) 

# Maximum willingness to trade time cannot exceed 10 (Maximum time offered) -> Time overshooting
#Sum of all Willingness to trade time respect time level 3 = 

WTTT["Relax_3", "Estimate"] + 
  WTTT["Embarrassed_3", "Estimate"] + 
  WTTT["Words_3", "Estimate"] +
  WTTT["Taste_3", "Estimate"] +
  WTTT["Meals_3", "Estimate"] + 
  WTTT["Pain_3", "Estimate"]




# Model assessment DCETTO
# 1. Inconsistent coefficients (Increase severity does not decrease utility)
# 2. If inconsistent coefficients then merge the 2 states
# 3. Sign and magnitude of the coefficients (5% significance level)
# 4. Robustness: Model without low quality data (Non traders, consisty fail, dominance fail, debrifing "very difficult to understand", completed the survey to fast)

DCETTO_Robustness_TimeContinous <- DCETTO_Utilities_TimeContinous %>%
  left_join(DCETTO_Data_Quality, by = "Respondent_ID") %>%
  filter(Overall == "Pass")

DCETTO_Robustness_TimeCategorical <- DCETTO_Utilities_TimeCategorical %>%
  left_join(DCETTO_Data_Quality, by = "Respondent_ID") %>%
  filter(Overall == "Pass")


DCETTO_Robustness_TimeContinous <- mlogit.data(DCETTO_Robustness_TimeContinous, 
                                               choice = "Choice",
                                               shape = "long",
                                               chid.var = "Observation_ID",
                                               id.var = "Respondent_ID",
                                               alt.var = "Alternative_ID") 


DCETTO_Robustness_TimeCategorical <- mlogit.data(DCETTO_Robustness_TimeCategorical, 
                                       choice = "Choice",
                                       shape = "long",
                                       chid.var = "Observation_ID",
                                       id.var = "Respondent_ID",
                                       alt.var = "Alternative_ID")  



# checking constant proportional time trade-off assumption
# Modeling time as categorical and then plotting the coefficients

DCETTO_Robustness_1 <- gmnl(Choice ~ Time_1 +
                     Time_2 + Time_3 + Time_4 + 
                     Time_5 + Time_6 + Time_7 + 
                     Time_8 + Time_9 + Time_10 | 0,
                   data = DCETTO_Robustness_TimeCategorical,
                   method = "bfgs",
                   model = "mnl")

summary(DCETTO_Robustness_1)
exp(coef(DCETTO_Robustness_1))

Plot_DCE_2 <- data.frame(Years = 1:10,
                         Preferences = coef(DCETTO_Robustness_1),
                         CI = confint(DCETTO_Robustness_1, level = 0.95))

ggplot(Plot_DCE_2, aes(x = Years, y = Preferences)) +
  geom_pointrange(aes(ymin = CI.2.5.., ymax = CI.97.5..), colour = "darkgrey", size = 0) +
  geom_point(colour = "black", size = 2) +  
  labs(x = "Life Years", y = "Regression Coefficients") +
  scale_x_continuous(breaks = seq(1, 10, by = 1)) +
  scale_y_continuous(limits = c(0,7.5),
                     breaks = seq(0, 7.5, by = 1)) +
  geom_text(
    label = round(Plot_DCE_2$Preferences, 3),
    nudge_x = 0, nudge_y = 0.3) + 
  theme_classic() +
  theme(axis.title.x = element_text(margin = margin(t = 15)), 
        axis.title.y = element_text(margin = margin(r = 15)),
        text = element_text(size = 16)) 



# Model with main effects (To compare with DCE and calculate maximum willingness to trade time)

DCETTO_Robustness_2 <- gmnl(Choice ~
                   Relax_2 + Relax_3 +
                   Embarrassed_2 + Embarrassed_3 +
                   Words_2 + Words_3 + 
                   Taste_2 + Taste_3 +
                   Meals_2 + Meals_3 +
                   Pain_2 + Pain_3 +
                   Time| 0,
                 data = DCETTO_Robustness_TimeContinous,
                 method = "bfgs",
                 model = "mnl")

summary(DCETTO_Robustness_2)
exp(coef(DCETTO_Robustness_2))


# Model without main effects (because they are expected to be 0)
# otherwise it would indicate preference for health states independent of time
# Intercept ASC_B: If significant, represents bias towards selecting scenario A or B
# If positive odds of choosing b over a are greater, so biased towards left.


DCETTO_Robustness_3 <- gmnl(Choice ~ ASC_B +
                   Time +
                   Time.Relax_2 + Time.Relax_3 +
                   Time.Embarrassed_2 + Time.Embarrassed_3 +
                   Time.Words_2 + Time.Words_3 +
                   Time.Taste_2 + Time.Taste_3 +
                   Time.Meals_2 + Time.Meals_3 +
                   Time.Pain_2 + Time.Pain_3 | 0,
                 data = DCETTO_Robustness_TimeContinous,
                 method = "bfgs",
                 model = "mnl")

summary(DCETTO_Robustness_3)
exp(coef(DCETTO_Robustness_3))


# Final model without alternative specific constant 

DCETTO_Robustness_4 <- gmnl(Choice ~ Time +
                   Time.Relax_2 + Time.Relax_3 +
                   Time.Embarrassed_2 + Time.Embarrassed_3 +
                   Time.Words_2 + Time.Words_3 +
                   Time.Taste_2 + Time.Taste_3 +
                   Time.Meals_2 + Time.Meals_3 +
                   Time.Pain_2 + Time.Pain_3 | 0,
                 data = DCETTO_Robustness_TimeContinous,
                 method = "bfgs",
                 model = "mnl")

summary(DCETTO_Robustness_4)
exp(coef(DCETTO_Robustness_4))

# Conversion to 1-0 full health-dead scale 
# Each coefficient (interaction term) is divided by the coefficient of time
# This gives the utility weight for each level of each dimension


cal_utilities(DCETTO_Robustness_4, Attributes)



#Marginal rates of substitution from main effect model
# Willingness to trade time, dividing main effect by time main effect times the attribute level

WTTT_Robustness <- as.data.frame(wtp.gmnl(DCETTO_Robustness_2, wrt = "Time")) 

# Maximum willingness to trade time cannot exceed 10 (Maximum time offered) -> Time overshooting
#Sum of all Willingness to trade time respect time level 3 = 

WTTT_Robustness["Relax_3", "Estimate"] + 
  WTTT_Robustness["Embarrassed_3", "Estimate"] + 
  WTTT_Robustness["Words_3", "Estimate"] +
  WTTT_Robustness["Taste_3", "Estimate"] +
  WTTT_Robustness["Meals_3", "Estimate"] + 
  WTTT_Robustness["Pain_3", "Estimate"]



# Final utility weights DCE ---------------------------------------------------


DCE_Final <- DCE_all_Variables %>% 
  mutate(Dominance = if_else(DCE_Dominance == "A", "Pass", "Fail")) %>%
  mutate(Consistency = case_when(
    DCE_B1_T2 == DCE_B1T2_Consistent ~ "Pass",
    DCE_B2_T4 == DCE_B2T4_Consistent ~ "Pass",
    DCE_B3_T1 == DCE_B3T1_Consistent ~ "Pass",
    TRUE ~ "Fail")) %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency == "Pass"), "Pass", "Fail")) 

view(dfSummary(DCE_Final$Overall))

DCE_Final_model <- DCE_Utilities %>%
  left_join(DCE_Final, by = "Respondent_ID") %>%
  filter(Overall == "Pass")

DCE_Final_model <- mlogit.data(DCE_Final_model, 
                                    choice = "Choice",
                                    shape = "long",
                                    chid.var = "Observation_ID",
                                    id.var = "Respondent_ID",
                                    alt.var = "Alternative_ID")  

DCE_Final_1 <- gmnl(Choice ~ ASC_B + 
                           Relax_2 + Relax_3 +
                           Embarrassed_2 + Embarrassed_3 +
                           Words_2 + Words_3 + 
                           Taste_2 + Taste_3 +
                           Meals_2 + Meals_3 +
                           Pain_2 + Pain_3| 0,
                         data = DCE_Final_model,
                         model = "mnl")

summary(DCE_Final_1)

DCE_Final_2 <- gmnl(Choice ~  
                           Relax_2 + Relax_3 +
                           Embarrassed_2 + Embarrassed_3 +
                           Words_2 + Words_3 + 
                           Taste_2 + Taste_3 +
                           Meals_2 + Meals_3 +
                           Pain_2 + Pain_3| 0,
                         data = DCE_Final_model,
                         model = "mnl")

summary(DCE_Final_2)


#Getting anchored utilities in a 0 worst to 1 best oral health scale
Anchored_DCE_Final <- as.data.frame(coef(DCE_Final_2)) %>%
  tibble::rownames_to_column("Attribute") %>%
  dplyr::rename(coef = "coef(DCE_Final_2)") %>%
  mutate(Level = case_when(
    grepl("_3$", Attribute) ~ 3,
    grepl("_2$", Attribute) ~ 2)) %>%
  mutate(Worst = sum(coef[Level==3])) %>%
  mutate(Anchored = coef*-1/Worst)





# Final utility weights DCEtto ---------------------------------------------------


DCETTO_Final <- DCETTO_all_Variables %>% 
  mutate(Dominance = if_else(DCETTO_Dominance == "A", "Pass", "Fail")) %>%
  mutate(Consistency = case_when(
    DCETTO_B3_T4 == DCETTO_B3T4_Consis ~ "Pass",
    DCETTO_B2_T1 == DCETTO_B2T1_Con ~ "Pass",
    DCETTO_B1_T2 == DCETTO_B1T2_Con ~ "Pass",
    TRUE ~ "Fail")) %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency == "Pass"), "Pass", "Fail")) 

view(dfSummary(DCETTO_Final$Overall))

DCETTO_Final_model <- DCETTO_Utilities_TimeContinous %>%
  left_join(DCETTO_Final, by = "Respondent_ID") %>%
  filter(Overall == "Pass")



DCETTO_Final_model <- mlogit.data(DCETTO_Final_model, 
                               choice = "Choice",
                               shape = "long",
                               chid.var = "Observation_ID",
                               id.var = "Respondent_ID",
                               alt.var = "Alternative_ID")  



DCETTO_Final_1 <- gmnl(Choice ~ ASC_B + 
                         Time.Relax_2 + Time.Relax_3 +
                         Time.Embarrassed_2 + Time.Embarrassed_3 +
                         Time.Words_2 + Time.Words_3 +
                         Time.Taste_2 + Time.Taste_3 +
                         Time.Meals_2 + Time.Meals_3 +
                         Time.Pain_2 + Time.Pain_3  +
                         Time | 0,
                       data = DCETTO_Final_model,
                       method = "bfgs",
                       model = "mnl")

summary(DCETTO_Final_1)

DCETTO_Final_2 <- gmnl(Choice ~  
                         Time.Relax_2 + Time.Relax_3 +
                         Time.Embarrassed_2 + Time.Embarrassed_3 +
                         Time.Words_2 + Time.Words_3 +
                         Time.Taste_2 + Time.Taste_3 +
                         Time.Meals_2 + Time.Meals_3 +
                         Time.Pain_2 + Time.Pain_3  +
                         Time | 0,
                    data = DCETTO_Final_model,
                    method = "bfgs",
                    model = "mnl")

summary(DCETTO_Final_2)


#Getting anchored utilities in a 0 worst to 1 best oral health scale

cal_utilities(DCETTO_Final_2, Attributes)




