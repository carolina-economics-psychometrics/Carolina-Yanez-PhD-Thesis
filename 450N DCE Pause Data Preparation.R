
# Libraries
library(readr)
library(dplyr)
library(stringr)
library(summarytools)
library(tidyr)

#Remember to ctrl+f find the word "submit" from the dataset in the excel file and "delete all"
#Remember to ctrl+f find the word the word " (in seconds)" from dataset in the excel file and "delete all"
#In csv it is necessary to delete the first row
#Remember to delete those who did not fill the consent form (probably opened the survey and then did not respond)


# Preparing data ---------------------------------------------------------

#Dataset
OHIP_valuation <- read_csv("C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N Pause Data.csv",
                           show_col_types = FALSE)

OHIP_valuation <- OHIP_valuation %>%
  mutate(across(where(is.character), str_trim)) %>%
  mutate(Respondent_ID = 1:nrow(OHIP_valuation)) %>%
  mutate(Age_Group = cut(Age,
                         breaks = c(-Inf, 1960, 1970, 1980, 1990, 2000, 2007, Inf),
                         labels = c("65+", "55-64", "45-54", "35-44", "25-34", "18-24", "18-"),
                         right = FALSE)) %>%
  relocate("Age_Group", .after = Age) %>%
  filter(Consent_Form == "Statement_1,Statement_2,Statement_3,Statement_4,Statement_5,Statement_6") #484 - 482 = 2 did not consent


General_Survey <- c("Respondent_ID", "ResponseId", "Duration", "Finished", "gc", "Progress")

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
                   "DCETTO_B1_T2_Time_Page", "DCETTO_B1_T2",
                   "DCETTO_B1_T5_Time_Page", "DCETTO_B1_T5",
                   "DCETTO_B1_T11_Time_Page", "DCETTO_B1_T11",
                   "DCETTO_B1_T14_Time_Page", "DCETTO_B1_T14",
                   "DCETTO_B1_T17_Time_Page", "DCETTO_B1_T17",
                   "DCETTO_B1_T18_Time_Page", "DCETTO_B1_T18",
                   "DCETTO_B1_T19_Time_Page", "DCETTO_B1_T19",
                   "DCETTO_B1_T24_Time_Page", "DCETTO_B1_T24",
                   "DCETTO_B1_T26_Time_Page", "DCETTO_B1_T26",
                   "DCETTO_B1_T27_Time_Page", "DCETTO_B1_T27",
                   "DCETTO_B1_T33_Time_Page", "DCETTO_B1_T33",
                   "DCETTO_Dom_Time_Page", "DCETTO_Dominance",
                   "DCETTO_B1T2_Con_Time_Page", "DCETTO_B1T2_Con")

DCETTO_Block2 <- c("DCETTO_Warm_up_Time_Page", "DCETTO_Warm_up_1",
                   "DCETTO_B2_T1_Time_Page", "DCETTO_B2_T1",
                   "DCETTO_B2_T3_Time_Page", "DCETTO_B2_T3",
                   "DCETTO_B2_T6_Time_Page", "DCETTO_B2_T6",
                   "DCETTO_B2_T8_Time_Page", "DCETTO_B2_T8",
                   "DCETTO_B2_T12_Time_Page", "DCETTO_B2_T12",
                   "DCETTO_B2_T15_Time_Page", "DCETTO_B2_T15",
                   "DCETTO_B2_T16_Time_Page", "DCETTO_B2_T16",
                   "DCETTO_B2_T20_Time_Page", "DCETTO_B2_T20",
                   "DCETTO_B2_T25_Time_Page", "DCETTO_B2_T25",
                   "DCETTO_B2_T30_Time_Page", "DCETTO_B2_T30",
                   "DCETTO_B2_T32_Time_Page", "DCETTO_B2_T32",
                   "DCETTO_Dom_Time_Page", "DCETTO_Dominance",
                   "DCETTO_B2T1_Con_Time_Page", "DCETTO_B2T1_Con")

  
DCETTO_Block3 <- c("DCETTO_Warm_up_Time_Page", "DCETTO_Warm_up_1",
                   "DCETTO_B3_T4_Time_Page", "DCETTO_B3_T4",
                   "DCETTO_B3_T7_Time_Page", "DCETTO_B3_T7",
                   "DCETTO_B3_T9_Time_Page", "DCETTO_B3_T9",
                   "DCETTO_B3_T10_Time_Page", "DCETTO_B3_T10",
                   "DCETTO_B3_T13_Time_Page", "DCETTO_B3_T13",
                   "DCETTO_B3_T21_Time_Page", "DCETTO_B3_T21",
                   "DCETTO_B3_T22_Time_Page", "DCETTO_B3_T22",
                   "DCETTO_B3_T23_Time_Page", "DCETTO_B3_T23",
                   "DCETTO_B3_T28_Time_Page", "DCETTO_B3_T28",
                   "DCETTO_B3_T29_Time_Page", "DCETTO_B3_T29",
                   "DCETTO_B3_T31_Time_Page", "DCETTO_B3_T31",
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
  filter(!is.na(DCE_warm_up_1)) # Started DCE

DCE_Block1_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block1, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B1T2_Consistent)) # finish DCE Block 1

DCE_Block2_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block2, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B2T4_Consistent)) # finish DCE Block 2

DCE_Block3_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B3T1_Consistent)) # finish DCE Block 3

DCETTO_all_Variables <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block1, DCETTO_Block2, DCETTO_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_Warm_up_1)) # Started DCETTO

DCETTO_Block1_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block1, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B1T2_Con)) # finish DCETTO Block 1

DCETTO_Block2_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block2, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B2T1_Con)) # finish DCETTO Block 2

DCETTO_Block3_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B3T4_Consis)) # finish DCETTO Block 3

TTO_all_Variables <- OHIP_valuation %>%
  filter(!is.na(TTO_Warm_up_1)) %>%
  select(General_Survey, Section_1_Variables_DCETTO, starts_with("TTO"), Debriefing, Section_3_Variables) %>%
  select(-"TTO_Warmup_1_Time_First Click", 
         -"TTO_Warmup_1_Time_Last Click",
         -"TTO_Warmup_1_Time_Click Count",
         -"TTO_Warmup_2_Time_First Click",
         -"TTO_Warmup_2_Time_Last Click",
         -"TTO_Warmup_2_Time_Click Count") # Started TTO

TTO_Block1_Data <- TTO_all_Variables %>%
  filter(TTOB1S9Consist_10y %in% c("A", "B", "C")) # Finished TTO Block 1

TTO_Block2_Data <- TTO_all_Variables %>%
  filter(TTOB2S8Consist_10y %in% c("A", "B", "C")) # Finished TTO Block 2

TTO_Block3_Data <- TTO_all_Variables %>%
  filter(TTOB3S17Consist_10y %in% c("A", "B", "C")) # Finished TTO Block 3

Repeated <- bind_rows(
  select(DCE_Block1_Data, Respondent_ID),
  select(DCE_Block2_Data, Respondent_ID),
  select(DCE_Block3_Data, Respondent_ID),
  select(DCETTO_Block1_Data, Respondent_ID),
  select(DCETTO_Block2_Data, Respondent_ID),
  select(DCETTO_Block3_Data, Respondent_ID),
  select(TTO_Block1_Data, Respondent_ID),
  select(TTO_Block2_Data, Respondent_ID),
  select(TTO_Block3_Data, Respondent_ID)) #467 finished choice tasks OK

Repeated %>%
  group_by(Respondent_ID) %>%
  filter(n() > 1) %>%
  ungroup() # No repeated ID, no person assigned to 2 different blocks

Repeated <- bind_rows(
  select(DCE_all_Variables, Respondent_ID),
  select(DCETTO_all_Variables, Respondent_ID),
  select(TTO_all_Variables, Respondent_ID)) #475 assigned to blocks OK

Repeated %>%
  group_by(Respondent_ID) %>%
  filter(n() > 1) %>%
  ungroup() # No repeated ID, no person assigned to 2 different exercises


rm(DCE_Block1, DCE_Block2, DCE_Block3, DCE_Block1_Data, DCE_Block2_Data, DCE_Block3_Data,
   DCETTO_Block1, DCETTO_Block2, DCETTO_Block3, DCETTO_Block1_Data, DCETTO_Block2_Data, DCETTO_Block3_Data,
   TTO_Block1_Data, TTO_Block2_Data, TTO_Block3_Data)

# Assessing and eliminating Dropping out ------------------------------------------------------

## Dropping in section 1

anti_join(OHIP_valuation, Repeated, by = "Respondent_ID") # 7 dropped in section 1

rm(Repeated, OHIP_valuation)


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
  filter(Quit == "No") #167 ok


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
  filter(Quit == "No") #142 ok


## TTO later because it requires more previous data manipulation 



# Eliminating speeders ----------------------------------------------------

# DCE
DCE_all_Variables <- DCE_all_Variables %>% 
  filter(Duration >= 360) #-9 speeders

# Saving DCE Dataset for final sample assessments
write.csv(DCE_all_Variables, "C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/4 Total sample/DCE 450 Data.csv")


# DCETTO
DCETTO_all_Variables <- DCETTO_all_Variables %>% 
  filter(Duration >= 360) # -3 speeders


## TTO later because it requires more previous data manipulation 


# Preparing TTO Dataset ---------------------------------------------------

TTO_Utilities <- TTO_all_Variables %>%
  select("Respondent_ID", starts_with("TTO")) %>%
  select(-ends_with("Page"))  

TTO_Utilities <- reshape2::melt(TTO_Utilities, id.vars = c("Respondent_ID")) %>%
  na.omit() %>%
  arrange(Respondent_ID, variable) 
  
TTO_10y <- TTO_Utilities %>%
  filter(str_detect(variable, "10y")) %>%
  separate(variable, into = c("TTO", "State", "State_n", "Healthy_Years"), sep = "_", remove = FALSE) %>%
  mutate(State_ID = if_else(State == "State", paste(State, State_n, sep = "_"), State)) %>%
  mutate(State_ID = if_else(State_ID == "10y", TTO, State_ID)) %>%
  mutate(Full_Health = if_else(value == "A", "Worse", (if_else(value == "B", "Better", "Equal")))) %>%
  select (Respondent_ID, State_ID, Full_Health)

TTO_0y <- TTO_Utilities %>%
  filter(str_detect(variable, "_0y")) %>%
  separate(variable, into = c("TTO", "State", "State_n", "Healthy_Years"), sep = "_", remove = FALSE) %>%
  mutate(State_ID = if_else(State == "State", paste(State, State_n, sep = "_"), State)) %>%
  mutate(State_ID = if_else(State_ID == "0y", TTO, State_ID)) %>%
  mutate(Death = if_else(value == "A", "Worse", (if_else(value == "B", "Better", "Equal")))) %>%
  select (Respondent_ID, State_ID, Death)  
    
TTO_Consistency <- TTO_Utilities %>%
  filter(str_detect(variable, "TTOB")) %>%
  separate(variable, into = c("State_ID", "Years"), sep = "_", remove = FALSE) %>%
  group_by(Respondent_ID, State_ID) %>%
  slice_tail(n = 1) %>%
  ungroup() 

n_distinct(TTO_Consistency$State_ID) #3, no lost state


TTO_all_States <- TTO_Utilities %>%
  filter(!str_detect(variable, "TTOB") & !str_detect(variable, "TTO_Warm")) %>%
  separate(variable, into = c("TTO", "State", "State_n", "Years"), sep = "_", remove = FALSE) %>%
  mutate(Years = coalesce(Years, State_n)) %>%
  mutate(State_ID = if_else(State == "State", paste(State, State_n, sep = "_"), State)) %>%
  group_by(Respondent_ID, State_ID) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select (Respondent_ID, variable, State_ID, Years, value) %>%
  bind_rows(TTO_Consistency) %>%
  left_join(TTO_10y, by=c("Respondent_ID", "State_ID")) %>%
  left_join(TTO_0y, by=c("Respondent_ID", "State_ID")) %>%
  mutate(Years_Offered = case_when(
    Years == "5.5y" ~ 5.5,
    Years == "6.5y" ~ 6.5,
    Years == "7.5y" ~ 7.5,
    Years == "8.5y" ~ 8.5,
    Years == "9.5y" ~ 9.5,
    Years == "4.5y" ~ 4.5,
    Years == "3.5y" ~ 3.5,
    Years == "2.5y" ~ 2.5,
    Years == "1.5y" ~ 1.5,
    Years == "0.5y" ~ 0.5,
    Years == "End" ~ 0)) %>%
  mutate(Healthy_Years = case_when(
    value %in% c("A", "C")  ~ (Years_Offered),
    value == "B" ~ (Years_Offered + 0.5))) %>%
  mutate(Trade_Years = (10-Healthy_Years)) %>%
  mutate(Utility = case_when(
    Death %in% c("Worse", "Equal") ~ ((Healthy_Years/10)-1),
    Death == "Better"~ (Healthy_Years/10))) %>%
  mutate(Choice = value) %>%
  select (Respondent_ID, State_ID, Full_Health, Death, Years_Offered, Choice, Healthy_Years,Trade_Years, Utility) 

n_distinct(TTO_all_States$State_ID) #22, no lost state


rm(TTO_0y, TTO_10y, TTO_Consistency, TTO_Utilities)


# number of TTO tasks before quiting

TTO_Burden <- TTO_all_States %>%
  group_by(Respondent_ID) %>%
  count("State_ID", na.rm = TRUE) %>%
  mutate(Task_n = n) %>%
  select(Respondent_ID, Task_n)

TTO_all_Variables <- TTO_all_Variables %>%
  left_join(TTO_Burden, by = "Respondent_ID") %>%
  mutate(Quit = if_else(Task_n == 8, "No", "Yes")) %>% #1 Worst, 6 States, 1 Consitency = 8
  mutate(Quit = if_else(is.na(Task_n), "Yes", Quit),
         Task_n = if_else(is.na(Task_n), 0, Task_n)) %>%
  relocate(c("Task_n","Quit"), .after = Progress)

freq(TTO_all_Variables$Task_n) #1 NA meaning that only did the warm_up exercise
freq(TTO_all_Variables$Quit) # 32% = 0, 77% = 1, 86% = 4

rm(TTO_Burden)


# Eliminating people who drop out & speeders

TTO_Drop <- TTO_all_Variables %>%
  filter(Quit == "Yes")

TTO_all_Variables <- TTO_all_Variables %>%
  filter(Quit == "No") #158 ok

TTO_all_Variables <- TTO_all_Variables %>% 
  filter(Duration >= 360) # No speeders

TTO_all_States <- TTO_all_States %>%
  filter(!Respondent_ID %in% c(TTO_Drop$Respondent_ID)) # -5 observations, OK

rm(TTO_Drop)


# Saving datasets ---------------------------------------------------------

write.csv(DCE_all_Variables, "C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N DCE.csv", row.names = FALSE)
write.csv(DCETTO_all_Variables, "C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N DCETTO.csv", row.names = FALSE)
write.csv(TTO_all_Variables, "C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N TTO.csv", row.names = FALSE)
write.csv(TTO_all_States, "C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N TTO States.csv", row.names = FALSE)






