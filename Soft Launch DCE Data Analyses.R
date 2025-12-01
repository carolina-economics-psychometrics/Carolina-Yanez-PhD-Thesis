

# Libraries
library(readr)
library(dplyr)
library(stringr)
library(summarytools)
library(tidyr)
library(readxl)

library(readr)



library(dplyr)
library(tidyr)
library(purrr)
library(summarytools)
library(mlogit)
library(stringr)

library(reshape2)
library(gmnl)
library(plm)   # Panel data models (Random Effects)
library(nlme)  # GLS estimation
library(sjstats) # to check accuracy of the linear regression (Mapping)
library(ggplot2)
library(maxLik) # to join likelihoods for a hybrid model

#Remember to ctrl+f find the word "submit" from the dataset in the excel file and "delete all"
#Remember to ctrl+f find the word the word " (in seconds)" from dataset in the excel file and "delete all"
#Remember to add "Residency", to the Section_1_Variables
#Search in the dataset in the TTO variables for 5,5 and change it to 5.5, then change it in the code "Preparing TTO Dataset"
#In csv it is necessary to delete the first row


# Preparing data ---------------------------------------------------------

#Dataset
OHIP_valuation <- read_csv("C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/2 Soft launch/Soft Launch Data.csv")


OHIP_valuation <- OHIP_valuation %>%
  mutate(across(where(is.character), str_trim)) %>%
  dplyr::rename(Respondent_ID = ResponseId) %>%
  mutate(Respondent_ID = 1:nrow(OHIP_valuation)) %>%
  mutate(PP_Pain = Previous_Problems_1,
         PP_Pain_warm = Previous_Problems_2,
         PP_Pain_cold = Previous_Problems_3,
         PP_Gingivitis = Previous_Problems_4,
         PP_Infections = Previous_Problems_5,
         PP_Xerostomia = Previous_Problems_6,
         PP_Bruxism = Previous_Problems_7,
         PP_Pain_tmj = Previous_Problems_8,
         PP_Trauma = Previous_Problems_9,
         PP_Missing = Previous_Problems_10,
         PP_Other = Previous_Problems_11,
         PP_None = Previous_Problems_0) %>%
  mutate(Age_Group = cut(Age,
                         breaks = c(-Inf, 1960, 1970, 1980, 1990, 2000, 2006, Inf),
                         labels = c("65+", "55-64", "45-54", "35-44", "25-34", "18-24", "18-"),
                         right = FALSE)) %>%
  relocate("Age_Group", .after = Age)


Attributes <- c("Relax", "Embarrassed", "Words", "Taste", "Meals", "Pain")

General_Survey <- c("Respondent_ID", "Duration", "Finished", "gc")

Section_1_Variables_DCE <- c("Age", "Gender", "Residency",
                             "PP_Pain", "PP_Pain_warm", "PP_Pain_cold", "PP_Gingivitis", "PP_Infections", "PP_Xerostomia",
                             "PP_Bruxism", "PP_Pain_tmj", "PP_Trauma", "PP_Missing", "PP_Other", "PP_None",
                             "Worst_Problem_Others", "Worst_Problem_You", "Duration_Worst_Probl",
                             "OHIP_6_Relax", "OHIP_6_Embarrassed", "OHIP_6_Words", "OHIP_6_Taste", "OHIP_6_Meals", "OHIP_6_Pain")

Section_1_Variables_DCETTO <- c("Age", "Gender", 
                                "PP_Pain", "PP_Pain_warm", "PP_Pain_cold", "PP_Gingivitis", "PP_Infections", "PP_Xerostomia",
                                "PP_Bruxism", "PP_Pain_tmj", "PP_Trauma", "PP_Missing", "PP_Other", "PP_None", 
                                "Worst_Problem_Others", "Worst_Problem_You", "Duration_Worst_Probl",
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
  filter(!is.na(DCE_B1_T2) | !is.na(DCE_B2_T4) | !is.na(DCE_B3_T1)) 

DCE_Block1_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block1, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B1_T2))

DCE_Block2_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block2, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B2_T4)) 

DCE_Block3_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCE, DCE_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCE_B3_T1)) 

DCETTO_all_Variables <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block1, DCETTO_Block2, DCETTO_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B1_T2) | !is.na(DCETTO_B2_T1) | !is.na(DCETTO_B3_T4)) 

DCETTO_Block1_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block1, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B1_T2))

DCETTO_Block2_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block2, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B2_T1)) 

DCETTO_Block3_Data <- OHIP_valuation %>% 
  select(General_Survey, Section_1_Variables_DCETTO, DCETTO_Block3, Debriefing, Section_3_Variables) %>%
  filter(!is.na(DCETTO_B3_T4)) 

TTO_all_Variables <- OHIP_valuation %>%
  filter(is.na(DCE_B1_T2) & is.na(DCE_B2_T4) & is.na(DCE_B3_T1) & is.na(DCETTO_B1_T2) & is.na(DCETTO_B2_T1) & is.na(DCETTO_B3_T4)) %>%
  select(General_Survey, Section_1_Variables_DCETTO, starts_with("TTO"), Debriefing, Section_3_Variables) %>%
  select(-"TTO_Warmup_1_Time_First Click", 
         -"TTO_Warmup_1_Time_Last Click",
         -"TTO_Warmup_1_Time_Click Count",
         -"TTO_Warmup_2_Time_First Click",
         -"TTO_Warmup_2_Time_Last Click",
         -"TTO_Warmup_2_Time_Click Count")

TTO_Block1_Data <- TTO_all_Variables %>%
  filter(TTOB1S9Consist_10y %in% c("A", "B", "C"))

TTO_Block2_Data <- TTO_all_Variables %>%
  filter(TTOB2S8Consist_10y %in% c("A", "B", "C"))

TTO_Block3_Data <- TTO_all_Variables %>%
  filter(TTOB3S17Consist_10y %in% c("A", "B", "C"))

Repeated <- bind_rows(
  select(DCE_Block1_Data, Respondent_ID),
  select(DCE_Block2_Data, Respondent_ID),
  select(DCE_Block3_Data, Respondent_ID),
  select(DCETTO_Block1_Data, Respondent_ID),
  select(DCETTO_Block2_Data, Respondent_ID),
  select(DCETTO_Block3_Data, Respondent_ID),
  select(TTO_Block1_Data, Respondent_ID),
  select(TTO_Block2_Data, Respondent_ID),
  select(TTO_Block3_Data, Respondent_ID)) #100 rows = 100 participants, OK

Repeated %>%
  group_by(Respondent_ID) %>%
  filter(n() > 1) %>%
  ungroup()


rm(Repeated, 
   DCE_Block1, DCE_Block2, DCE_Block3, DCE_Block1_Data, DCE_Block2_Data, DCE_Block3_Data,
   DCETTO_Block1, DCETTO_Block2, DCETTO_Block3, DCETTO_Block1_Data, DCETTO_Block2_Data, DCETTO_Block3_Data,
   TTO_Block1_Data, TTO_Block2_Data, TTO_Block3_Data)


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

DCE_Experimental_Design <- read_excel("C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCE_Experimental_Design.xlsx")


DCE_all_States <- DCE_Utilities %>%
  left_join(DCE_Experimental_Design, by = c("Choice_Task_ID", "Alternative_ID"))


rm(DCE_Experimental_Design, DCE_Utilities)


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

DCETTO_Experimental_Design <- read_excel("C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCETTO_Experimental_Design.xlsx")


DCETTO_all_States <- DCETTO_Utilities %>%
  left_join(DCETTO_Experimental_Design, by = c("Choice_Task_ID", "Alternative_ID"))


rm(DCETTO_Utilities, DCETTO_Experimental_Design, DCETTO_ED_TimeCategorical, DCETTO_ED_TimeContinous)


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





# Checking Quotas ---------------------------------------------------------

Survey <- c("DCE_all_Variables", "DCETTO_all_Variables", "TTO_all_Variables", "OHIP_valuation")

cal_duration <- function(dataset_name){
  dataset <- get(dataset_name)
  mean <- round(mean(dataset$Duration),2)
  sd <- round(sd(dataset$Duration), 2)
  median <- round(median(dataset$Duration), 2)
  Q1 <- quantile(dataset$Duration, 0.25)
  Q3 <- quantile(dataset$Duration, 0.75)

  Results <- data.frame(dataset = dataset_name,
                        mean= paste(mean, " (", sd, ")", sep = ""), 
                        median=  paste(median, " (", Q1, "-", Q3, ")", sep = ""))
}


bind_rows(lapply(Survey, cal_duration))

freq(OHIP_valuation$Age_Group)
freq(OHIP_valuation$Gender)
freq(OHIP_valuation$Residency)

rm(OHIP_valuation)

# Debriefing --------------------------------------------------------------

cal_debriefing <- function(dataset, variables){
  
  Results <- lapply(variables, function(var) {
    n_10 <- sum(dataset[[var]] == 10, na.rm = TRUE)
    p_10 <- round(n_10 / nrow(dataset) * 100, 2)
    Percent <- paste(n_10, " (", p_10, "%)", sep = "")
    Mean <- round(mean(dataset[[var]], na.rm = TRUE), 2) 
    
    return(data.frame(Variable = var, Percent = Percent, Mean = Mean))})
  
  Debriefing <- bind_rows(Results)
  
  return(Debriefing)
}
  
cal_debriefing(DCE_all_Variables, Debriefing)
cal_debriefing(DCETTO_all_Variables, Debriefing)
cal_debriefing(TTO_all_Variables, Debriefing)

freq(DCE_all_Variables$Usefulness)
freq(DCETTO_all_Variables$Usefulness)
freq(TTO_all_Variables$Usefulness)



# Participants burden (dropping out) ------------------------------------------------------

#Number of task choices before quiting

# DCE
DCE_all_Variables <- DCE_all_Variables %>%
  rowwise %>% 
  mutate(DCETask_n = sum(c_across((starts_with("DCE") & !ends_with("Page"))) %in% c("A","B"), na.rm = TRUE)) %>%
  mutate(Quit = if_else(DCETask_n == 14, "No", "Yes")) #1 warm_up, 11 tasks, 1 dominance, 1 consistency = 14

freq(DCE_all_Variables$DCETask_n)
freq(DCE_all_Variables$Quit)  


# DCETTO
DCETTO_all_Variables <- DCETTO_all_Variables %>%
  rowwise %>% 
  mutate(DCETask_n = sum(c_across((starts_with("DCETTO") & !ends_with("Page"))) %in% c("A","B"), na.rm = TRUE)) %>%
  mutate(Quit = if_else(DCETask_n == 14, "No", "Yes")) #1 warm_up, 11 tasks, 1 dominance, 1 consistency = 14

freq(DCETTO_all_Variables$DCETask_n)
freq(DCETTO_all_Variables$Quit)

# TTO
TTO_Burden <- TTO_all_States %>%
  group_by(Respondent_ID) %>%
  count("State_ID", na.rm = TRUE) %>%
  mutate(TTOTask_n = n) %>%
  select(Respondent_ID, TTOTask_n)

TTO_all_Variables <- TTO_all_Variables %>%
  left_join(TTO_Burden, by = "Respondent_ID") %>%
  mutate(Quit = if_else(TTOTask_n == 8, "No", "Yes")) #1 Worst, 6 States, 1 Consitency = 8 

freq(TTO_all_Variables$TTOTask_n)
freq(TTO_all_Variables$Quit)

rm(TTO_Burden)


# Non-traders calculations --------------------------------------------------------

DCE_ED_non_traders <- read_excel("C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCE_Experimental_Design_Wide.xlsx")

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

DCETTO_ED_non_traders <- read_excel("C:/Users/carol/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCETTO_Experimental_Design_Wide.xlsx")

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
  mutate(Time_Test_Fast = if_else(Duration >= 313, "Pass", "Fail")) %>%
  mutate(Time_Test_Slow = if_else(Duration <= 1254, "Pass", "Fail")) %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency == "Pass" & 
                              Understand == "Pass" &
                              Lex_Preference == "Pass" &
                              Side_Preference == "No" &
                              Time_Test_Fast == "Pass" &
                              Time_Test_Slow == "Pass"), "Pass", "Fail")) %>%
  select(Respondent_ID, Understand,
         Duration, Total_Time, Mean_Time, Time_Test_Fast, Time_Test_Slow,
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
  mutate(Time_Test_Fast = if_else(Duration >= 313, "Pass", "Fail")) %>%
  mutate(Time_Test_Slow = if_else(Duration <= 1254, "Pass", "Fail")) %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency == "Pass" & 
                              Understand == "Pass" &
                              Lex_Preference == "Pass" &
                              Side_Preference == "No" &
                              Time_Trade_Test == "Pass" &
                              Time_Test_Fast == "Pass" &
                              Time_Test_Slow == "Pass"), "Pass", "Fail")) %>%
  select(Respondent_ID, Understand,
         Duration, Total_Time, Mean_Time, Time_Test_Fast, Time_Test_Slow, 
         all_of(Trading_Variables),
         Time_NT, Time_Trade_Test,
         Dominance, Consistency, Overall) 


view(dfSummary(DCETTO_Data_Quality))


                

# TTO 

#Not trading time in TTO would be Healthy_Years = 9.5, Option B --> Trade_Years = 0
#Not_trading variable = amount of states were the participant did not trade time
TTO_non_traders <- TTO_all_States %>%
  group_by(Respondent_ID) %>%
  summarise(Not_trading = sum(Trade_Years == 0, na.rm = TRUE)) %>%
  ungroup()

TTO_Data_Quality <- TTO_all_States %>%
  left_join(TTO_all_Variables, by = "Respondent_ID") %>%
  left_join(TTO_non_traders, by = "Respondent_ID") %>%
  select(c("Respondent_ID", "State_ID", "Utility", "Understanding", "Not_trading", "Duration")) %>%
  spread(key = State_ID, value = Utility) %>%
  mutate(Consistency = case_when(
    State_9 == TTOB1S9Consist ~ "Pass",
    State_8 == TTOB2S8Consist ~ "Pass",
    State_17 == TTOB3S17Consist ~ "Pass",
    TRUE ~ "Fail")) %>%
  mutate(Understand = if_else(Understanding == 10, "Fail", "Pass")) %>%
  mutate(Time_Trade_Test = if_else(Not_trading == 8, "Fail", "Pass")) %>%
  rowwise() %>%  
  mutate(Reported_Worse = if_else(any(c_across(starts_with("State_")) <= Worst, na.rm = TRUE), "Fail", "Pass")) %>%
  ungroup() %>%
  mutate(Time_Test_Fast = if_else(Duration >= 313, "Pass", "Fail")) %>%
  mutate(Time_Test_Slow = if_else(Duration <= 1254, "Pass", "Fail")) %>%
  select(Respondent_ID, Understand,
         Duration, Time_Test_Fast, Time_Test_Slow, 
         Not_trading, Time_Trade_Test,  
         Reported_Worse, Consistency) 

rm(TTO_non_traders)

TTO_Inconsistent <- TTO_all_States %>%
  filter(Full_Health == "Better") %>%
  mutate(Inconsistent = "Yes") 

n_distinct(TTO_Inconsistent$Respondent_ID) #9, this people then replied that disease is better than death, 
#meaning that they were always choosing B without consideration of A

To_merge <- TTO_Inconsistent %>%
  select(c("Respondent_ID", "Inconsistent")) %>%
    group_by(Respondent_ID) %>%
    slice(1) %>%
    ungroup()

TTO_Data_Quality <- TTO_Data_Quality %>%
  left_join(To_merge, by = "Respondent_ID") %>%
  mutate(Inconsistent = if_else(is.na(Inconsistent), "No", Inconsistent)) %>%
  relocate(Inconsistent, .after = Consistency) %>%
  mutate(Overall = if_else((Consistency == "Pass" & 
                              Reported_Worse == "Pass" & 
                              Understand == "Pass" &
                              Time_Trade_Test == "Pass" &
                              Time_Test_Fast == "Pass" &
                              Time_Test_Slow == "Pass" &
                              Inconsistent == "No"), "Pass", "Fail"))


view(dfSummary(TTO_Data_Quality))
rm(To_merge)

# proportion of Overall good data quality should be more than 50%
# proportion of non traders of time Should be less than 20%

#Extra calculation: Participants selecting 10 years disease over 10 years healthy



