
# Libraries
library(readr)
library(dplyr)
library(tidyr)
library(readxl)
library(mlogit)
library(stringr)
library(plm)   # Panel data models (Random Effects)
library(summarytools)
library(gmnl)
library(nlme)  # GLS estimation
library(ggplot2)
library(maxLik) # to join likelihoods for a hybrid model n
library(GGally) #for tobit model
library(VGAM) #for tobit model


# Loading Data ------------------------------------------------------------

DCE_all_Variables <- read_csv("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N DCE.csv",
                           show_col_types = FALSE)

DCETTO_all_Variables <- read_csv("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N DCETTO.csv",
                              show_col_types = FALSE)

TTO_all_Variables <- read_csv("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N TTO.csv",
                                 show_col_types = FALSE)

TTO_all_States <- read_csv("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N TTO States.csv",
                              show_col_types = FALSE)

Attributes <- c("Relax", "Embarrassed", "Words", "Taste", "Meals", "Pain")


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


# Preparing DCE TTO Dataset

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

DCETTO_Experimental_Design <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCETTO_Experimental_Design.xlsx")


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



# Preparing TTO Dataset ---------------------------------------------------

#Populating the design

TTO_Model_Data <- TTO_all_States %>%
  filter(!str_detect(State_ID, "TTOB"))
n_distinct(TTO_Model_Data$State_ID) #19, no lost state


TTO_Experimental_Design <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/TTO_Experimental_Design.xlsx")


TTO_Experimental_Design <- TTO_Experimental_Design %>%
  select(-Block) %>%
  reshape2::melt(id.vars = c("State_ID")) %>%
  mutate(Dummy = paste0(variable, "_", value)) %>%
  mutate(Dummy_Value = 1) %>%
  select(-variable, -value) %>%
  pivot_wider(names_from = Dummy, values_from = Dummy_Value, values_fill = list(Dummy_Value = 0)) 

TTO_Model_Data <- TTO_Model_Data %>%
  left_join(TTO_Experimental_Design, by = c("State_ID"))

rm(TTO_Experimental_Design)


# Final Format


TTO_Utilities <- TTO_Model_Data

TTO_Model_Data <- pdata.frame(TTO_Model_Data, index = c("Respondent_ID", "State_ID"))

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

cal_debriefing(TTO_all_Variables, Debriefing)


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

DCETTO_ED_non_traders <- read_excel("C:/Users/carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/DCETTO_Experimental_Design_Wide.xlsx")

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
    DCE_B3_T1 == DCE_B3T1_Consistent ~ "Unknown",
    DCE_B3_T1 != DCE_B3T1_Consistent ~ "Unknown",
    TRUE ~ "Fail")) %>%
  mutate(Block = case_when(
    !is.na(DCE_B1T2_Consistent) ~ "Block1",
    !is.na(DCE_B2T4_Consistent) ~ "Block2",
    !is.na(DCE_B3T1_Consistent) ~ "Block3")) %>%
  mutate(Understand = if_else(Understanding == 10, "Fail", "Pass")) %>%
  rowwise %>% 
  mutate(Total_Time = sum(c_across(ends_with("Time_Page")), na.rm = TRUE),
         Mean_Time = mean(c_across(ends_with("Time_Page")), na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(Overall = if_else((Dominance == "Pass" & 
                              Consistency != "Fail" & 
                              Lex_Preference == "Pass" &
                              Side_Preference == "No"), "Pass", "Fail")) %>%
  mutate(OverallNoConsistency = if_else((Dominance == "Pass" & 
                                           Lex_Preference == "Pass" &
                                           Side_Preference == "No"), "Pass", "Fail")) %>%
  select(Respondent_ID, Understand,
         Duration, Total_Time, Mean_Time, 
         all_of(Trading_Variables),  
         Dominance, Consistency, Block, Overall, OverallNoConsistency) 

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




# TTO 

#Not trading time in TTO would be Healthy_Years = 9.5, Option B --> Trade_Years = 0
#Not_trading variable = amount of states were the participant did not trade time
TTO_non_traders <- TTO_all_States %>%
  group_by(Respondent_ID) %>%
  summarise(Not_trading = sum(Trade_Years == 0, na.rm = TRUE)) %>%
  ungroup()

TTO_Inconsistent <- TTO_all_States %>% 
  group_by(Respondent_ID) %>%
  mutate(Lowest_State = State_ID[which.min(Utility)],
         Lowest_utility = min(Utility),
         Utility_Worst = Utility[State_ID=="Worst"],
         Lowest_Trade = Trade_Years[which.min(Utility)],
         Trade_Worst = Trade_Years[State_ID=="Worst"],
         State_9_Utility = ifelse(any(State_ID == "State_9"), Utility[State_ID=="State_9"], NA),
         State_8_Utility = ifelse(any(State_ID == "State_8"), Utility[State_ID=="State_8"], NA),
         State_17_Utility = ifelse(any(State_ID == "State_17"), Utility[State_ID=="State_17"], NA),
         TTOB1S9Consist_Utility = ifelse(any(State_ID == "TTOB1S9Consist"), Utility[State_ID=="TTOB1S9Consist"], NA),
         TTOB2S8Consist_Utility = ifelse(any(State_ID == "TTOB2S8Consist"), Utility[State_ID=="TTOB2S8Consist"], NA),
         TTOB3S17Consist_Utility = ifelse(any(State_ID == "TTOB3S17Consist"), Utility[State_ID=="TTOB3S17Consist"], NA),
         State_9_Trade = ifelse(any(State_ID == "State_9"), Trade_Years[State_ID=="State_9"], NA),
         State_8_Trade = ifelse(any(State_ID == "State_8"), Trade_Years[State_ID=="State_8"], NA),
         State_17_Trade = ifelse(any(State_ID == "State_17"), Trade_Years[State_ID=="State_17"], NA),
         TTOB1S9Consist_Trade = ifelse(any(State_ID == "TTOB1S9Consist"), Trade_Years[State_ID=="TTOB1S9Consist"], NA),
         TTOB2S8Consist_Trade = ifelse(any(State_ID == "TTOB2S8Consist"), Trade_Years[State_ID=="TTOB2S8Consist"], NA),
         TTOB3S17Consist_Trade = ifelse(any(State_ID == "TTOB3S17Consist"), Trade_Years[State_ID=="TTOB3S17Consist"], NA))%>%
  ungroup() %>%
  mutate(ConsistState_1_Utility = coalesce(State_9_Utility, State_8_Utility, State_17_Utility),
         ConsistState_2_Utility = coalesce(TTOB1S9Consist_Utility, TTOB2S8Consist_Utility, TTOB3S17Consist_Utility),
         ConsistState_1_Trade = coalesce(State_9_Trade, State_8_Trade, State_17_Trade),
         ConsistState_2_Trade = coalesce(TTOB1S9Consist_Trade, TTOB2S8Consist_Trade, TTOB3S17Consist_Trade)) %>%
  mutate(Utility_dif_Worst = Utility_Worst - Lowest_utility,
         Trade_dif_Worst = Trade_Worst - Lowest_Trade,
         Utility_dif_Consist = ConsistState_1_Utility - ConsistState_2_Utility,
         Trade_dif_Consist = ConsistState_1_Trade - ConsistState_2_Trade) %>%
  group_by(Respondent_ID) %>%
  slice(1) %>%
  ungroup()
  

TTO_Data_Quality <- TTO_all_States %>%
  left_join(TTO_all_Variables, by = "Respondent_ID") %>%
  left_join(TTO_non_traders, by = "Respondent_ID") %>%
  left_join(TTO_Inconsistent, by = "Respondent_ID") %>%
  select(c("Respondent_ID", "State_ID.x", "Utility.x","Understanding", "Not_trading", "Duration", 
           "Lowest_State", "Utility_Worst", "Trade_Worst", "Utility_dif_Worst", "Trade_dif_Worst",
           "Utility_dif_Consist", "Trade_dif_Consist")) %>%
  spread(key = State_ID.x, value = Utility.x) %>%
  mutate(Consistency = case_when(
    State_9 == TTOB1S9Consist ~ "Pass",
    State_8 == TTOB2S8Consist ~ "Pass",
    State_17 == TTOB3S17Consist ~ "Pass",
    TRUE ~ "Fail")) %>%
  mutate(Understand = if_else(Understanding == 10, "Fail", "Pass")) %>%
  mutate(Time_Trade_Test = if_else(Not_trading == 8, "Fail", "Pass")) %>%
  rowwise() %>%  
  mutate(Reported_Any_Worse = if_else(any(c_across(starts_with("State_")) <= Worst, na.rm = TRUE), "Fail", "Pass")) %>%
  ungroup() %>%
  mutate(Time_Test_Fast = if_else(Duration >= 360, "Pass", "Fail")) 


rm(TTO_non_traders)

TTO_Dominance <- TTO_all_States %>%
  filter(Full_Health == "Better") %>%
  mutate(Reported_FullHealth_Worse = "Yes") 

n_distinct(TTO_Dominance$Respondent_ID) #68, this people then replied that disease is better than full health, 
#meaning that they were always choosing B without consideration of A

To_merge <- TTO_Dominance %>%
  select(c("Respondent_ID", "Reported_FullHealth_Worse")) %>%
  group_by(Respondent_ID) %>%
  slice(1) %>%
  ungroup()

TTO_Data_Quality <- TTO_Data_Quality %>%
  left_join(To_merge, by = "Respondent_ID") %>%
  mutate(Reported_FullHealth_Worse = if_else(is.na(Reported_FullHealth_Worse), "No", Reported_FullHealth_Worse)) %>%
  relocate(Reported_FullHealth_Worse, .after = Consistency) %>%
  mutate(Overall = if_else((Consistency == "Pass" & 
                              Reported_Any_Worse == "Pass" & 
                              Time_Trade_Test == "Pass" &
                              Reported_FullHealth_Worse == "No"), "Pass", "Fail")) %>%
  mutate(Failed_All = if_else((Consistency == "Fail" & Reported_FullHealth_Worse == "Yes" & Reported_Any_Worse == "Fail"), "Fail", "Pass")) %>%
  select(Respondent_ID, Understand, Duration,  
         Not_trading, Time_Trade_Test,
         Reported_Any_Worse, Lowest_State, Utility_Worst, Trade_Worst, Utility_dif_Worst, Trade_dif_Worst,
         Reported_FullHealth_Worse, 
         Consistency, Utility_dif_Consist, Trade_dif_Consist,       
         Failed_All, Overall) 


view(dfSummary(TTO_Data_Quality))
rm(To_merge)

#mean utility and amount of years willing to trade for worse state
descr(TTO_Data_Quality$Utility_Worst)
descr(TTO_Data_Quality$Trade_Worst)
descr(TTO_Data_Quality$Utility_Worst[TTO_Data_Quality$Overall == "Pass"])
descr(TTO_Data_Quality$Trade_Worst[TTO_Data_Quality$Overall == "Pass"])

#mean utlity difference among those that failed the consistency test = 97
TTO_Data_Quality %>% 
  filter(Consistency == "Fail") %>%
  select(Respondent_ID, Utility_dif_Consist, Trade_dif_Consist) %>%
  mutate(Mean = mean(Utility_dif_Consist),
         SD = sd(Utility_dif_Consist)) #mean 0.05 (SD 0.52)

#people that only failed the consistency test = 13
TTO_Data_Quality %>%
  filter(Reported_Any_Worse == "Pass" & Reported_FullHealth_Worse == "No" & Consistency == "Fail") %>%
  select(Respondent_ID, Utility_dif_Consist, Trade_dif_Consist) %>%
  mutate(Mean = mean(Utility_dif_Consist),
         SD = sd(Utility_dif_Consist)) #mean 0.004 (SD 0.28)

#people that failed the consistency test and any other test = 84
TTO_Data_Quality %>%
  filter((Reported_Any_Worse == "Fail" | Reported_FullHealth_Worse == "Yes") & Consistency == "Fail") %>%
  select(Respondent_ID, Utility_dif_Consist, Trade_dif_Consist) %>%
  mutate(Mean = mean(Utility_dif_Consist),
         SD = sd(Utility_dif_Consist)) #mean 0.06 (SD 0.55)



#mean utility difference among those that failed "Reported worse than worst" = 126
TTO_Data_Quality %>% 
  filter(Reported_Any_Worse == "Fail") %>%
  select(Respondent_ID, Utility_dif_Worst, Trade_dif_Worst) %>%
  mutate(Mean = mean(Utility_dif_Worst),
         SD = sd(Utility_dif_Worst)) #mean 0.34 (SD 0.51)

#people that only failed the Reported worse test = 31
TTO_Data_Quality %>%
  filter(Reported_Any_Worse == "Fail" & Reported_FullHealth_Worse == "No" & Consistency == "Pass") %>%
  select(Respondent_ID, Utility_dif_Worst, Trade_dif_Worst) %>%
  mutate(Mean = mean(Utility_dif_Worst),
         SD = sd(Utility_dif_Worst)) #mean 0.03 (SD 0.05)

#people that failed the Reported worse and any other test = 95
TTO_Data_Quality %>%
  filter(Reported_Any_Worse == "Fail" & (Reported_FullHealth_Worse == "Yes" | Consistency == "Fail")) %>%
  select(Respondent_ID, Utility_dif_Consist, Trade_dif_Consist) %>%
  mutate(Mean = mean(Utility_dif_Consist),
         SD = sd(Utility_dif_Consist)) #mean 0.05 (SD 0.5)

#people that failed the Reported worse and full health test = 59
TTO_Data_Quality %>%
  filter(Reported_Any_Worse == "Fail" & Reported_FullHealth_Worse == "Yes") %>%
  select(Respondent_ID, Utility_dif_Consist, Trade_dif_Consist) %>%
  mutate(Mean = mean(Utility_dif_Consist),
         SD = sd(Utility_dif_Consist)) #mean 0.1 (SD 0.54)



#People that failed everything = 43
TTO_Data_Quality %>%
  filter(Reported_Any_Worse == "Fail" & Reported_FullHealth_Worse == "Yes" & Consistency == "Fail") %>%
  select(Respondent_ID, Utility_dif_Consist, Utility_dif_Worst) %>%
  mutate(Mean_consistency = mean(Utility_dif_Consist),
         sd_consistency= sd(Utility_dif_Consist),
         Mean_dominance = mean(Utility_dif_Worst),
         sd_dominance = sd(Utility_dif_Worst))


##Other analyses: average valuation per state

TTO_all_States <- TTO_all_States %>%
  left_join(TTO_Data_Quality %>% select(Respondent_ID, Overall, Failed_All), by = "Respondent_ID")

TTO_all_States <- TTO_all_States %>%
  group_by(State_ID) %>%
  mutate(Average_Utility = round(mean(Utility),3),
         SD_Utility = round(sd(Utility),3)) %>%
  mutate(Average_Utility_OverallPass = round((mean(Utility[Overall == "Pass"], na.rm = TRUE)), 3),
         SD_Utility_OverallPass = round((sd(Utility[Overall == "Pass"], na.rm = TRUE)), 3)) %>%
  mutate(Average_Utility_FailedAll = round((mean(Utility[Failed_All == "Pass"], na.rm = TRUE)), 3),
         SD_Utility_FailedAll = round((sd(Utility[Failed_All == "Pass"], na.rm = TRUE)), 3)) %>%
  ungroup()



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

DCETTO_4 <- gmnl(Choice ~ Time +
                   Time.Relax_2 + Time.Relax_3 +
                   Time.Embarrassed_2 + Time.Embarrassed_3 +
                   Time.Words_2 + Time.Words_3 +
                   Time.Taste_2 + Time.Taste_3 +
                   Time.Meals_2 + Time.Meals_3 +
                   Time.Pain_2 + Time.Pain_3 | 0,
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




# TTO ---------------------------------------------------------------------

TTO_Data_Quality$Respondent_ID <- as.factor(TTO_Data_Quality$Respondent_ID)
TTO_Utilities$Respondent_ID <- as.factor(TTO_Utilities$Respondent_ID)

# 1-way error components random effects model via generalized least squares

TTO_RE <- gls(Utility ~ Relax_2 + Relax_3 +
                Embarrassed_2 + Embarrassed_3 +
                Words_2 + Words_3 +
                Taste_2 + Taste_3 +
                Meals_2 + Meals_3 +
                Pain_2 + Pain_3, 
              data = TTO_Model_Data,
              correlation = corCompSymm(form = ~ 1 | Respondent_ID),  
              method = "REML")  

summary(TTO_RE)

TTO_FE <- gls(Utility ~ Relax_2 + Relax_3 +
                Embarrassed_2 + Embarrassed_3 +
                Words_2 + Words_3 +
                Taste_2 + Taste_3 +
                Meals_2 + Meals_3 +
                Pain_2 + Pain_3, 
              data = TTO_Model_Data,
              correlation = corCompSymm(),  
              method = "REML")  

summary(TTO_FE) # pain positive, and relax often positive, disordered results, not useful


# Model assessment TTO
# 1. Inconsistent coefficients (Increase severity does not decrease utility)
# 2. If inconsistent coefficients then merge the 2 states
# 3. Sign and magnitude of the coefficients (5% significance level)
# 4. Robustness: Model without low quality data (Non traders, consisty fail, dominance fail, debrifing "very difficult to understand", completed the survey to fast)


TTO_Robustness <- TTO_Utilities %>%
  left_join(TTO_Data_Quality, by = "Respondent_ID") %>%
  filter(Overall == "Pass")

TTO_Robustness <- pdata.frame(TTO_Robustness, index = c("Respondent_ID", "State_ID"))


TTO_Robustness <- gls(Utility ~ 
                        Relax_2 + Relax_3 +
                        Embarrassed_2 + Embarrassed_3 +
                        Words_2 + Words_3 +
                        Taste_2 + Taste_3 +
                        Meals_2 + Meals_3 +
                        Pain_2 + Pain_3, 
                      data = TTO_Robustness,
                      correlation = corCompSymm(form = ~ 1 | Respondent_ID),  
                      method = "REML")  

summary(TTO_Robustness)

# random effect tobit regression with censoring at 0

Tobit <- vglm(formula = Utility ~ 
                Relax_2 + Relax_3 + 
                Embarrassed_2 + Embarrassed_3 + 
                Words_2 + Words_3 + 
                Taste_2 + Taste_3 + 
                Meals_2 + Meals_3 + 
                Pain_2 + Pain_3, 
              family = VGAM::tobit(Lower = 0),
              data = TTO_Model_Data)
summary(Tobit)


Tobit <- censReg(Utility ~ 
                 Relax_2 + Relax_3 +
                 Embarrassed_2 + Embarrassed_3 +
                 Words_2 + Words_3 +
                 Taste_2 + Taste_3 +
                 Meals_2 + Meals_3 +
                 Pain_2 + Pain_3, 
                 method = "BBHH",
                 left=0,
               data = TTO_Robustness)

TTO_Model_Data <- TTO_Model_Data %>%
   mutate(across(
     all_of(c("Relax_2", "Relax_3", "Embarrassed_2", "Embarrassed_3",
              "Words_2", "Words_3", "Taste_2", "Taste_3",
              "Meals_2", "Meals_3", "Pain_2", "Pain_3")),
     as.numeric))
Tobit <- censReg(Utility ~ 
                  Relax_2 + Relax_3 +
                  Embarrassed_2 + Embarrassed_3 +
                  Words_2 + Words_3 +
                  Taste_2 + Taste_3 +
                  Meals_2 + Meals_3 +
                  Pain_2 + Pain_3, 
                  method = "BBHH",
                  left=0,
                data = TTO_Model_Data)

# Mapping DCE onto TTO values --------------------------------------------


# To predicting TTO utility values for the health states not included in the TTO subset 
# mean TTO value for health states = mean DCE value for health states plus error
# I think I cannot get Specific utility values with this method


Mapping_Model <- TTO_Utilities_1 %>%
  mutate(Mean_Relax = (case_when(
    Relax == 1 ~ 0,
    Relax == 2 ~  exp(coef(DCE_2)["Relax_2"]),
    Relax == 3 ~  exp(coef(DCE_2)["Relax_3"])))) %>%
  mutate(Mean_Embarrassed = (case_when(
    Embarrassed == 1 ~ 0,
    Embarrassed == 2 ~  exp(coef(DCE_2)["Embarrassed_2"]),
    Embarrassed == 3 ~  exp(coef(DCE_2)["Embarrassed_3"])))) %>%
  mutate(Mean_Words = (case_when(
    Words == 1 ~ 0,
    Words == 2 ~  exp(coef(DCE_2)["Words_2"]),
    Words == 3 ~  exp(coef(DCE_2)["Words_3"]))))  %>%
  mutate(Mean_Taste = (case_when(
    Taste == 1 ~ 0,
    Taste == 2 ~  exp(coef(DCE_2)["Taste_2"]),
    Taste == 3 ~  exp(coef(DCE_2)["Taste_3"])))) %>%
  mutate(Mean_Meals = (case_when(
    Meals == 1 ~ 0,
    Meals == 2 ~  exp(coef(DCE_2)["Meals_2"]),
    Meals == 3 ~  exp(coef(DCE_2)["Meals_3"])))) %>%
  mutate(Mean_Pain = (case_when(
    Pain == 1 ~ 0,
    Pain == 2 ~  exp(coef(DCE_2)["Pain_2"]),
    Pain == 3 ~  exp(coef(DCE_2)["Pain_3"])))) %>%
  mutate(Observation_ID = 1:nrow(TTO_Utilities_1))   




TTO_Mapping <- lme(Utility ~ Mean_Relax + Mean_Embarrassed + Mean_Words + Mean_Taste + Mean_Meals + Mean_Pain, 
                   random = (~ 1 | Respondent_ID),
                   data = Mapping_Model,
                   na.action = na.omit,
                   method = "ML") # random intercept

summary(TTO_Mapping)



# Model assessment
# 1. Inconsistent coefficients (Increase severity does not decrease utility)
# 2. If inconsistent coefficients then merge the 2 states
# 3. Sign and magnitude of the coefficients (5% significance level)
# 4. Robustness: Model without low quality data (Non traders, consisty fail, dominance fail, debrifing "very difficult to understand", completed the survey to fast)



# Checking model assumptions

#Checking assumption 1: linearity 
plot(resid(TTO_Mapping), Mapping_Model$Utility) # it looks linear 

#Checking assumption 3: Homogeneity of variance 
plot(TTO_Mapping) # looks ok

#Checking assumption 3: normal distribution of the residuals of the model 
qqnorm(TTO_Mapping, ~ resid(., type = "p") | 1, abline = c(0, 1)) # Fairly going trough the line
hist(resid(TTO_Mapping)) # Does not look normal 



# Accuracy: Differences between observed and predicted TTO values

# Intraclass Correlation Coefficient
performance::icc(TTO_Mapping) # low proportion of the variance explained by the clustering (because this is random data)

# Mean absolute difference
Mapping_Model$Predicted <-  predict(TTO_Mapping)

Mapping_Model <- Mapping_Model %>%
  mutate_at(vars(all_of(Attributes)), as.numeric) %>%
  mutate(Predicted2 = fixef(TTO_Mapping)[1] + 
           (fixef(TTO_Mapping)["Mean_Relax"]*Relax) +
           (fixef(TTO_Mapping)["Mean_Embarrassed"]*Embarrassed) +
           (fixef(TTO_Mapping)["Mean_Words"]*Words) +
           (fixef(TTO_Mapping)["Mean_Taste"]*Taste) +
           (fixef(TTO_Mapping)["Mean_Meals"]*Meals) +
           (fixef(TTO_Mapping)["Mean_Pain"]*Pain))


mean(abs(Mapping_Model$Utility - Mapping_Model$Predicted)) #0.427 seems high
mean(abs(Mapping_Model$Utility - Mapping_Model$Predicted2)) #0.442 seems high

# Root mean square difference
sqrt(mean((Mapping_Model$Utility - Mapping_Model$Predicted)^2)) #0.497 seems high
sqrt(mean((Mapping_Model$Utility - Mapping_Model$Predicted2)^2)) #0.509 seems high

#plot differences between observed and predicted
ggplot(Mapping_Model, aes(x = Utility, y = Predicted)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1) +
  labs(title = "Observed vs. Predicted",
       x = "Observed Utility",
       y = "Predicted Utility") +
  theme_minimal() # Definitely a really bad model

ggplot(Mapping_Model, aes(x = Utility, y = Predicted2)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1) +
  labs(title = "Observed vs. Predicted",
       x = "Observed Utility",
       y = "Predicted Utility") +
  theme_minimal() # Definitely a really bad model


# Model assessment Mapping TTO
# 1. Inconsistent coefficients (Increase severity does not decrease utility)
# 2. If inconsistent coefficients then merge the 2 states
# 3. Sign and magnitude of the coefficients (5% significance level)
# 4. Robustness: Model without low quality data (Non traders, consisty fail, dominance fail, debrifing "very difficult to understand", completed the survey to fast)


Mapping_Model_Robustness <- TTO_Utilities_1 %>%
  mutate(Mean_Relax = (case_when(
    Relax == 1 ~ 0,
    Relax == 2 ~  exp(coef(DCE_Robustness_2)["Relax_2"]),
    Relax == 3 ~  exp(coef(DCE_Robustness_2)["Relax_3"])))) %>%
  mutate(Mean_Embarrassed = (case_when(
    Embarrassed == 1 ~ 0,
    Embarrassed == 2 ~  exp(coef(DCE_Robustness_2)["Embarrassed_2"]),
    Embarrassed == 3 ~  exp(coef(DCE_Robustness_2)["Embarrassed_3"])))) %>%
  mutate(Mean_Words = (case_when(
    Words == 1 ~ 0,
    Words == 2 ~  exp(coef(DCE_Robustness_2)["Words_2"]),
    Words == 3 ~  exp(coef(DCE_Robustness_2)["Words_3"]))))  %>%
  mutate(Mean_Taste = (case_when(
    Taste == 1 ~ 0,
    Taste == 2 ~  exp(coef(DCE_Robustness_2)["Taste_2"]),
    Taste == 3 ~  exp(coef(DCE_Robustness_2)["Taste_3"])))) %>%
  mutate(Mean_Meals = (case_when(
    Meals == 1 ~ 0,
    Meals == 2 ~  exp(coef(DCE_Robustness_2)["Meals_2"]),
    Meals == 3 ~  exp(coef(DCE_Robustness_2)["Meals_3"])))) %>%
  mutate(Mean_Pain = (case_when(
    Pain == 1 ~ 0,
    Pain == 2 ~  exp(coef(DCE_Robustness_2)["Pain_2"]),
    Pain == 3 ~  exp(coef(DCE_Robustness_2)["Pain_3"])))) %>%
  mutate(Observation_ID = 1:nrow(TTO_Utilities_1))   



Mapping_Model_Robustness <- Mapping_Model_Robustness %>%
  left_join(TTO_Data_Quality, by = "Respondent_ID") %>%
  filter(Overall == "Pass")

TTO_Mapping_Robustness <- lme(Utility ~ Mean_Relax + Mean_Embarrassed + Mean_Words + Mean_Taste + Mean_Meals + Mean_Pain, 
                              random = (~ 1 | Respondent_ID),
                              data = Mapping_Model_Robustness,
                              na.action = na.omit,
                              method = "ML") # random intercept

summary(TTO_Mapping_Robustness)

Mapping_Model_Robustness$Predicted <-  predict(TTO_Mapping_Robustness)

ggplot(Mapping_Model_Robustness, aes(x = Utility, y = Predicted)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1) +
  labs(title = "Observed vs. Predicted",
       x = "Observed Utility",
       y = "Predicted Utility") +
  theme_minimal() # Definitely a really bad model


















# Hybrid DCE and TTO model ------------------------------------------------



# Combining likelihoods (I have **ABSOLUTLY NO IDEA** if this is right)
# It does not run and I don`t know why `


#log-likelihoods
logLik_TTO <- logLik(TTO_RE)
logLik_DCE <- logLik(DCE_2)

#Combined log-likelihood
logLik_combined <- logLik_TTO + logLik_DCE



#joint log-likelihood function
logLik_function <- function(params) {
  beta <- params[1:12]  # Coefficients 
  sigma <- params[13]   # Standard deviation TTO
  
  # Predict utility for TTO model
  predicted_TTO <- as.matrix(TTO_Model_Data[, c("Relax_2", "Relax_3", 
                                                  "Embarrassed_2", "Embarrassed_3", 
                                                  "Words_2", "Words_3", 
                                                  "Taste_2", "Taste_3", 
                                                  "Meals_2", "Meals_3", 
                                                  "Pain_2", "Pain_3")]) %*% beta
  
  # Compute log-likelihood for TTO (Normal distribution)
  logLik_TTO <- sum(dnorm(TTO_Model_Data$Utility, mean = predicted_TTO, sd = sigma, log = TRUE))
  
  # Compute utilities for DCE model
  utilities <- as.matrix(DCE_Utilities[, c("Relax_2", "Relax_3", 
                                           "Embarrassed_2", "Embarrassed_3", 
                                           "Words_2", "Words_3", 
                                           "Taste_2", "Taste_3", 
                                           "Meals_2", "Meals_3", 
                                           "Pain_2", "Pain_3")]) %*% beta
  
  # Compute probabilities using softmax (Multinomial logit)
  exp_utilities <- exp(utilities)
  probs <- exp_utilities / rowSums(exp_utilities)
  
  # Compute log-likelihood for DCE (Multinomial logit)
  logLik_DCE <- sum(log(probs[cbind(1:nrow(DCE_Utilities), DCE_Utilities$Choice)]))
  
  # Return total log-likelihood (maximize)
  return(logLik_TTO + logLik_DCE)
}

# Initial parameter values (12 betas + sigma)
start_values <- rep(0, 13)

# Fit the joint model
Hybrid_model <- maxLik(logLik_TTO + logLik_DCE, start = start_values)

# View results
summary(Hybrid_model)











