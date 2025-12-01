
library(readr)
library(readxl)
library(dplyr)
library(stringr)
library(summarytools)
library(tidyr)
library(ggplot2)

# Loading Data ------------------------------------------------------------

DCE_all_Variables <- read_csv("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N DCE.csv",
                              show_col_types = FALSE)

DCETTO_all_Variables <- read_csv("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N DCETTO.csv",
                                 show_col_types = FALSE)

TTO_all_Variables <- read_csv("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N TTO.csv",
                              show_col_types = FALSE)

TTO_all_States <- read_csv("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/4 Chapter DCE/7 Data Analysis/3 450N Pause/450N TTO States.csv",
                           show_col_types = FALSE)

Attributes <- c("Relax", "Embarrassed", "Words", "Taste", "Meals", "Pain")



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
freq(DCETTO_all_Variables$Time_Trading) #8_years not used

graph_DCETTO <- DCETTO_all_Variables %>%
  group_by(Time_Trading) %>%
  summarise(frequency= n()) %>%
  ungroup() %>%
  rbind(data.frame(Time_Trading = "8_Years", frequency = 0))%>%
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

ggplot(data = graph_DCETTO, aes(x = Time_Trading, y = frequency)) + 
  geom_col(fill = "grey")  + 
  theme_classic() +
  ylab("Frequency") +
  xlab("Years Willling to Trade") +
  scale_y_continuous(limits = c(0,75), breaks = seq(0, 75, by = 25)) +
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
  geom_text(aes(label = paste0(frequency,"\n","(",(round(frequency/sum(frequency)*100,2)),"%)"),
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



##Checking Quotas and descriptive analyses TTO arm

freq(TTO_all_Variables$Age_Group)
freq(TTO_all_Variables$Gender)
freq(TTO_all_Variables$Residency)
freq(TTO_all_Variables$Ethnicity)
freq(TTO_all_Variables$Education)
freq(TTO_all_Variables$Income)
freq(TTO_all_Variables$Device)
freq(TTO_all_Variables$Consultation_Reasons)
freq(TTO_all_Variables$Registered)
freq(TTO_all_Variables$Oral_Care_Option)
descr(TTO_all_Variables$Selfrating_Health_5)
freq(TTO_all_Variables$Teeth_Currently)
freq(TTO_all_Variables$Unresolved_Issues_1)

freq(TTO_all_Variables$Time_Tolerate)
freq(TTO_all_Variables$Time_Trading) #6_years and 7_Years not used

graph_TTO <- TTO_all_Variables %>%
  group_by(Time_Trading) %>%
  summarise(frequency= n()) %>%
  ungroup() %>%
  rbind(data.frame(Time_Trading = c("6_Years","7_Years"), frequency = 0))%>%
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


ggplot(data = graph_TTO, aes(x = Time_Trading, y = frequency)) + 
  geom_col(fill = "grey")  + 
  theme_classic() +
  ylab("Frequency") +
  xlab("Years Willling to Trade") +
  scale_y_continuous(limits = c(0,75), breaks = seq(0, 75, by = 25)) +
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
  geom_text(aes(label = paste0(frequency,"\n","(",(round(frequency/sum(frequency)*100,2)),"%)"),
                vjust = -0.5), size = 3.5)

TTO_OHIP <- TTO_all_Variables %>%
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

view(dfSummary(TTO_OHIP))
descr(TTO_OHIP$Total_14)



##Checking quotas and descriptive analyses complete survey

OHIP_valuation <- bind_rows(
  select(DCE_all_Variables, c(Age_Group, Gender, Residency, Duration, Ethnicity, Education, Income, Device, Consultation_Reasons, Registered, Oral_Care_Option, Selfrating_Health_5, Teeth_Currently, Unresolved_Issues_1)),
  select(DCETTO_all_Variables,c(Age_Group, Gender, Residency, Duration, Ethnicity, Education, Income, Device, Consultation_Reasons, Registered, Oral_Care_Option, Selfrating_Health_5, Teeth_Currently, Unresolved_Issues_1, Time_Tolerate)),
  select(TTO_all_Variables, c(Age_Group, Gender, Residency, Duration, Ethnicity, Education, Income, Device, Consultation_Reasons, Registered, Oral_Care_Option, Selfrating_Health_5, Teeth_Currently, Unresolved_Issues_1, Time_Tolerate))) #455 OK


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

OHIP_All <- bind_rows(DCE_OHIP, DCETTO_OHIP, TTO_OHIP)

view(dfSummary(OHIP_All))
descr(OHIP_All$Total_14)



## Checking time tolerate and time trading for complete survey

graph_all <- graph_DCETTO %>%
  left_join(graph_TTO, by = "Time_Trading") %>%
  rowwise() %>%
  mutate(Total = sum(c_across(starts_with("frequency")))) %>%
  ungroup()

ggplot(data = graph_all, aes(x = Time_Trading, y = Total)) + 
  geom_col(fill = "grey")  + 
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
  geom_text(aes(label = paste0(Total,"\n","(",(round(Total/sum(Total)*100,2)),"%)"),
                vjust = -0.5), size = 3.5)
desc(graph_all$Total)


freq(OHIP_valuation$Time_Tolerate)



