#packages used
library(readr)
library(tidyverse)
library(psych) #EFA
library(lavaan) #CFA
library(summarytools)
library(reshape) #long format for graph

OHIP_Items <- c("TroublePronouncing", 
                "SenseOfTaste", 
                "AchingInYourMouth", 
                "UncomfortableToEat", 
                "BeenSelfConscious", 
                "YouFeltTense", 
                "DietBeenUnsatisfactory", 
                "InterruptMeals", 
                "DifficultToRelax", 
                "ABitEmbarrassed", 
                "ABitIrritable", 
                "YourUsualJobs", 
                "LifeInGeneral", 
                "UnableToFunction")


#Datasets

#OHIP observations and demographic variables for complete sample
#Classical psychometrics sample
OHIP_INTERVAL <- read_csv("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/OHIP_INTERVAL.csv", 
                      col_types = cols(...1 = col_skip()))

n_distinct(OHIP_INTERVAL$StudyNo) #2286 participants


#Subsample of people who fully completed OHIP survey
#Factor analyses sample
Factor_Analyses_INTERVAL <- OHIP_INTERVAL %>%
  filter(Missing_OHIP == 0) 

n_distinct(Factor_Analyses_INTERVAL$StudyNo) #2271 participants

Factor_Analyses_INTERVAL <- Factor_Analyses_INTERVAL %>%
  select(all_of(OHIP_Items))#8818-241=8577 complete OHIP-14 answers


#subsample of patients with clinical examination who fully completed OHIP questionnaire
#Elegible for Rasch analyses sample
Clinical_INTERVAL <- read_csv("C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/Clinical_INTERVAL.csv", 
                          col_types = cols(...1 = col_skip()))

n_distinct(Clinical_INTERVAL$StudyNo) #1520 participants



# Stage 1: Factor Analyses ----------------------------------------------------



### Exploratory Factor Analysis ###

#checking suitability of factor analysis: assessing the factorability of the data
KMO(Factor_Analyses_INTERVAL) #Kaiser test for factor adequacy indicates that the data is suitable for factor analyses
cortest.bartlett(Factor_Analyses_INTERVAL) #sphericity test highly significant, the variables are correlated to each other.

#deciding the amount of factors: identifying the latent structure of the data
scree_plot_INTERVAL <- eigen(cor(Factor_Analyses_INTERVAL))
scree_plot_INTERVAL$values #kaiser's rule indicate a solution of 3 factors
scree(Factor_Analyses_INTERVAL, pc=FALSE) # elbow indicates a solution of 2 factors
fa.parallel(Factor_Analyses_INTERVAL, fa="fa") # the simulated line crossing points indicates a 5 factor solution
rm(scree_plot_INTERVAL)

#5 factors
INTERVAL_EFA_5 <- fa(Factor_Analyses_INTERVAL,
                     nfactors = 5,
                     cor="poly",
                     fm="pa",
                     max.iter = 100,
                     rotate = "promax") 
INTERVAL_EFA_5 #the correlation matrix show high correlations, so there is no justification to move to oblique rotation
fa.diagram(INTERVAL_EFA_5) 
rm(INTERVAL_EFA_5)

#Proportion Var 0.27 0.19 0.09 0.17 0.08 --> variance explained by each factor
#Cumulative Var 0.80 --> total variance explained by the model
#For ease of comparison across datasets, factor 3 is reported as 4 and factor 4 as 3


#4 factors
INTERVAL_EFA_4 <- fa(Factor_Analyses_INTERVAL,
                 nfactors = 4,
                 cor="poly",
                 fm="pa",
                 max.iter = 100,
                 rotate = "promax") 
INTERVAL_EFA_4 #the correlation matrix show high correlations, so there is no justification to move to oblique rotation
fa.diagram(INTERVAL_EFA_4) 
rm(INTERVAL_EFA_4)

#Proportion Var 0.31 0.19 0.10 0.17 --> variance explained by each factor
#Cumulative Var 0.76 --> total variance explained by the model

#3 factors
INTERVAL_EFA_3 <- fa(Factor_Analyses_INTERVAL,
                     nfactors = 3,
                     cor="poly",
                     fm="pa",
                     max.iter = 100,
                     rotate = "promax") 
INTERVAL_EFA_3 #the correlation matrix show high correlations, so there is no justification to move to oblique rotation
fa.diagram(INTERVAL_EFA_3) 
rm(INTERVAL_EFA_3)

#Proportion Var 0.30 0.19 0.25 --> variance explained by each factor
#Cumulative Var 0.73 --> total variance explained by the model


#2 factors
INTERVAL_EFA_2 <- fa(Factor_Analyses_INTERVAL,
                     nfactors = 2,
                     cor="poly",
                     fm="pa",
                     max.iter = 100,
                     rotate = "promax") 
INTERVAL_EFA_2 #the correlation matrix show high correlations, so there is no justification to move to oblique rotation
fa.diagram(INTERVAL_EFA_2) 
rm(INTERVAL_EFA_2)

#Proportion Var 0.49 0.21 --> variance explained by each factor
#Cumulative Var 0.70 --> total variance explained by the model





### Confirmatory Factor Analysis 4 factors structure ###


CFA_model_4factors <- 
  "F1 =~ YourUsualJobs + UnableToFunction + ABitIrritable + LifeInGeneral + DifficultToRelax
  F2 =~ BeenSelfConscious + ABitEmbarrassed + YouFeltTense
  F3 =~ TroublePronouncing + SenseOfTaste + DietBeenUnsatisfactory
  F4 =~ UncomfortableToEat + AchingInYourMouth + InterruptMeals
  QoL =~ F1 + F2 + F3 + F4"

#rotation not specified as default is oblique (allows correlation between factors/latent variables)
CFA_INTERVAL_4factors <- cfa(CFA_model_4factors, 
                data = Factor_Analyses_INTERVAL) 
summary(CFA_INTERVAL_4factors,
        standardized = T,
        fit.measures = T)


rm(CFA_model_4factors, CFA_INTERVAL_4factors)



### Confirmatory Factor Analysis 5 factors structure###


CFA_model_5factors <- 
  "F1 =~ YourUsualJobs + UnableToFunction + ABitIrritable + LifeInGeneral + DifficultToRelax
  F2 =~ BeenSelfConscious + ABitEmbarrassed + YouFeltTense
  F3 =~ TroublePronouncing + SenseOfTaste 
  F4 =~ UncomfortableToEat + InterruptMeals + DietBeenUnsatisfactory
  F5 =~  AchingInYourMouth 
  QoL =~ F1 + F2 + F3 + F4 + F5"

#rotation not specified as default is oblique (allows correlation between factors/latent variables)
CFA_INTERVAL_5factors <- cfa(CFA_model_5factors, 
                         data = Factor_Analyses_INTERVAL) 
summary(CFA_INTERVAL_5factors,
        standardized = T,
        fit.measures = T)


rm(CFA_model_5factors, CFA_INTERVAL_5factors)


# Stage 2: Description Full Sample ----------------------------------------


freq(OHIP_INTERVAL$Total_OHIP)
#Individuals with minimum score (=14): 2723 (30.88%)
#Individuals with maximum score (=70): 3 (0.03%)


#Distribution of responses (Graph)

cal_graph <- function(dataset) {
  
  Data_list <- lapply(OHIP_Items, function(ITEM) {
    Item <- summary(as.factor(dataset[[ITEM]]))
    Data_frame <- data.frame(
      "Item" = ITEM,
      "1" = ifelse("1" %in% names(Item), Item[["1"]], 0),
      "2" = ifelse("2" %in% names(Item), Item[["2"]], 0),
      "3" = ifelse("3" %in% names(Item), Item[["3"]], 0),
      "4" = ifelse("4" %in% names(Item), Item[["4"]], 0),
      "5" = ifelse("5" %in% names(Item), Item[["5"]], 0),
      "NAS" = sum(is.na(dataset[[ITEM]])))
    return(Data_frame)
  })
  Data_graph <- do.call(rbind, Data_list)
  Data_graph <- reshape2::melt(Data_graph, id.vars = "Item")
  colnames(Data_graph) <- c("Item", "Category", "Frequency")
  Data_graph$Category <- factor(Data_graph$Category,levels = c("NAS", "X5", "X4", "X3", "X2", "X1"))
  Data_graph$Item <- factor(Data_graph$Item,levels = c("UnableToFunction", "LifeInGeneral",  "YourUsualJobs",
                                                       "ABitIrritable", "ABitEmbarrassed", "DifficultToRelax",
                                                       "InterruptMeals", "DietBeenUnsatisfactory","YouFeltTense",
                                                       "BeenSelfConscious", "UncomfortableToEat", "AchingInYourMouth",
                                                       "SenseOfTaste", "TroublePronouncing"))
  return(Data_graph)
}

INTERVAL_Graph_1 <- cal_graph(OHIP_INTERVAL)

ggplot(data = INTERVAL_Graph_1, aes(x = Item, y = Frequency, fill = Category)) + 
  geom_bar(stat='identity')  + 
  theme_classic() + 
  coord_flip() + 
  scale_fill_manual(labels = c("NAs", "Very Often", "Fairly Often", "Occasionally", "Hardly Ever", "Never"), 
                    values=c("#999999", "#D55E00", "#E69F00", "#CC79A7", "#009E73", "#56B4E9")) + 
  theme(legend.position="top") +  
  guides(fill = guide_legend(reverse=TRUE, nrow=1)) + 
  scale_x_discrete(labels = c("14 - Unable to function",
                              "13 - Life less satisfying",
                              "12 - Difficulty doing jobs",
                              "11 - Being irritable",
                              "10 - Being embarrassed",
                              "9 - Difficult to relax",
                              "8 - Interrupting meals",
                              "7 - Unsatisfactory diet",
                              "6 - Feeling tense",
                              "5 - Being self-conscious",
                              "4 - Uncomfortable to eat",
                              "3 - Aching pain",
                              "2 - Worsening sense of taste",
                              "1 - Trouble pronouncing words")) 

rm(INTERVAL_Graph_1)


#Distribution of Responses (Table)

cal_frequency_table <- function(dataset) {
  Data_list <- lapply(OHIP_Items, function(ITEM) {
    Item <- summary(as.factor(dataset[[ITEM]]))
    NAS <- sum(is.na(dataset[[ITEM]]))
    
    Never <- ifelse("1" %in% names(Item), Item[["1"]], 0)
    Hardly_Ever <- ifelse("2" %in% names(Item), Item[["2"]], 0)
    Occasionally <- ifelse("3" %in% names(Item), Item[["3"]], 0)
    Fairly_Often <- ifelse("4" %in% names(Item), Item[["4"]], 0)
    Very_Often <- ifelse("5" %in% names(Item), Item[["5"]], 0)
    
    Data_frame <- data.frame(
      "Item" = ITEM,
      "Never" = paste(Never, " (", round((Never/11380)*100, 2), "%)", sep = ""),
      "Hardly Ever" = paste(Hardly_Ever, " (", round((Hardly_Ever/11380)*100, 2), "%)", sep = ""),
      "Occasionally" = paste(Occasionally, " (", round((Occasionally/11380)*100, 2), "%)", sep = ""),
      "Fairly Often" = paste(Fairly_Often, " (", round((Fairly_Often/11380)*100, 2), "%)", sep = ""),
      "Very Often" = paste(Very_Often, " (", round((Very_Often/11380)*100, 2), "%)", sep = ""),
      "NAs" = paste(NAS, " (", round((NAS/11380)*100, 2), "%)", sep = ""))
    
    return(Data_frame)
  }) 
  
  Data_table <- do.call(rbind, Data_list)
  return(Data_table)
}


cal_frequency_table(OHIP_INTERVAL)



# Stage 2: Description Clinical Examined Sample ---------------------------------------------------------------------


freq(Clinical_INTERVAL$Total_OHIP)
#Individuals with minimum score (=14): 516 (32.72%)
#Individuals with maximum score (=70): 1 (0.06%)


#Distribution of responses (Graph)

INTERVAL_Graph_2 <- cal_graph(Clinical_INTERVAL)
#All NAs = 0, so NAs data deleted
INTERVAL_Graph_2 <- INTERVAL_Graph_2 %>%
  filter(Category != "NAS")

ggplot(data = INTERVAL_Graph_2, aes(x = Item, y = Frequency, fill = Category)) + 
  geom_bar(stat='identity')  + 
  theme_classic() + 
  coord_flip() + 
  scale_fill_manual(labels = c("Very Often", "Fairly Often", "Occasionally", "Hardly Ever", "Never"), 
                    values=c("#D55E00", "#E69F00", "#CC79A7", "#009E73", "#56B4E9")) + 
  theme(legend.position="top") +  
  guides(fill = guide_legend(reverse=TRUE, nrow=1)) + 
  scale_x_discrete(labels = c("14 - Unable to function",
                              "13 - Life less satisfying",
                              "12 - Difficulty doing jobs",
                              "11 - Being irritable",
                              "10 - Being embarrassed",
                              "9 - Difficult to relax",
                              "8 - Interrupting meals",
                              "7 - Unsatisfactory diet",
                              "6 - Feeling tense",
                              "5 - Being self-conscious",
                              "4 - Uncomfortable to eat",
                              "3 - Aching pain",
                              "2 - Worsening sense of taste",
                              "1 - Trouble pronouncing words")) 

rm(INTERVAL_Graph_2)


#Distribution of Responses (Table)

cal_frequency_table(Clinical_INTERVAL)


# Stage 2: Psychometrics Rasch EFA Sample ---------------------------------------------------------------------


#EFA Dimensions 
Factor_1_EFA <- c("YourUsualJobs",
                  "UnableToFunction",
                  "ABitIrritable",
                  "LifeInGeneral",
                  "DifficultToRelax")
Factor_2_EFA <- c("BeenSelfConscious",
                  "ABitEmbarrassed",
                  "YouFeltTense")
Factor_3_EFA <- c("TroublePronouncing",
                  "SenseOfTaste")
Factor_4_EFA <- c("UncomfortableToEat",
                  "InterruptMeals",
                  "DietBeenUnsatisfactory")
Factor_5_EFA <- c("AchingInYourMouth")

#Identifying clinically examined without extreme observations in any dimension
RA_EFA_INTERVAL <- Clinical_INTERVAL %>%
  mutate(Total_OHIP_1 = rowSums(across(all_of(Factor_1_EFA))),
         Total_OHIP_2 = rowSums(across(all_of(Factor_2_EFA))),
         Total_OHIP_3 = rowSums(across(all_of(Factor_3_EFA))),
         Total_OHIP_4 = rowSums(across(all_of(Factor_4_EFA))),
         Total_OHIP_5 = rowSums(across(all_of(Factor_5_EFA))))

#Not considering factor 5 because it wont go to rasch analyses
RA_EFA_INTERVAL <- RA_EFA_INTERVAL %>% mutate(Extreme = case_when(
  Total_OHIP_1==5 ~ "min",
  Total_OHIP_1==25 ~ "max",
  Total_OHIP_2==3 ~ "min",
  Total_OHIP_2==15 ~ "max",
  Total_OHIP_3==2 ~ "min",
  Total_OHIP_3==10 ~ "max",
  Total_OHIP_4==3 ~ "min",
  Total_OHIP_4==15 ~ "max",
  .default = "No"))


# Distribution of extreme observations per factor (function)

cal_extreme_table <- function(conditions, dataset) {
  sapply(conditions, function(condition) {
    count <- sum(eval(parse(text = condition)), na.rm = TRUE)
    percent <- round(count / nrow(dataset) * 100, 2)
    paste(count, " (", percent, "%)", sep = "")
  })
}
# Conditions to be considered extreme observation 
factors <- c("1", "2", "3", "4", "5","Total")
min_conditions <- c("RA_EFA_INTERVAL$Total_OHIP_1 == 5",
                    "RA_EFA_INTERVAL$Total_OHIP_2 == 3",
                    "RA_EFA_INTERVAL$Total_OHIP_3 == 2",
                    "RA_EFA_INTERVAL$Total_OHIP_4 == 3",
                    "RA_EFA_INTERVAL$Total_OHIP_5 == 1",
                    "RA_EFA_INTERVAL$Extreme == 'min'")
max_conditions <- c("RA_EFA_INTERVAL$Total_OHIP_1 == 25",
                    "RA_EFA_INTERVAL$Total_OHIP_2 == 15",
                    "RA_EFA_INTERVAL$Total_OHIP_3 == 10",
                    "RA_EFA_INTERVAL$Total_OHIP_4 == 15",
                    "RA_EFA_INTERVAL$Total_OHIP_5 == 5",
                    "RA_EFA_INTERVAL$Extreme == 'max'")
total_conditions <- c("RA_EFA_INTERVAL$Total_OHIP_1 == 5 | RA_EFA_INTERVAL$Total_OHIP_1 == 25",
                      "RA_EFA_INTERVAL$Total_OHIP_2 == 3 | RA_EFA_INTERVAL$Total_OHIP_2 == 15",
                      "RA_EFA_INTERVAL$Total_OHIP_3 == 2 | RA_EFA_INTERVAL$Total_OHIP_3 == 10",
                      "RA_EFA_INTERVAL$Total_OHIP_4 == 3 | RA_EFA_INTERVAL$Total_OHIP_4 == 15",
                      "RA_EFA_INTERVAL$Total_OHIP_5 == 1 | RA_EFA_INTERVAL$Total_OHIP_5 == 5",
                      "RA_EFA_INTERVAL$Extreme == 'min' | RA_EFA_INTERVAL$Extreme == 'max'")

#Distribution of extreme observations per factor (Table)
tibble(
  Factor = factors,
  Min = cal_extreme_table(condition = min_conditions, RA_EFA_INTERVAL),
  Max = cal_extreme_table(condition = max_conditions, RA_EFA_INTERVAL),
  Total = cal_extreme_table(condition = total_conditions, RA_EFA_INTERVAL))


#Eliminating extreme observations
RA_EFA_INTERVAL <- RA_EFA_INTERVAL %>%
  filter(Extreme == "No") #182
n_distinct(RA_EFA_INTERVAL$StudyNo) #181 participants

#Selecting observations with the lowest difference between clinical examination and OHIP date
RA_EFA_INTERVAL <- RA_EFA_INTERVAL %>%
  group_by(StudyNo) %>%                          
  filter(abs(YearDiff) == min(abs(YearDiff))) %>%  
  ungroup() #181   


#Distribution of responses (Graph)

INTERVAL_Graph_4 <- cal_graph(RA_EFA_INTERVAL)
#All NAs = 0, so NAs data deleted
INTERVAL_Graph_4 <- INTERVAL_Graph_4 %>%
  filter(Category != "NAS")


ggplot(data = INTERVAL_Graph_4, aes(x = Item, y = Frequency, fill = Category)) + 
  geom_bar(stat='identity')  + 
  theme_classic() + 
  coord_flip() + 
  scale_fill_manual(labels = c("Very Often", "Fairly Often", "Occasionally", "Hardly Ever", "Never"), 
                    values=c("#D55E00", "#E69F00", "#CC79A7", "#009E73", "#56B4E9")) + 
  theme(legend.position="top") +  
  guides(fill = guide_legend(reverse=TRUE, nrow=1)) + 
  scale_x_discrete(labels = c("14 - Unable to function",
                              "13 - Life less satisfying",
                              "12 - Difficulty doing jobs",
                              "11 - Being irritable",
                              "10 - Being embarrassed",
                              "9 - Difficult to relax",
                              "8 - Interrupting meals",
                              "7 - Unsatisfactory diet",
                              "6 - Feeling tense",
                              "5 - Being self-conscious",
                              "4 - Uncomfortable to eat",
                              "3 - Aching pain",
                              "2 - Worsening sense of taste",
                              "1 - Trouble pronouncing words")) 

rm(INTERVAL_Graph_4)


#Distribution of Responses (Table)
cal_frequency_table(RA_EFA_INTERVAL)


#Psychometrics per factor: Feasibility (% Missing) & Item-Total Correlation
#(needs to be done with full sample) 

cal_psych_factor <- function(factor) {
  Dataset <- OHIP_INTERVAL %>%
    select(all_of(factor)) %>%
    mutate(Total = rowSums(across(all_of(factor))))
  
  lapply(factor, function(ITEM){
    Missing <- sum(is.na(Dataset[[ITEM]]))
    Feasibility <- round((mean(is.na(Dataset[[ITEM]]))*100),2)
    Spearman <- cor.test(Dataset[[ITEM]], Dataset$Total, method = 'spearman')
    rho <- round(Spearman$estimate, 2)
    p.value <- ifelse(Spearman$p.value < 0.001, "<0.001", as.character(round(Spearman$p.value, 3)))
    
    Data_frame <- data.frame(
      ITEM = ITEM,
      Feasibility = paste(Missing, " (", Feasibility, "%)", sep = ""),
      ItemTotal = paste(rho," (p", p.value, ")", sep = ""))  
  })
}

bind_rows((cal_psych_factor(Factor_1_EFA)),
(bind_rows(cal_psych_factor(Factor_2_EFA))),
(bind_rows(cal_psych_factor(Factor_3_EFA))),
(bind_rows(cal_psych_factor(Factor_4_EFA))),
(bind_rows(cal_psych_factor(Factor_5_EFA))))



rm(max_conditions, min_conditions, total_conditions, factors)


# Stage 2: Psychometrics Rasch CFA 4 factors Sample --------------------------------------------------------------------


#CFA Dimension 
Factor_1_CFA4 <- c("YourUsualJobs",
                  "UnableToFunction",
                  "ABitIrritable",
                  "LifeInGeneral",
                  "DifficultToRelax")
Factor_2_CFA4 <- c("BeenSelfConscious",
                  "ABitEmbarrassed",
                  "YouFeltTense")
Factor_3_CFA4 <- c("TroublePronouncing",
                  "SenseOfTaste",
                  "DietBeenUnsatisfactory")
Factor_4_CFA4 <- c("UncomfortableToEat",
                  "AchingInYourMouth",
                  "InterruptMeals")


#Identifying clinically examined without extreme observations in any dimension
RA_CFA4_INTERVAL <- Clinical_INTERVAL %>%
  mutate(Total_OHIP_1 = rowSums(across(all_of(Factor_1_CFA4))),
         Total_OHIP_2 = rowSums(across(all_of(Factor_2_CFA4))),
         Total_OHIP_3 = rowSums(across(all_of(Factor_3_CFA4))),
         Total_OHIP_4 = rowSums(across(all_of(Factor_4_CFA4))))

RA_CFA4_INTERVAL <- RA_CFA4_INTERVAL %>% mutate(Extreme = case_when(
  Total_OHIP_1==5 ~ "min",
  Total_OHIP_1==25 ~ "max",
  Total_OHIP_2==3 ~ "min",
  Total_OHIP_2==15 ~ "max",
  Total_OHIP_3==3 ~ "min",
  Total_OHIP_3==15 ~ "max",
  Total_OHIP_4==3 ~ "min",
  Total_OHIP_4==15 ~ "max",
  .default = "No"))


# Conditions to be considered extreme observation 
factors <- c("1", "2", "3", "4", "Total")
min_conditions <- c("RA_CFA4_INTERVAL$Total_OHIP_1 == 5",
                    "RA_CFA4_INTERVAL$Total_OHIP_2 == 3",
                    "RA_CFA4_INTERVAL$Total_OHIP_3 == 3",
                    "RA_CFA4_INTERVAL$Total_OHIP_4 == 3",
                    "RA_CFA4_INTERVAL$Extreme == 'min'")
max_conditions <- c("RA_CFA4_INTERVAL$Total_OHIP_1 == 25",
                    "RA_CFA4_INTERVAL$Total_OHIP_2 == 15",
                    "RA_CFA4_INTERVAL$Total_OHIP_3 == 15",
                    "RA_CFA4_INTERVAL$Total_OHIP_4 == 15",
                    "RA_CFA4_INTERVAL$Extreme == 'max'")
total_conditions <- c("RA_CFA4_INTERVAL$Total_OHIP_1 == 5 | RA_CFA4_INTERVAL$Total_OHIP_1 == 25",
                      "RA_CFA4_INTERVAL$Total_OHIP_2 == 3 | RA_CFA4_INTERVAL$Total_OHIP_2 == 15",
                      "RA_CFA4_INTERVAL$Total_OHIP_3 == 3 | RA_CFA4_INTERVAL$Total_OHIP_3 == 15",
                      "RA_CFA4_INTERVAL$Total_OHIP_4 == 3 | RA_CFA4_INTERVAL$Total_OHIP_4 == 15",
                      "RA_CFA4_INTERVAL$Extreme == 'min' | RA_CFA4_INTERVAL$Extreme == 'max'")

#Distribution of extreme observations per factor (Table)
tibble(
  Factor = factors,
  Min = cal_extreme_table(condition = min_conditions, RA_CFA4_INTERVAL),
  Max = cal_extreme_table(condition = max_conditions, RA_CFA4_INTERVAL),
  Total = cal_extreme_table(condition = total_conditions, RA_CFA4_INTERVAL))



#Eliminating extreme observations
RA_CFA4_INTERVAL <- RA_CFA4_INTERVAL %>%
  filter(Extreme == "No") #1577 - 1312 = 265
n_distinct(RA_CFA4_INTERVAL$StudyNo) #262 participants

#Selecting observations with the lowest difference between clinical examination and OHIP date
RA_CFA4_INTERVAL <- RA_CFA4_INTERVAL %>%
  group_by(StudyNo) %>%                          
  filter(abs(YearDiff) == min(abs(YearDiff))) %>%  
  ungroup() #262


#Distribution of responses (Graph)

INTERVAL_Graph_5 <- cal_graph(RA_CFA4_INTERVAL)
#All NAs = 0, so NAs data deleted
INTERVAL_Graph_5 <- INTERVAL_Graph_5 %>%
  filter(Category != "NAS")

ggplot(data = INTERVAL_Graph_5, aes(x = Item, y = Frequency, fill = Category)) + 
  geom_bar(stat='identity')  + 
  theme_classic() + 
  coord_flip() + 
  scale_fill_manual(labels = c("Very Often", "Fairly Often", "Occasionally", "Hardly Ever", "Never"), 
                    values=c("#D55E00", "#E69F00", "#CC79A7", "#009E73", "#56B4E9")) + 
  theme(legend.position="top") +  
  guides(fill = guide_legend(reverse=TRUE, nrow=1)) + 
  scale_x_discrete(labels = c("14 - Unable to function",
                              "13 - Life less satisfying",
                              "12 - Difficulty doing jobs",
                              "11 - Being irritable",
                              "10 - Being embarrassed",
                              "9 - Difficult to relax",
                              "8 - Interrupting meals",
                              "7 - Unsatisfactory diet",
                              "6 - Feeling tense",
                              "5 - Being self-conscious",
                              "4 - Uncomfortable to eat",
                              "3 - Aching pain",
                              "2 - Worsening sense of taste",
                              "1 - Trouble pronouncing words")) 

rm(INTERVAL_Graph_5)


#Distribution of Responses (Table)

cal_frequency_table(RA_CFA4_INTERVAL)

#Psychometrics per factor: Feasibility (% Missing) & Item-Total Correlation
#(needs to be done with full sample)  

bind_rows((cal_psych_factor(Factor_1_CFA4)),
          (bind_rows(cal_psych_factor(Factor_2_CFA4))),
          (bind_rows(cal_psych_factor(Factor_3_CFA4))),
          (bind_rows(cal_psych_factor(Factor_4_CFA4))))

rm(max_conditions, min_conditions, total_conditions, factors)


# Descriptive statistics --------------------------------------------------


 cal_descriptive <- function(dataset, variable_name) {
   
   result <- lapply(variable_name, function(name) {
     Variable <- dataset %>%
       group_by(.data[[name]]) %>%
       count() %>%
       ungroup() 
     
     Variable$Category <- Variable[[name]]
     Variable$percent <- round(Variable$n/nrow(dataset)*100,2)
     Variable$var <- paste(Variable$n, " (", Variable$percent, "%)", sep = "")
     
     Variable %>%
       select(Category, var)
   })
   
   names(result) <- variable_name
   bind_rows(result, .id= "Variable")
 }
 


#Total Source Data
OHIP_INTERVAL_descriptive <- OHIP_INTERVAL %>%
  group_by(StudyNo) %>%
  slice(1)%>%
  ungroup
cal_descriptive(OHIP_INTERVAL_descriptive, c("Age", "Gender"))

#Clinically Examined (Elegible for Rasch Analyses: Complete OHIP-14 data and called for examination)
Clinical_INTERVAL_descriptive <- Clinical_INTERVAL %>%
  group_by(StudyNo) %>%
  slice(1)%>%
  ungroup
print(cal_descriptive(Clinical_INTERVAL_descriptive, c("Age", "Gender", "Cavities", "Missing", "Perio")), n = 22)

#EFA Rasch Analysis Sample
print(cal_descriptive(RA_EFA_INTERVAL, c("Age", "Gender", "Cavities", "Missing", "Perio")), n = 22)

#CFA 4 factors Rasch Analysis Sample
print(cal_descriptive(RA_CFA4_INTERVAL, c("Age", "Gender", "Cavities", "Missing", "Perio")), n = 22)

rm(OHIP_INTERVAL_descriptive, Clinical_IQuaD_descriptive)


# Stage 3: Saving datasets ready for Rasch Analyses --------------------------------

ID <- c("StudyNo")
Person_Factors <- c("Age", "Gender", "Cavities", "Missing", "Perio")



#RA per EFA factor
RA_EFA_INTERVAL_1 <- RA_EFA_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_1_EFA))
write.csv(RA_EFA_INTERVAL_1, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/EFA Factors/Data_INTERVAL_EFA1.csv") 

RA_EFA_INTERVAL_2 <- RA_EFA_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_2_EFA))
write.csv(RA_EFA_INTERVAL_2, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/EFA Factors/Data_INTERVAL_EFA2.csv") 

RA_EFA_INTERVAL_3 <- RA_EFA_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_3_EFA))
write.csv(RA_EFA_INTERVAL_3, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/EFA Factors/Data_INTERVAL_EFA3.csv") 

RA_EFA_INTERVAL_4 <- RA_EFA_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_4_EFA))
write.csv(RA_EFA_INTERVAL_4, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/EFA Factors/Data_INTERVAL_EFA4.csv") 

rm(RA_EFA_INTERVAL, RA_EFA_INTERVAL_1, RA_EFA_INTERVAL_2, RA_EFA_INTERVAL_3, RA_EFA_INTERVAL_4, 
   Factor_1_EFA, Factor_2_EFA, Factor_3_EFA, Factor_4_EFA, Factor_5_EFA)



#RA per CFA 4 factor structure
RA_CFA4_INTERVAL_1 <- RA_CFA4_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_1_CFA4))
write.csv(RA_CFA4_INTERVAL_1, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/CFA Factors/Data_INTERVAL_CFA4_1.csv") 

RA_CFA4_INTERVAL_2 <- RA_CFA4_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_2_CFA4))
write.csv(RA_CFA4_INTERVAL_2, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/CFA Factors/Data_INTERVAL_CFA4_2.csv") 

RA_CFA4_INTERVAL_3 <- RA_CFA4_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_3_CFA4))
write.csv(RA_CFA4_INTERVAL_3, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/CFA Factors/Data_INTERVAL_CFA4_3.csv") 

RA_CFA4_INTERVAL_4 <- RA_CFA4_INTERVAL %>%
  select(all_of(ID), all_of(Person_Factors), all_of(Factor_4_CFA4))
write.csv(RA_CFA4_INTERVAL_4, "C:/Users/Carolina/Dropbox/1 PhD Aberdeen/3 Chapter rasch analysis/Results calculation/INTERVAL/RUMM INTERVAL Calculations/CFA Factors/Data_INTERVAL_CFA4_4.csv") 

rm(RA_CFA4_INTERVAL, RA_CFA4_INTERVAL_1, RA_CFA4_INTERVAL_2, RA_CFA4_INTERVAL_3, RA_CFA4_INTERVAL_4, 
   Factor_1_CFA4, Factor_2_CFA4, Factor_3_CFA4, Factor_4_CFA4)


rm(ID, OHIP_Items, Person_Factors)

rm(cal_descriptive, cal_extreme_table, cal_frequency_table, cal_graph, cal_psych_factor)


# Extra Rasch Analyses calculations ---------------------------------------


#EFA 1 5 cat unidimensionality: + 5,3,2; - 4,1,6
binom.test(,,conf.level = 0.95)

#EFA 2 5 cat unidimensionality: + 3; - 2,1
binom.test(,,conf.level = 0.95)

#EFA 3 5 cat unidimensionality: + 1; - 2
binom.test(,,conf.level = 0.95)

#EFA 4 5 cat unidimensionality: + 2; - 3,1
binom.test(,,conf.level = 0.95)



#EFA 1 3 cat unidimensionality: + 3,5; - (6,1),2,4
binom.test(,,conf.level = 0.95)

#EFA 2 3 cat unidimensionality: + 3; - 2,1
#gave error

#EFA 3 3 cat unidimensionality: + 1; - 2
#gave error

#EFA 4 3 cat unidimensionality: + 2; - 3,1
#gave error



#CFA4 1 5 cat unidimensionality: + 4,2,1; - 3,5
binom.test(5,262,conf.level = 0.95)

#CFA4 2 5 cat unidimensionality: + 3; - 2,1
binom.test(8,262,conf.level = 0.95)

#CFA4 3 5 cat unidimensionality: + 3; - 2,1
binom.test(3,262,conf.level = 0.95)

#CFA4 4 5 cat unidimensionality: + 2; - 3,1
binom.test(7,262,conf.level = 0.95)



#CFA4 1 3 cat unidimensionality: + 4,2,1; - 3,5
binom.test(2,126,conf.level = 0.95)

#CFA4 2 3 cat unidimensionality: + 3; - 2,1
#gave error

#CFA4 3 3 cat unidimensionality: + 3; - 2,1
#gave error

#CFA4 4 3 cat unidimensionality: + 2; - 3,1
#gave error







