###################################################
### NBA Player Salaries: Econometrics Study       ###
### Traditional and Advanced Statistics           ###
### 2010-2025                                     ###
### December 2026                                 ###
### Author: Drew Combs                            ###
###################################################

################
# INTRODUCTION #
################

#clear memory first
rm(list=ls())

#set working directory
setwd("/Users/drewcombs/Documents/Salary Regression with Trad and Advanced Stats")

#check working directory
print(getwd())

#install.packages("car")
#install.packages("sandwich")
#install.packages("lmtest")
#install.packages("readxl")
library(car)
library(sandwich)
library(lmtest)
library(readxl)

#load in the dataset
nba_data <- read_excel("NBA Player Stats + Advanced Stats and Salaries_2010-2025 Final.xlsx",
                       sheet = "Analysis Sample")

#Convert decimal ratios to percentages
#Only multiply by 100 if the original Excel values are decimals
nba_data[["TS%"]] <- nba_data[["TS%"]] * 100
nba_data[["3PAr"]] <- nba_data[["3PAr"]] * 100
nba_data$FTr <- nba_data$FTr * 100

#make NBA_Salary_Results folder
if (!dir.exists("NBA_Salary_Results")) dir.create("NBA_Salary_Results")

#a. Check the dataset and observations
print(dim(nba_data))
print(colnames(nba_data))
print(nrow(nba_data))

#Check for missing values
print(sum(is.na(nba_data)))

#Summary Statistics
print(summary(nba_data))

###################
# DATASET SUBSETS #
###################

#Check draft position and undrafted observations
Undrafted_Players <- subset(nba_data, Undrafted == 1)
Drafted_Players <- subset(nba_data, Undrafted == 0)

print(nrow(Undrafted_Players))
print(nrow(Drafted_Players))
print(summary(Drafted_Players$DraftPosition))

#Multi-team observations
print(sum(nba_data$TeamFE_Group == "MULTI"))

#Check actual total minutes from Basketball-Reference
#TOTMP is actual total minutes per season, not MPG
print(summary(nba_data$TOTMP))

##########################
# DESCRIPTIVE STATISTICS #
##########################

#Descriptive statistics
#Draft position statistics only include drafted players
Descriptive_Statistics <- data.frame(
  Variable = c("Salary", "lnSalary", "Age", "YearsExp",
               "Draft Position (Drafted Only)", "Undrafted", "G",
               "MPG", "TOTMP", "PTS", "2PM", "3PM", "FT", "ORB", "DRB",
               "AST", "STL", "BLK", "TOV", "PER", "TS%", "3PAr",
               "FTr", "USG%", "OWS", "DWS", "VORP", "ORB%", "DRB%",
               "AST%", "STL%", "BLK%", "TOV%", "WS/48", "OBPM", "DBPM"),
  
  Mean = c(mean(nba_data$Salary),
           mean(nba_data$lnSalary),
           mean(nba_data$Age),
           mean(nba_data$YearsExp),
           mean(Drafted_Players$DraftPosition),
           mean(nba_data$Undrafted),
           mean(nba_data$G),
           mean(nba_data$MPG),
           mean(nba_data$TOTMP),
           mean(nba_data$PTS),
           mean(nba_data[["2PM"]]),
           mean(nba_data[["3PM"]]),
           mean(nba_data$FT),
           mean(nba_data$ORB),
           mean(nba_data$DRB),
           mean(nba_data$AST),
           mean(nba_data$STL),
           mean(nba_data$BLK),
           mean(nba_data$TOV),
           mean(nba_data$PER),
           mean(nba_data[["TS%"]]),
           mean(nba_data[["3PAr"]]),
           mean(nba_data$FTr),
           mean(nba_data[["USG%"]]),
           mean(nba_data$OWS),
           mean(nba_data$DWS),
           mean(nba_data$VORP),
           mean(nba_data[["ORB%"]]),
           mean(nba_data[["DRB%"]]),
           mean(nba_data[["AST%"]]),
           mean(nba_data[["STL%"]]),
           mean(nba_data[["BLK%"]]),
           mean(nba_data[["TOV%"]]),
           mean(nba_data[["WS/48"]]),
           mean(nba_data$OBPM),
           mean(nba_data$DBPM)),
  
  Median = c(median(nba_data$Salary),
             median(nba_data$lnSalary),
             median(nba_data$Age),
             median(nba_data$YearsExp),
             median(Drafted_Players$DraftPosition),
             median(nba_data$Undrafted),
             median(nba_data$G),
             median(nba_data$MPG),
             median(nba_data$TOTMP),
             median(nba_data$PTS),
             median(nba_data[["2PM"]]),
             median(nba_data[["3PM"]]),
             median(nba_data$FT),
             median(nba_data$ORB),
             median(nba_data$DRB),
             median(nba_data$AST),
             median(nba_data$STL),
             median(nba_data$BLK),
             median(nba_data$TOV),
             median(nba_data$PER),
             median(nba_data[["TS%"]]),
             median(nba_data[["3PAr"]]),
             median(nba_data$FTr),
             median(nba_data[["USG%"]]),
             median(nba_data$OWS),
             median(nba_data$DWS),
             median(nba_data$VORP),
             median(nba_data[["ORB%"]]),
             median(nba_data[["DRB%"]]),
             median(nba_data[["AST%"]]),
             median(nba_data[["STL%"]]),
             median(nba_data[["BLK%"]]),
             median(nba_data[["TOV%"]]),
             median(nba_data[["WS/48"]]),
             median(nba_data$OBPM),
             median(nba_data$DBPM)),
  
  SD = c(sd(nba_data$Salary),
         sd(nba_data$lnSalary),
         sd(nba_data$Age),
         sd(nba_data$YearsExp),
         sd(Drafted_Players$DraftPosition),
         sd(nba_data$Undrafted),
         sd(nba_data$G),
         sd(nba_data$MPG),
         sd(nba_data$TOTMP),
         sd(nba_data$PTS),
         sd(nba_data[["2PM"]]),
         sd(nba_data[["3PM"]]),
         sd(nba_data$FT),
         sd(nba_data$ORB),
         sd(nba_data$DRB),
         sd(nba_data$AST),
         sd(nba_data$STL),
         sd(nba_data$BLK),
         sd(nba_data$TOV),
         sd(nba_data$PER),
         sd(nba_data[["TS%"]]),
         sd(nba_data[["3PAr"]]),
         sd(nba_data$FTr),
         sd(nba_data[["USG%"]]),
         sd(nba_data$OWS),
         sd(nba_data$DWS),
         sd(nba_data$VORP),
         sd(nba_data[["ORB%"]]),
         sd(nba_data[["DRB%"]]),
         sd(nba_data[["AST%"]]),
         sd(nba_data[["STL%"]]),
         sd(nba_data[["BLK%"]]),
         sd(nba_data[["TOV%"]]),
         sd(nba_data[["WS/48"]]),
         sd(nba_data$OBPM),
         sd(nba_data$DBPM)),
  
  Min = c(min(nba_data$Salary),
          min(nba_data$lnSalary),
          min(nba_data$Age),
          min(nba_data$YearsExp),
          min(Drafted_Players$DraftPosition),
          min(nba_data$Undrafted),
          min(nba_data$G),
          min(nba_data$MPG),
          min(nba_data$TOTMP),
          min(nba_data$PTS),
          min(nba_data[["2PM"]]),
          min(nba_data[["3PM"]]),
          min(nba_data$FT),
          min(nba_data$ORB),
          min(nba_data$DRB),
          min(nba_data$AST),
          min(nba_data$STL),
          min(nba_data$BLK),
          min(nba_data$TOV),
          min(nba_data$PER),
          min(nba_data[["TS%"]]),
          min(nba_data[["3PAr"]]),
          min(nba_data$FTr),
          min(nba_data[["USG%"]]),
          min(nba_data$OWS),
          min(nba_data$DWS),
          min(nba_data$VORP),
          min(nba_data[["ORB%"]]),
          min(nba_data[["DRB%"]]),
          min(nba_data[["AST%"]]),
          min(nba_data[["STL%"]]),
          min(nba_data[["BLK%"]]),
          min(nba_data[["TOV%"]]),
          min(nba_data[["WS/48"]]),
          min(nba_data$OBPM),
          min(nba_data$DBPM)),
  
  Max = c(max(nba_data$Salary),
          max(nba_data$lnSalary),
          max(nba_data$Age),
          max(nba_data$YearsExp),
          max(Drafted_Players$DraftPosition),
          max(nba_data$Undrafted),
          max(nba_data$G),
          max(nba_data$MPG),
          max(nba_data$TOTMP),
          max(nba_data$PTS),
          max(nba_data[["2PM"]]),
          max(nba_data[["3PM"]]),
          max(nba_data$FT),
          max(nba_data$ORB),
          max(nba_data$DRB),
          max(nba_data$AST),
          max(nba_data$STL),
          max(nba_data$BLK),
          max(nba_data$TOV),
          max(nba_data$PER),
          max(nba_data[["TS%"]]),
          max(nba_data[["3PAr"]]),
          max(nba_data$FTr),
          max(nba_data[["USG%"]]),
          max(nba_data$OWS),
          max(nba_data$DWS),
          max(nba_data$VORP),
          max(nba_data[["ORB%"]]),
          max(nba_data[["DRB%"]]),
          max(nba_data[["AST%"]]),
          max(nba_data[["STL%"]]),
          max(nba_data[["BLK%"]]),
          max(nba_data[["TOV%"]]),
          max(nba_data[["WS/48"]]),
          max(nba_data$OBPM),
          max(nba_data$DBPM))
)

#Table 1: Salary, controls and traditional statistics
Table_1 <- Descriptive_Statistics[1:19, ]
Table_1[1, 2:6] <- Table_1[1, 2:6] / 1000000
Table_1$Variable[1] <- "Salary ($ millions)"

#Table 2: Advanced statistics
Table_2 <- Descriptive_Statistics[20:36, ]

print(Table_1)
print(Table_2)

write.csv(Table_1, "NBA_Salary_Results/Table_1_Descriptive_Statistics.csv", row.names = FALSE)
write.csv(Table_2, "NBA_Salary_Results/Table_2_Descriptive_Statistics.csv", row.names = FALSE)
write.csv(Descriptive_Statistics, "NBA_Salary_Results/Descriptive_Statistics.csv", row.names = FALSE)

######################################
# CATEGORICAL DESCRIPTIVE STATISTICS #
######################################

#All counts are player-season observations, not unique players

#Observations by season
Year_Counts <- data.frame(
  Year = c(2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019,
           2020, 2021, 2022, 2023, 2024, 2025),
  Count = c(sum(nba_data$Year == 2010),
            sum(nba_data$Year == 2011),
            sum(nba_data$Year == 2012),
            sum(nba_data$Year == 2013),
            sum(nba_data$Year == 2014),
            sum(nba_data$Year == 2015),
            sum(nba_data$Year == 2016),
            sum(nba_data$Year == 2017),
            sum(nba_data$Year == 2018),
            sum(nba_data$Year == 2019),
            sum(nba_data$Year == 2020),
            sum(nba_data$Year == 2021),
            sum(nba_data$Year == 2022),
            sum(nba_data$Year == 2023),
            sum(nba_data$Year == 2024),
            sum(nba_data$Year == 2025))
)

print(Year_Counts)
write.csv(Year_Counts, "NBA_Salary_Results/Year_Counts.csv", row.names = FALSE)

#Observations by position
Position_Counts <- data.frame(
  Position = c("PG", "SG", "SF", "PF", "C"),
  Count = c(sum(nba_data$PositionFE5 == "PG"),
            sum(nba_data$PositionFE5 == "SG"),
            sum(nba_data$PositionFE5 == "SF"),
            sum(nba_data$PositionFE5 == "PF"),
            sum(nba_data$PositionFE5 == "C"))
)

print(Position_Counts)
write.csv(Position_Counts, "NBA_Salary_Results/Position_Counts.csv", row.names = FALSE)

#Observations by team (MULTI is a separate category)
Team_Counts <- data.frame(
  Team = c("ATL", "BOS", "BRK", "CHA", "CHI", "CHO", "CLE", "DAL", "DEN", "DET",
           "GSW", "HOU", "IND", "LAC", "LAL", "MEM", "MIA", "MIL", "MIN", "MULTI",
           "NJN", "NOH", "NOP", "NYK", "OKC", "ORL", "PHI", "PHO", "POR", "SAC",
           "SAS", "TOR", "UTA", "WAS"),
  Count = c(sum(nba_data$TeamFE_Group == "ATL"),
            sum(nba_data$TeamFE_Group == "BOS"),
            sum(nba_data$TeamFE_Group == "BRK"),
            sum(nba_data$TeamFE_Group == "CHA"),
            sum(nba_data$TeamFE_Group == "CHI"),
            sum(nba_data$TeamFE_Group == "CHO"),
            sum(nba_data$TeamFE_Group == "CLE"),
            sum(nba_data$TeamFE_Group == "DAL"),
            sum(nba_data$TeamFE_Group == "DEN"),
            sum(nba_data$TeamFE_Group == "DET"),
            sum(nba_data$TeamFE_Group == "GSW"),
            sum(nba_data$TeamFE_Group == "HOU"),
            sum(nba_data$TeamFE_Group == "IND"),
            sum(nba_data$TeamFE_Group == "LAC"),
            sum(nba_data$TeamFE_Group == "LAL"),
            sum(nba_data$TeamFE_Group == "MEM"),
            sum(nba_data$TeamFE_Group == "MIA"),
            sum(nba_data$TeamFE_Group == "MIL"),
            sum(nba_data$TeamFE_Group == "MIN"),
            sum(nba_data$TeamFE_Group == "MULTI"),
            sum(nba_data$TeamFE_Group == "NJN"),
            sum(nba_data$TeamFE_Group == "NOH"),
            sum(nba_data$TeamFE_Group == "NOP"),
            sum(nba_data$TeamFE_Group == "NYK"),
            sum(nba_data$TeamFE_Group == "OKC"),
            sum(nba_data$TeamFE_Group == "ORL"),
            sum(nba_data$TeamFE_Group == "PHI"),
            sum(nba_data$TeamFE_Group == "PHO"),
            sum(nba_data$TeamFE_Group == "POR"),
            sum(nba_data$TeamFE_Group == "SAC"),
            sum(nba_data$TeamFE_Group == "SAS"),
            sum(nba_data$TeamFE_Group == "TOR"),
            sum(nba_data$TeamFE_Group == "UTA"),
            sum(nba_data$TeamFE_Group == "WAS"))
)

print(Team_Counts)
write.csv(Team_Counts, "NBA_Salary_Results/Team_Counts.csv", row.names = FALSE)

#Drafted and undrafted observations
Draft_Status_Counts <- data.frame(
  DraftStatus = c("Drafted", "Undrafted"),
  Count = c(nrow(Drafted_Players), nrow(Undrafted_Players))
)

print(Draft_Status_Counts)
write.csv(Draft_Status_Counts, "NBA_Salary_Results/Draft_Status_Counts.csv", row.names = FALSE)

#Observations by draft pick (drafted players only)
Draft_Position_Counts <- data.frame(
  DraftPosition = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10,
                    11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
                    21, 22, 23, 24, 25, 26, 27, 28, 29, 30,
                    31, 32, 33, 34, 35, 36, 37, 38, 39, 40,
                    41, 42, 43, 44, 45, 46, 47, 48, 49, 50,
                    51, 52, 53, 54, 55, 56, 57, 58, 59, 60),
  Count = c(sum(Drafted_Players$DraftPosition == 1),
            sum(Drafted_Players$DraftPosition == 2),
            sum(Drafted_Players$DraftPosition == 3),
            sum(Drafted_Players$DraftPosition == 4),
            sum(Drafted_Players$DraftPosition == 5),
            sum(Drafted_Players$DraftPosition == 6),
            sum(Drafted_Players$DraftPosition == 7),
            sum(Drafted_Players$DraftPosition == 8),
            sum(Drafted_Players$DraftPosition == 9),
            sum(Drafted_Players$DraftPosition == 10),
            sum(Drafted_Players$DraftPosition == 11),
            sum(Drafted_Players$DraftPosition == 12),
            sum(Drafted_Players$DraftPosition == 13),
            sum(Drafted_Players$DraftPosition == 14),
            sum(Drafted_Players$DraftPosition == 15),
            sum(Drafted_Players$DraftPosition == 16),
            sum(Drafted_Players$DraftPosition == 17),
            sum(Drafted_Players$DraftPosition == 18),
            sum(Drafted_Players$DraftPosition == 19),
            sum(Drafted_Players$DraftPosition == 20),
            sum(Drafted_Players$DraftPosition == 21),
            sum(Drafted_Players$DraftPosition == 22),
            sum(Drafted_Players$DraftPosition == 23),
            sum(Drafted_Players$DraftPosition == 24),
            sum(Drafted_Players$DraftPosition == 25),
            sum(Drafted_Players$DraftPosition == 26),
            sum(Drafted_Players$DraftPosition == 27),
            sum(Drafted_Players$DraftPosition == 28),
            sum(Drafted_Players$DraftPosition == 29),
            sum(Drafted_Players$DraftPosition == 30),
            sum(Drafted_Players$DraftPosition == 31),
            sum(Drafted_Players$DraftPosition == 32),
            sum(Drafted_Players$DraftPosition == 33),
            sum(Drafted_Players$DraftPosition == 34),
            sum(Drafted_Players$DraftPosition == 35),
            sum(Drafted_Players$DraftPosition == 36),
            sum(Drafted_Players$DraftPosition == 37),
            sum(Drafted_Players$DraftPosition == 38),
            sum(Drafted_Players$DraftPosition == 39),
            sum(Drafted_Players$DraftPosition == 40),
            sum(Drafted_Players$DraftPosition == 41),
            sum(Drafted_Players$DraftPosition == 42),
            sum(Drafted_Players$DraftPosition == 43),
            sum(Drafted_Players$DraftPosition == 44),
            sum(Drafted_Players$DraftPosition == 45),
            sum(Drafted_Players$DraftPosition == 46),
            sum(Drafted_Players$DraftPosition == 47),
            sum(Drafted_Players$DraftPosition == 48),
            sum(Drafted_Players$DraftPosition == 49),
            sum(Drafted_Players$DraftPosition == 50),
            sum(Drafted_Players$DraftPosition == 51),
            sum(Drafted_Players$DraftPosition == 52),
            sum(Drafted_Players$DraftPosition == 53),
            sum(Drafted_Players$DraftPosition == 54),
            sum(Drafted_Players$DraftPosition == 55),
            sum(Drafted_Players$DraftPosition == 56),
            sum(Drafted_Players$DraftPosition == 57),
            sum(Drafted_Players$DraftPosition == 58),
            sum(Drafted_Players$DraftPosition == 59),
            sum(Drafted_Players$DraftPosition == 60))
)

print(Draft_Position_Counts)
write.csv(Draft_Position_Counts, "NBA_Salary_Results/Draft_Position_Counts.csv", row.names = FALSE)

#Check that categorical counts match the sample sizes
print(sum(Year_Counts$Count))
print(sum(Position_Counts$Count))
print(sum(Team_Counts$Count))
print(sum(Draft_Status_Counts$Count))
print(sum(Draft_Position_Counts$Count))
print(nrow(nba_data))
print(nrow(Drafted_Players))

###########################
# FINAL REGRESSION MODELS #
###########################

#Common control variables chosen in the separate specification script
nba_data$YearsExpSquared <- nba_data$YearsExp^2
nba_data$DraftPositionSquared <- nba_data$DraftPosition^2
nba_data$GSquared <- nba_data$G^2
nba_data$MPGSquared <- nba_data$MPG^2
nba_data$G_MPG <- nba_data$G * nba_data$MPG

#Controls Only
NBA_Control_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) +
                          factor(PositionFE5), data = nba_data)

#Traditional
NBA_Traditional_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                              TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Advanced
NBA_Advanced_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                           Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                           VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                           factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Combined
NBA_Combined_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                           Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                           TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                           `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                         data = nba_data)

#Selected Combined
NBA_Selected_Combined_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                    DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                    DRB + AST + `STL%` + BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) +
                                    factor(PositionFE5), data = nba_data)

Final_Model_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(NBA_Control_Model$model), nrow(NBA_Traditional_Model$model), nrow(NBA_Advanced_Model$model),
        nrow(NBA_Combined_Model$model), nrow(NBA_Selected_Combined_Model$model)),
  R_Squared = c(summary(NBA_Control_Model)$r.squared, summary(NBA_Traditional_Model)$r.squared,
                summary(NBA_Advanced_Model)$r.squared, summary(NBA_Combined_Model)$r.squared,
                summary(NBA_Selected_Combined_Model)$r.squared),
  Adjusted_R2 = c(summary(NBA_Control_Model)$adj.r.squared, summary(NBA_Traditional_Model)$adj.r.squared,
                  summary(NBA_Advanced_Model)$adj.r.squared, summary(NBA_Combined_Model)$adj.r.squared,
                  summary(NBA_Selected_Combined_Model)$adj.r.squared),
  Residual_SE = c(summary(NBA_Control_Model)$sigma, summary(NBA_Traditional_Model)$sigma,
                  summary(NBA_Advanced_Model)$sigma, summary(NBA_Combined_Model)$sigma,
                  summary(NBA_Selected_Combined_Model)$sigma)
)
print(Final_Model_Comparison)
write.csv(Final_Model_Comparison, "NBA_Salary_Results/Final_Model_Comparison.csv", row.names = FALSE)

#####################
# MULTICOLLINEARITY #
#####################

#Advanced Statistics
Advanced_Stat_Correlations <- cor(nba_data[, c("PER", "WS/48", "VORP",
                                               "OWS", "DWS", "OBPM", "DBPM")])

print(Advanced_Stat_Correlations)

#Playing Time and Scoring
Scoring_Correlations <- cor(nba_data[, c("G", "MPG", "PTS",
                                         "USG%", "TS%", "AST", "AST%")])

print(Scoring_Correlations)

#Age and Experience
print(cor(nba_data$Age, nba_data$YearsExp))

#Traditional and advanced statistics
Traditional_Advanced_Correlations <- cor(nba_data[, c("ORB", "ORB%", "DRB", "DRB%",
                                                      "AST", "AST%", "STL", "STL%",
                                                      "BLK", "BLK%", "TOV", "TOV%")])
print(Traditional_Advanced_Correlations)

#Save Correlations
write.csv(Advanced_Stat_Correlations,
          "NBA_Salary_Results/04_Advanced_Correlations.csv")

write.csv(Scoring_Correlations,
          "NBA_Salary_Results/05_Scoring_Correlations.csv")

write.csv(Traditional_Advanced_Correlations,
          "NBA_Salary_Results/06_Traditional_Advanced_Correlations.csv")

print(vif(NBA_Control_Model))
print(vif(NBA_Traditional_Model))
print(vif(NBA_Advanced_Model))
print(vif(NBA_Combined_Model))
print(vif(NBA_Selected_Combined_Model))

##########################
# REGRESSION DIAGNOSTICS #
##########################

#Breusch-Pagan tests for nonconstant variance; inference below clusters by player.
print(bptest(NBA_Control_Model))
print(bptest(NBA_Traditional_Model))
print(bptest(NBA_Advanced_Model))
print(bptest(NBA_Combined_Model))
print(bptest(NBA_Selected_Combined_Model))

#################################
# INDIVIDUAL SIGNIFICANCE TESTS #
#################################

#Player-clustered standard errors account for repeated seasons of a player.
#Export full coefficients; print only controls and performance, not fixed effects.
Control_Results <- coeftest(NBA_Control_Model, vcov. = vcovCL(NBA_Control_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Control_Results[c("(Intercept)", "YearsExp", "YearsExpSquared", "DraftPosition", "DraftPositionSquared", "Undrafted", "G", "GSquared", "MPG", "MPGSquared", "G_MPG"), ])
write.csv(Control_Results, "NBA_Salary_Results/Control_Clustered_Results.csv")

Traditional_Results <- coeftest(NBA_Traditional_Model, vcov. = vcovCL(NBA_Traditional_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Traditional_Results[c("(Intercept)", "YearsExp", "YearsExpSquared", "DraftPosition", "DraftPositionSquared", "Undrafted", "G", "GSquared", "MPG", "MPGSquared", "G_MPG", "`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "STL", "BLK", "TOV"), ])
write.csv(Traditional_Results, "NBA_Salary_Results/Traditional_Clustered_Results.csv")

Advanced_Results <- coeftest(NBA_Advanced_Model, vcov. = vcovCL(NBA_Advanced_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Advanced_Results[c("(Intercept)", "YearsExp", "YearsExpSquared", "DraftPosition", "DraftPositionSquared", "Undrafted", "G", "GSquared", "MPG", "MPGSquared", "G_MPG", "PER", "`TS%`", "`3PAr`", "FTr", "`USG%`", "OWS", "DWS", "VORP", "`ORB%`", "`DRB%`", "`AST%`", "`STL%`", "`BLK%`", "`TOV%`", "`WS/48`", "OBPM", "DBPM"), ])
write.csv(Advanced_Results, "NBA_Salary_Results/Advanced_Clustered_Results.csv")

Combined_Results <- coeftest(NBA_Combined_Model, vcov. = vcovCL(NBA_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Combined_Results[c("(Intercept)", "YearsExp", "YearsExpSquared", "DraftPosition", "DraftPositionSquared", "Undrafted", "G", "GSquared", "MPG", "MPGSquared", "G_MPG", "`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "STL", "BLK", "TOV", "PER", "`TS%`", "`3PAr`", "FTr", "`USG%`", "OWS", "DWS", "VORP", "`ORB%`", "`DRB%`", "`AST%`", "`STL%`", "`BLK%`", "`TOV%`", "`WS/48`", "OBPM", "DBPM"), ])
write.csv(Combined_Results, "NBA_Salary_Results/Combined_Clustered_Results.csv")

Selected_Combined_Results <- coeftest(NBA_Selected_Combined_Model, vcov. = vcovCL(NBA_Selected_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Selected_Combined_Results[c("(Intercept)", "YearsExp", "YearsExpSquared", "DraftPosition", "DraftPositionSquared", "Undrafted", "G", "GSquared", "MPG", "MPGSquared", "G_MPG", "`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "VORP"), ])
write.csv(Selected_Combined_Results, "NBA_Salary_Results/Selected_Combined_Clustered_Results.csv")

############################
# JOINT SIGNIFICANCE TESTS #
############################

Traditional_Test <- linearHypothesis(NBA_Traditional_Model,
                                     c("`2PM` = 0", "`3PM` = 0", "FT = 0", "ORB = 0", "DRB = 0", "AST = 0", "STL = 0", "BLK = 0", "TOV = 0"),
                                     vcov. = vcovCL(NBA_Traditional_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Traditional_Test)
write.csv(Traditional_Test, "NBA_Salary_Results/Traditional_Clustered_Test.csv")

Advanced_Test <- linearHypothesis(NBA_Advanced_Model,
                                  c("PER = 0", "`TS%` = 0", "`3PAr` = 0", "FTr = 0", "`USG%` = 0", "OWS = 0", "DWS = 0", "VORP = 0", "`ORB%` = 0", "`DRB%` = 0", "`AST%` = 0", "`STL%` = 0", "`BLK%` = 0", "`TOV%` = 0", "`WS/48` = 0", "OBPM = 0", "DBPM = 0"),
                                  vcov. = vcovCL(NBA_Advanced_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Advanced_Test)
write.csv(Advanced_Test, "NBA_Salary_Results/Advanced_Clustered_Test.csv")

Combined_Traditional_Test <- linearHypothesis(NBA_Combined_Model,
                                              c("`2PM` = 0", "`3PM` = 0", "FT = 0", "ORB = 0", "DRB = 0", "AST = 0", "STL = 0", "BLK = 0", "TOV = 0"),
                                              vcov. = vcovCL(NBA_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Combined_Traditional_Test)
write.csv(Combined_Traditional_Test, "NBA_Salary_Results/Combined_Traditional_Clustered_Test.csv")

Combined_Advanced_Test <- linearHypothesis(NBA_Combined_Model,
                                           c("PER = 0", "`TS%` = 0", "`3PAr` = 0", "FTr = 0", "`USG%` = 0", "OWS = 0", "DWS = 0", "VORP = 0", "`ORB%` = 0", "`DRB%` = 0", "`AST%` = 0", "`STL%` = 0", "`BLK%` = 0", "`TOV%` = 0", "`WS/48` = 0", "OBPM = 0", "DBPM = 0"),
                                           vcov. = vcovCL(NBA_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Combined_Advanced_Test)
write.csv(Combined_Advanced_Test, "NBA_Salary_Results/Combined_Advanced_Clustered_Test.csv")

Selected_Traditional_Test <- linearHypothesis(NBA_Selected_Combined_Model,
                                              c("`2PM` = 0", "`3PM` = 0", "FT = 0", "ORB = 0", "DRB = 0", "AST = 0", "BLK = 0"),
                                              vcov. = vcovCL(NBA_Selected_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Selected_Traditional_Test)
write.csv(Selected_Traditional_Test, "NBA_Salary_Results/Selected_Traditional_Clustered_Test.csv")

Selected_Advanced_Test <- linearHypothesis(NBA_Selected_Combined_Model,
                                           c("`STL%` = 0", "`TOV%` = 0", "`TS%` = 0", "OBPM = 0", "DBPM = 0", "VORP = 0"),
                                           vcov. = vcovCL(NBA_Selected_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Selected_Advanced_Test)
write.csv(Selected_Advanced_Test, "NBA_Salary_Results/Selected_Advanced_Clustered_Test.csv")

Selected_Omitted_Test <- linearHypothesis(NBA_Combined_Model,
                                          c("STL = 0", "TOV = 0", "PER = 0", "`3PAr` = 0", "FTr = 0", "`USG%` = 0", "OWS = 0", "DWS = 0", "`ORB%` = 0", "`DRB%` = 0", "`AST%` = 0", "`BLK%` = 0", "`WS/48` = 0"),
                                          vcov. = vcovCL(NBA_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))
print(Selected_Omitted_Test)
write.csv(Selected_Omitted_Test, "NBA_Salary_Results/Selected_Omitted_Clustered_Test.csv")

#####################
# SENSITIVITY TESTS #
#####################

#Use the same five model equations on each restricted sample.
#Thresholds use actual minutes in the season; no salary restriction.
Minutes_100 <- subset(nba_data, TOTMP >= 100)

Minutes_100_Control <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                            Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) +
                            factor(PositionFE5), data = Minutes_100)

Minutes_100_Traditional <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                                TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = Minutes_100)

Minutes_100_Advanced <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                             VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = Minutes_100)

Minutes_100_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                             `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                           data = Minutes_100)

Minutes_100_Selected_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                      DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                      DRB + AST + `STL%` + BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) +
                                      factor(PositionFE5), data = Minutes_100)

Minutes_100_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(Minutes_100_Control$model), nrow(Minutes_100_Traditional$model), nrow(Minutes_100_Advanced$model),
        nrow(Minutes_100_Combined$model), nrow(Minutes_100_Selected_Combined$model)),
  R_Squared = c(summary(Minutes_100_Control)$r.squared, summary(Minutes_100_Traditional)$r.squared,
                summary(Minutes_100_Advanced)$r.squared, summary(Minutes_100_Combined)$r.squared,
                summary(Minutes_100_Selected_Combined)$r.squared),
  Adjusted_R2 = c(summary(Minutes_100_Control)$adj.r.squared, summary(Minutes_100_Traditional)$adj.r.squared,
                  summary(Minutes_100_Advanced)$adj.r.squared, summary(Minutes_100_Combined)$adj.r.squared,
                  summary(Minutes_100_Selected_Combined)$adj.r.squared),
  Residual_SE = c(summary(Minutes_100_Control)$sigma, summary(Minutes_100_Traditional)$sigma,
                  summary(Minutes_100_Advanced)$sigma, summary(Minutes_100_Combined)$sigma,
                  summary(Minutes_100_Selected_Combined)$sigma)
)
print(Minutes_100_Comparison)
write.csv(Minutes_100_Comparison, "NBA_Salary_Results/Minutes_100_Comparison.csv", row.names = FALSE)

write.csv(coeftest(Minutes_100_Control, vcov. = vcovCL(Minutes_100_Control, cluster = Minutes_100$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_100_Control_Clustered_Results.csv")
write.csv(coeftest(Minutes_100_Traditional, vcov. = vcovCL(Minutes_100_Traditional, cluster = Minutes_100$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_100_Traditional_Clustered_Results.csv")
write.csv(coeftest(Minutes_100_Advanced, vcov. = vcovCL(Minutes_100_Advanced, cluster = Minutes_100$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_100_Advanced_Clustered_Results.csv")
write.csv(coeftest(Minutes_100_Combined, vcov. = vcovCL(Minutes_100_Combined, cluster = Minutes_100$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_100_Combined_Clustered_Results.csv")
write.csv(coeftest(Minutes_100_Selected_Combined, vcov. = vcovCL(Minutes_100_Selected_Combined, cluster = Minutes_100$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_100_Selected_Combined_Clustered_Results.csv")

Minutes_250 <- subset(nba_data, TOTMP >= 250)

Minutes_250_Control <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                            Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) +
                            factor(PositionFE5), data = Minutes_250)

Minutes_250_Traditional <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                                TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = Minutes_250)

Minutes_250_Advanced <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                             VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = Minutes_250)

Minutes_250_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                             `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                           data = Minutes_250)

Minutes_250_Selected_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                      DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                      DRB + AST + `STL%` + BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) +
                                      factor(PositionFE5), data = Minutes_250)

Minutes_250_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(Minutes_250_Control$model), nrow(Minutes_250_Traditional$model), nrow(Minutes_250_Advanced$model),
        nrow(Minutes_250_Combined$model), nrow(Minutes_250_Selected_Combined$model)),
  R_Squared = c(summary(Minutes_250_Control)$r.squared, summary(Minutes_250_Traditional)$r.squared,
                summary(Minutes_250_Advanced)$r.squared, summary(Minutes_250_Combined)$r.squared,
                summary(Minutes_250_Selected_Combined)$r.squared),
  Adjusted_R2 = c(summary(Minutes_250_Control)$adj.r.squared, summary(Minutes_250_Traditional)$adj.r.squared,
                  summary(Minutes_250_Advanced)$adj.r.squared, summary(Minutes_250_Combined)$adj.r.squared,
                  summary(Minutes_250_Selected_Combined)$adj.r.squared),
  Residual_SE = c(summary(Minutes_250_Control)$sigma, summary(Minutes_250_Traditional)$sigma,
                  summary(Minutes_250_Advanced)$sigma, summary(Minutes_250_Combined)$sigma,
                  summary(Minutes_250_Selected_Combined)$sigma)
)
print(Minutes_250_Comparison)
write.csv(Minutes_250_Comparison, "NBA_Salary_Results/Minutes_250_Comparison.csv", row.names = FALSE)

write.csv(coeftest(Minutes_250_Control, vcov. = vcovCL(Minutes_250_Control, cluster = Minutes_250$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_250_Control_Clustered_Results.csv")
write.csv(coeftest(Minutes_250_Traditional, vcov. = vcovCL(Minutes_250_Traditional, cluster = Minutes_250$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_250_Traditional_Clustered_Results.csv")
write.csv(coeftest(Minutes_250_Advanced, vcov. = vcovCL(Minutes_250_Advanced, cluster = Minutes_250$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_250_Advanced_Clustered_Results.csv")
write.csv(coeftest(Minutes_250_Combined, vcov. = vcovCL(Minutes_250_Combined, cluster = Minutes_250$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_250_Combined_Clustered_Results.csv")
write.csv(coeftest(Minutes_250_Selected_Combined, vcov. = vcovCL(Minutes_250_Selected_Combined, cluster = Minutes_250$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_250_Selected_Combined_Clustered_Results.csv")

Minutes_500 <- subset(nba_data, TOTMP >= 500)

Minutes_500_Control <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                            Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) +
                            factor(PositionFE5), data = Minutes_500)

Minutes_500_Traditional <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                                TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = Minutes_500)

Minutes_500_Advanced <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                             VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = Minutes_500)

Minutes_500_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                             `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                           data = Minutes_500)

Minutes_500_Selected_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                      DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                      DRB + AST + `STL%` + BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) +
                                      factor(PositionFE5), data = Minutes_500)

Minutes_500_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(Minutes_500_Control$model), nrow(Minutes_500_Traditional$model), nrow(Minutes_500_Advanced$model),
        nrow(Minutes_500_Combined$model), nrow(Minutes_500_Selected_Combined$model)),
  R_Squared = c(summary(Minutes_500_Control)$r.squared, summary(Minutes_500_Traditional)$r.squared,
                summary(Minutes_500_Advanced)$r.squared, summary(Minutes_500_Combined)$r.squared,
                summary(Minutes_500_Selected_Combined)$r.squared),
  Adjusted_R2 = c(summary(Minutes_500_Control)$adj.r.squared, summary(Minutes_500_Traditional)$adj.r.squared,
                  summary(Minutes_500_Advanced)$adj.r.squared, summary(Minutes_500_Combined)$adj.r.squared,
                  summary(Minutes_500_Selected_Combined)$adj.r.squared),
  Residual_SE = c(summary(Minutes_500_Control)$sigma, summary(Minutes_500_Traditional)$sigma,
                  summary(Minutes_500_Advanced)$sigma, summary(Minutes_500_Combined)$sigma,
                  summary(Minutes_500_Selected_Combined)$sigma)
)
print(Minutes_500_Comparison)
write.csv(Minutes_500_Comparison, "NBA_Salary_Results/Minutes_500_Comparison.csv", row.names = FALSE)

write.csv(coeftest(Minutes_500_Control, vcov. = vcovCL(Minutes_500_Control, cluster = Minutes_500$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_500_Control_Clustered_Results.csv")
write.csv(coeftest(Minutes_500_Traditional, vcov. = vcovCL(Minutes_500_Traditional, cluster = Minutes_500$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_500_Traditional_Clustered_Results.csv")
write.csv(coeftest(Minutes_500_Advanced, vcov. = vcovCL(Minutes_500_Advanced, cluster = Minutes_500$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_500_Advanced_Clustered_Results.csv")
write.csv(coeftest(Minutes_500_Combined, vcov. = vcovCL(Minutes_500_Combined, cluster = Minutes_500$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_500_Combined_Clustered_Results.csv")
write.csv(coeftest(Minutes_500_Selected_Combined, vcov. = vcovCL(Minutes_500_Selected_Combined, cluster = Minutes_500$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Minutes_500_Selected_Combined_Clustered_Results.csv")

Experience_Over_4 <- subset(nba_data, YearsExp > 4)

Experience_Over_4_Control <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                  Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) +
                                  factor(PositionFE5), data = Experience_Over_4)

Experience_Over_4_Traditional <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                      DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                      DRB + AST + STL + BLK + TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                                      Experience_Over_4)

Experience_Over_4_Advanced <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                   DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr +
                                   `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM +
                                   DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = Experience_Over_4)

Experience_Over_4_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                   DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                   DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` +
                                   `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                                   factor(PositionFE5), data = Experience_Over_4)

Experience_Over_4_Selected_Combined <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                            DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                            DRB + AST + `STL%` + BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) +
                                            factor(PositionFE5), data = Experience_Over_4)

Experience_Over_4_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(Experience_Over_4_Control$model), nrow(Experience_Over_4_Traditional$model),
        nrow(Experience_Over_4_Advanced$model), nrow(Experience_Over_4_Combined$model),
        nrow(Experience_Over_4_Selected_Combined$model)),
  R_Squared = c(summary(Experience_Over_4_Control)$r.squared, summary(Experience_Over_4_Traditional)$r.squared,
                summary(Experience_Over_4_Advanced)$r.squared, summary(Experience_Over_4_Combined)$r.squared,
                summary(Experience_Over_4_Selected_Combined)$r.squared),
  Adjusted_R2 = c(summary(Experience_Over_4_Control)$adj.r.squared,
                  summary(Experience_Over_4_Traditional)$adj.r.squared, summary(Experience_Over_4_Advanced)$adj.r.squared,
                  summary(Experience_Over_4_Combined)$adj.r.squared, summary(Experience_Over_4_Selected_Combined)$adj.r.squared),
  Residual_SE = c(summary(Experience_Over_4_Control)$sigma, summary(Experience_Over_4_Traditional)$sigma,
                  summary(Experience_Over_4_Advanced)$sigma, summary(Experience_Over_4_Combined)$sigma,
                  summary(Experience_Over_4_Selected_Combined)$sigma)
)
print(Experience_Over_4_Comparison)
write.csv(Experience_Over_4_Comparison, "NBA_Salary_Results/Experience_Over_4_Comparison.csv", row.names = FALSE)

write.csv(coeftest(Experience_Over_4_Control, vcov. = vcovCL(Experience_Over_4_Control, cluster = Experience_Over_4$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Experience_Over_4_Control_Clustered_Results.csv")
write.csv(coeftest(Experience_Over_4_Traditional, vcov. = vcovCL(Experience_Over_4_Traditional, cluster = Experience_Over_4$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Experience_Over_4_Traditional_Clustered_Results.csv")
write.csv(coeftest(Experience_Over_4_Advanced, vcov. = vcovCL(Experience_Over_4_Advanced, cluster = Experience_Over_4$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Experience_Over_4_Advanced_Clustered_Results.csv")
write.csv(coeftest(Experience_Over_4_Combined, vcov. = vcovCL(Experience_Over_4_Combined, cluster = Experience_Over_4$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Experience_Over_4_Combined_Clustered_Results.csv")
write.csv(coeftest(Experience_Over_4_Selected_Combined, vcov. = vcovCL(Experience_Over_4_Selected_Combined, cluster = Experience_Over_4$PlayerID, type = "HC1")),
          "NBA_Salary_Results/Experience_Over_4_Selected_Combined_Clustered_Results.csv")


#One consolidated sensitivity table for the paper
Sensitivity_Comparison <- data.frame(
  Sample = c("Full sample", "100+ total minutes", "250+ total minutes", "500+ total minutes", "Experience > 4"),
  N = c(Final_Model_Comparison$N[1], Minutes_100_Comparison$N[1], Minutes_250_Comparison$N[1], Minutes_500_Comparison$N[1], Experience_Over_4_Comparison$N[1]),
  Controls = c(Final_Model_Comparison$Adjusted_R2[1],
               Minutes_100_Comparison$Adjusted_R2[1],
               Minutes_250_Comparison$Adjusted_R2[1],
               Minutes_500_Comparison$Adjusted_R2[1],
               Experience_Over_4_Comparison$Adjusted_R2[1]),
  Traditional = c(Final_Model_Comparison$Adjusted_R2[2],
                  Minutes_100_Comparison$Adjusted_R2[2],
                  Minutes_250_Comparison$Adjusted_R2[2],
                  Minutes_500_Comparison$Adjusted_R2[2],
                  Experience_Over_4_Comparison$Adjusted_R2[2]),
  Advanced = c(Final_Model_Comparison$Adjusted_R2[3],
               Minutes_100_Comparison$Adjusted_R2[3],
               Minutes_250_Comparison$Adjusted_R2[3],
               Minutes_500_Comparison$Adjusted_R2[3],
               Experience_Over_4_Comparison$Adjusted_R2[3]),
  Combined = c(Final_Model_Comparison$Adjusted_R2[4],
               Minutes_100_Comparison$Adjusted_R2[4],
               Minutes_250_Comparison$Adjusted_R2[4],
               Minutes_500_Comparison$Adjusted_R2[4],
               Experience_Over_4_Comparison$Adjusted_R2[4]),
  Selected_Combined = c(Final_Model_Comparison$Adjusted_R2[5],
                        Minutes_100_Comparison$Adjusted_R2[5],
                        Minutes_250_Comparison$Adjusted_R2[5],
                        Minutes_500_Comparison$Adjusted_R2[5],
                        Experience_Over_4_Comparison$Adjusted_R2[5])
)
print(Sensitivity_Comparison)
write.csv(Sensitivity_Comparison, "NBA_Salary_Results/Sensitivity_Comparison.csv", row.names = FALSE)

#####################
# TABLES AND CHARTS #
#####################

#Salary Distribution
hist(nba_data$Salary / 1000000,
     breaks = seq(0, 60, by = 1),
     main = "Distribution of NBA Player Salaries",
     xlab = "Annual Salary ($ Millions)",
     ylab = "Number of Player-Seasons",
     xlim = c(0, 60),
     col = "lightgray",
     border = "white")

#Log Salary Distribution
hist(nba_data$lnSalary,
     breaks = seq(7.5, 18, by = 0.5),
     main = "Distribution of Log NBA Player Salaries",
     xlab = "Natural Log of Annual Salary",
     ylab = "Number of Player-Seasons",
     col = "lightgray",
     border = "white")

#Total Minutes Played Distribution
hist(nba_data$TOTMP,
     breaks = 30,
     main = "Distribution of Total Minutes Played",
     xlab = "Total Minutes Played per Season",
     ylab = "Number of Player-Seasons",
     col = "lightgray",
     border = "white")

#Minutes per Game and Log Salary
plot(nba_data$MPG, nba_data$lnSalary,
     main = "Minutes per Game and Log Salary",
     xlab = "Minutes per Game",
     ylab = "Natural Log of Annual Salary",
     xlim = c(0, 45),
     ylim = c(7, 18),
     pch = 16,
     cex = 0.5,
     col = "gray")

#Residuals and Fitted Log Salary
plot(fitted(NBA_Combined_Model), resid(NBA_Combined_Model),
     main = "Residuals vs. Fitted Log Salary",
     xlab = "Fitted Log Salary",
     ylab = "Residuals",
     pch = 16,
     cex = 0.5,
     col = "gray")

abline(h = 0, col = "red", lty = 2)

#######################
# SAVE PAPER RESULTS #
#######################

#Sample Counts
Sample_Counts <- data.frame(
  Player_Seasons = nrow(nba_data),
  Unique_Players = length(unique(nba_data$PlayerID)),
  Drafted_Observations = nrow(Drafted_Players),
  Undrafted_Observations = nrow(Undrafted_Players),
  Multi_Team_Observations = sum(nba_data$TeamFE_Group == "MULTI"),
  Missing_Values = sum(is.na(nba_data))
)

write.csv(Sample_Counts,
          "NBA_Salary_Results/Sample_Counts.csv",
          row.names = FALSE)


#Age and Experience Correlation
write.csv(data.frame(Correlation = cor(nba_data$Age, nba_data$YearsExp)),
          "NBA_Salary_Results/Age_Experience_Correlation.csv",
          row.names = FALSE)


#Save Variance Inflation Factors
write.csv(vif(NBA_Control_Model),
          "NBA_Salary_Results/Control_VIF.csv")

write.csv(vif(NBA_Traditional_Model),
          "NBA_Salary_Results/Traditional_VIF.csv")

write.csv(vif(NBA_Advanced_Model),
          "NBA_Salary_Results/Advanced_VIF.csv")

write.csv(vif(NBA_Combined_Model),
          "NBA_Salary_Results/Combined_VIF.csv")

write.csv(vif(NBA_Selected_Combined_Model),
          "NBA_Salary_Results/Selected_Combined_VIF.csv")


#Save Breusch-Pagan Tests
Control_BP <- bptest(NBA_Control_Model)
Traditional_BP <- bptest(NBA_Traditional_Model)
Advanced_BP <- bptest(NBA_Advanced_Model)
Combined_BP <- bptest(NBA_Combined_Model)
Selected_Combined_BP <- bptest(NBA_Selected_Combined_Model)

Breusch_Pagan_Results <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced",
            "Combined", "Selected Combined"),
  
  Statistic = c(Control_BP$statistic,
                Traditional_BP$statistic,
                Advanced_BP$statistic,
                Combined_BP$statistic,
                Selected_Combined_BP$statistic),
  
  DF = c(Control_BP$parameter,
         Traditional_BP$parameter,
         Advanced_BP$parameter,
         Combined_BP$parameter,
         Selected_Combined_BP$parameter),
  
  P_Value = c(Control_BP$p.value,
              Traditional_BP$p.value,
              Advanced_BP$p.value,
              Combined_BP$p.value,
              Selected_Combined_BP$p.value)
)

write.csv(Breusch_Pagan_Results,
          "NBA_Salary_Results/Breusch_Pagan_Results.csv",
          row.names = FALSE)


################
# SAVE FIGURES #
################

#Salary Distribution - Figure 1
png("NBA_Salary_Results/Salary_Distribution.png",
    width = 1800, height = 1200, res = 200)

hist(nba_data$Salary / 1000000,
     breaks = seq(0, 60, by = 1),
     main = "Distribution of NBA Player Salaries",
     xlab = "Annual Salary ($ Millions)",
     ylab = "Number of Player-Seasons",
     xlim = c(0, 60),
     col = "lightgray",
     border = "white")

dev.off()


#Log Salary Distribution - Figure A1
png("NBA_Salary_Results/Log_Salary_Distribution.png",
    width = 1800, height = 1200, res = 200)

hist(nba_data$lnSalary,
     breaks = seq(7.5, 18, by = 0.5),
     main = "Distribution of Log NBA Player Salaries",
     xlab = "Natural Log of Annual Salary",
     ylab = "Number of Player-Seasons",
     col = "lightgray",
     border = "white")

dev.off()


#Total Minutes Played Distribution
png("NBA_Salary_Results/Total_Minutes_Distribution.png",
    width = 1800, height = 1200, res = 200)

hist(nba_data$TOTMP,
     breaks = 30,
     main = "Distribution of Total Minutes Played",
     xlab = "Total Minutes Played per Season",
     ylab = "Number of Player-Seasons",
     col = "lightgray",
     border = "white")

dev.off()


#Minutes per Game and Log Salary
png("NBA_Salary_Results/MPG_and_Log_Salary.png",
    width = 1800, height = 1200, res = 200)

plot(nba_data$MPG, nba_data$lnSalary,
     main = "Minutes per Game and Log Salary",
     xlab = "Minutes per Game",
     ylab = "Natural Log of Annual Salary",
     xlim = c(0, 45),
     ylim = c(7, 18),
     pch = 16,
     cex = 0.5,
     col = "gray")

dev.off()


#Residuals and Fitted Log Salary
png("NBA_Salary_Results/Residuals_vs_Fitted_Log_Salary.png",
    width = 1800, height = 1200, res = 200)

plot(fitted(NBA_Combined_Model), resid(NBA_Combined_Model),
     main = "Residuals vs. Fitted Log Salary",
     xlab = "Fitted Log Salary",
     ylab = "Residuals",
     pch = 16,
     cex = 0.5,
     col = "gray")

abline(h = 0, col = "red", lty = 2)

dev.off()
