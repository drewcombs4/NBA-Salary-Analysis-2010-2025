###################################################
### NBA Player Salaries: Econometrics Study       ###
### Model Specification Tests                     ###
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

#load packages
library(car)
library(sandwich)
library(lmtest)
library(readxl)

#load in the dataset
nba_data <- read_excel("NBA Player Stats + Advanced Stats and Salaries_2010-2025 Final.xlsx",
                       sheet = "Analysis Sample")

#Convert decimal ratios to percentages
nba_data[["TS%"]] <- nba_data[["TS%"]] * 100
nba_data[["3PAr"]] <- nba_data[["3PAr"]] * 100
nba_data$FTr <- nba_data$FTr * 100

#Create results directory if needed
if (!dir.exists("NBA_Salary_Results")) dir.create("NBA_Salary_Results")

#Check the dataset
print(dim(nba_data))
print(colnames(nba_data))
print(nrow(nba_data))
print(sum(is.na(nba_data)))

##############################
# ORIGINAL REGRESSION MODELS #
##############################

#Baseline Control Model
NBA_Control_Model <- lm(lnSalary ~ Age + YearsExp + DraftPosition + Undrafted + G + MPG + factor(Year) +
                          factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Model 1: Traditional
NBA_Traditional_Model <- lm(lnSalary ~ Age + YearsExp + DraftPosition + Undrafted + G + MPG + `2PM` + `3PM` +
                              FT + ORB + DRB + AST + STL + BLK + TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                            data = nba_data)

#Model 2: Advanced
NBA_Advanced_Model <- lm(lnSalary ~ Age + YearsExp + DraftPosition + Undrafted + G + MPG + PER + `TS%` +
                           `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` +
                           OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Model 3: Combined
NBA_Combined_Model <- lm(lnSalary ~ Age + YearsExp + DraftPosition + Undrafted + G + MPG + `2PM` + `3PM` +
                           FT + ORB + DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` +
                           `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                           factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

##########################################
# AGE AND EXPERIENCE SPECIFICATION TESTS #
##########################################

#Graph average log salary by years of NBA experience
Experience_Salary <- aggregate(lnSalary ~ YearsExp, data = nba_data, FUN = mean)

png("NBA_Salary_Results/Experience_and_Log_Salary.png",
    width = 1800, height = 1200, res = 200)
par(mar = c(5, 5, 4, 2))
plot(Experience_Salary$YearsExp, Experience_Salary$lnSalary,
     type = "b", pch = 16, lwd = 2,
     main = "Average Log Salary by Years of NBA Experience",
     xlab = "Years of NBA Experience",
     ylab = "Mean Natural Log of Salary")
dev.off()

#Check correlation between age and experience
cor(nba_data$Age, nba_data$YearsExp)

#Create quadratic experience variable
nba_data$YearsExpSquared <- nba_data$YearsExp^2

#Alternative 1: Age and quadratic experience
Age_Experience_Model <- lm(lnSalary ~ Age + YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + MPG +
                             factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 2: Quadratic experience without age
Experience_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + MPG +
                         factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 3: Age without experience
Age_Model <- lm(lnSalary ~ Age + DraftPosition + Undrafted + G + MPG + factor(Year) + factor(TeamFE_Group) +
                  factor(PositionFE5), data = nba_data)

#Create quadratic age variable
nba_data$AgeSquared <- nba_data$Age^2

#Alternative 4: Quadratic age without experience
Age_Quadratic_Model <- lm(lnSalary ~ Age + AgeSquared + DraftPosition + Undrafted + G + MPG + factor(Year) +
                            factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 5: Quadratic age and linear experience
Age_Quadratic_Experience_Model <- lm(lnSalary ~ Age + AgeSquared + YearsExp + DraftPosition + Undrafted + G +
                                       MPG + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Test significance of quadratic experience
linearHypothesis(Age_Experience_Model,
                 c("YearsExpSquared=0"),
                 vcov. = vcovHC(Age_Experience_Model, type = "HC1"))

#Test significance of age
linearHypothesis(Age_Experience_Model,
                 c("Age=0"),
                 vcov. = vcovHC(Age_Experience_Model, type = "HC1"))

#Test joint significance of experience
linearHypothesis(Age_Experience_Model,
                 c("YearsExp=0", "YearsExpSquared=0"),
                 vcov. = vcovHC(Age_Experience_Model, type = "HC1"))

#Traditional model with age and quadratic experience
Traditional_Age_Experience <- lm(lnSalary ~ Age + YearsExp + YearsExpSquared + DraftPosition + Undrafted + G +
                                   MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + factor(Year) + factor(TeamFE_Group) +
                                   factor(PositionFE5), data = nba_data)

#Traditional model without age
Traditional_Experience <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + MPG +
                               `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + factor(Year) + factor(TeamFE_Group) +
                               factor(PositionFE5), data = nba_data)

#Advanced model with age and quadratic experience
Advanced_Age_Experience <- lm(lnSalary ~ Age + YearsExp + YearsExpSquared + DraftPosition + Undrafted + G +
                                MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                                `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                              data = nba_data)

#Advanced model without age
Advanced_Experience <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + MPG + PER +
                            `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` +
                            `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Combined model with age and quadratic experience
Combined_Age_Experience <- lm(lnSalary ~ Age + YearsExp + YearsExpSquared + DraftPosition + Undrafted + G +
                                MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS +
                                DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM +
                                factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Combined model without age
Combined_Experience <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + MPG +
                            `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                            VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                            factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Test age in the traditional model
linearHypothesis(Traditional_Age_Experience,
                 c("Age=0"),
                 vcov. = vcovHC(Traditional_Age_Experience, type = "HC1"))

#Test age in the advanced model
linearHypothesis(Advanced_Age_Experience,
                 c("Age=0"),
                 vcov. = vcovHC(Advanced_Age_Experience, type = "HC1"))

#Test age in the combined model
linearHypothesis(Combined_Age_Experience,
                 c("Age=0"),
                 vcov. = vcovHC(Combined_Age_Experience, type = "HC1"))

#Compare models with and without age
Final_Age_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined"),
  
  With_Age = c(summary(Age_Experience_Model)$adj.r.squared, summary(Traditional_Age_Experience)$adj.r.squared,
               summary(Advanced_Age_Experience)$adj.r.squared, summary(Combined_Age_Experience)$adj.r.squared),
  
  Without_Age = c(summary(Experience_Model)$adj.r.squared, summary(Traditional_Experience)$adj.r.squared,
                  summary(Advanced_Experience)$adj.r.squared, summary(Combined_Experience)$adj.r.squared)
)

Final_Age_Comparison$Difference <- Final_Age_Comparison$With_Age -
  Final_Age_Comparison$Without_Age

print(Final_Age_Comparison)

write.csv(Final_Age_Comparison,
          "NBA_Salary_Results/Final_Age_Comparison.csv",
          row.names = FALSE)
Age_Alternatives_Comparison <- data.frame(
  Model = c("Original", "Age + quadratic experience", "Quadratic experience", "Age only", "Quadratic age",
            "Quadratic age + experience"),
  N = c(nrow(NBA_Control_Model$model), nrow(Age_Experience_Model$model), nrow(Experience_Model$model),
        nrow(Age_Model$model), nrow(Age_Quadratic_Model$model), nrow(Age_Quadratic_Experience_Model$model)),
  Adjusted_R2 = c(summary(NBA_Control_Model)$adj.r.squared, summary(Age_Experience_Model)$adj.r.squared,
                  summary(Experience_Model)$adj.r.squared, summary(Age_Model)$adj.r.squared,
                  summary(Age_Quadratic_Model)$adj.r.squared, summary(Age_Quadratic_Experience_Model)$adj.r.squared)
)
print(Age_Alternatives_Comparison)
write.csv(Age_Alternatives_Comparison, "NBA_Salary_Results/Age_Alternatives_Comparison.csv", row.names = FALSE)

print(coeftest(Age_Experience_Model, vcov. = vcovCL(Age_Experience_Model, cluster = nba_data$PlayerID, type = "HC1"))[c("Age", "YearsExp", "YearsExpSquared"), ])
print(coeftest(Experience_Model, vcov. = vcovCL(Experience_Model, cluster = nba_data$PlayerID, type = "HC1"))[c("YearsExp", "YearsExpSquared"), ])

####################################
# PLAYING TIME SPECIFICATION TESTS #
####################################

#Check correlation between games and minutes per game
cor(nba_data$G, nba_data$MPG)

#Create quadratic variables
nba_data$GSquared <- nba_data$G^2
nba_data$MPGSquared <- nba_data$MPG^2

#Alternative 1: Quadratic games played
Games_Quadratic_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + GSquared +
                              MPG + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 2: Quadratic minutes per game
MPG_Quadratic_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + MPG +
                            MPGSquared + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 3: Quadratic games and minutes per game
Playing_Time_Quadratic_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G +
                                     GSquared + MPG + MPGSquared + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                                     nba_data)

#Alternative 4: Remove games played
No_Games_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + MPG + factor(Year) +
                       factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 5: Remove minutes per game
No_MPG_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + factor(Year) +
                     factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 6: Remove games and minutes per game
No_Playing_Time_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + factor(Year) +
                              factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Test significance of quadratic games played
linearHypothesis(Playing_Time_Quadratic_Model,
                 c("GSquared=0"),
                 vcov. = vcovHC(Playing_Time_Quadratic_Model,
                                type = "HC1"))

#Test significance of quadratic minutes per game
linearHypothesis(Playing_Time_Quadratic_Model,
                 c("MPGSquared=0"),
                 vcov. = vcovHC(Playing_Time_Quadratic_Model,
                                type = "HC1"))

#Test joint significance of quadratic terms
linearHypothesis(Playing_Time_Quadratic_Model,
                 c("GSquared=0", "MPGSquared=0"),
                 vcov. = vcovHC(Playing_Time_Quadratic_Model,
                                type = "HC1"))

#Test joint significance of games played
linearHypothesis(Playing_Time_Quadratic_Model,
                 c("G=0", "GSquared=0"),
                 vcov. = vcovHC(Playing_Time_Quadratic_Model,
                                type = "HC1"))

#Test joint significance of minutes per game
linearHypothesis(Playing_Time_Quadratic_Model,
                 c("MPG=0", "MPGSquared=0"),
                 vcov. = vcovHC(Playing_Time_Quadratic_Model,
                                type = "HC1"))

#Test joint significance of all playing time variables
linearHypothesis(Playing_Time_Quadratic_Model,
                 c("G=0", "GSquared=0", "MPG=0", "MPGSquared=0"),
                 vcov. = vcovHC(Playing_Time_Quadratic_Model,
                                type = "HC1"))
#Compare playing time specifications
Playing_Time_Comparison <- data.frame(
  Model = c("Current", "Quadratic Games", "Quadratic MPG", "Quadratic Games and MPG", "No Games", "No MPG", "No
    Games or MPG"),
  
  R_Squared = c(summary(Experience_Model)$r.squared, summary(Games_Quadratic_Model)$r.squared,
                summary(MPG_Quadratic_Model)$r.squared, summary(Playing_Time_Quadratic_Model)$r.squared,
                summary(No_Games_Model)$r.squared, summary(No_MPG_Model)$r.squared, summary(No_Playing_Time_Model)$r.squared),
  
  Adjusted_R_Squared = c(summary(Experience_Model)$adj.r.squared, summary(Games_Quadratic_Model)$adj.r.squared,
                         summary(MPG_Quadratic_Model)$adj.r.squared, summary(Playing_Time_Quadratic_Model)$adj.r.squared,
                         summary(No_Games_Model)$adj.r.squared, summary(No_MPG_Model)$adj.r.squared,
                         summary(No_Playing_Time_Model)$adj.r.squared),
  
  Residual_SE = c(summary(Experience_Model)$sigma, summary(Games_Quadratic_Model)$sigma,
                  summary(MPG_Quadratic_Model)$sigma, summary(Playing_Time_Quadratic_Model)$sigma, summary(No_Games_Model)$sigma,
                  summary(No_MPG_Model)$sigma, summary(No_Playing_Time_Model)$sigma)
)

print(Playing_Time_Comparison)

write.csv(Playing_Time_Comparison,
          "NBA_Salary_Results/Playing_Time_Comparison.csv",
          row.names = FALSE)
########################################
# FINAL PLAYING TIME SPECIFICATION TESTS #
########################################

#Traditional model with quadratic playing time
Traditional_Quadratic <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + GSquared +
                              MPG + MPGSquared + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + factor(Year) +
                              factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Advanced model with quadratic playing time
Advanced_Quadratic <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + GSquared +
                           MPG + MPGSquared + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` +
                           `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                           factor(PositionFE5), data = nba_data)

#Combined model with quadratic playing time
Combined_Quadratic <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G + GSquared +
                           MPG + MPGSquared + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr +
                           `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM +
                           factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Traditional model
linearHypothesis(Traditional_Quadratic,
                 c("GSquared=0", "MPGSquared=0"),
                 vcov. = vcovHC(Traditional_Quadratic, type = "HC1"))

#Advanced model
linearHypothesis(Advanced_Quadratic,
                 c("GSquared=0", "MPGSquared=0"),
                 vcov. = vcovHC(Advanced_Quadratic, type = "HC1"))

#Combined model
linearHypothesis(Combined_Quadratic,
                 c("GSquared=0", "MPGSquared=0"),
                 vcov. = vcovHC(Combined_Quadratic, type = "HC1"))

#Test games played in combined model
linearHypothesis(Combined_Quadratic,
                 c("G=0", "GSquared=0"),
                 vcov. = vcovHC(Combined_Quadratic, type = "HC1"))

#Test minutes per game in combined model
linearHypothesis(Combined_Quadratic,
                 c("MPG=0", "MPGSquared=0"),
                 vcov. = vcovHC(Combined_Quadratic, type = "HC1"))
Final_Playing_Time_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined"),
  
  Linear = c(summary(Experience_Model)$adj.r.squared, summary(Traditional_Experience)$adj.r.squared,
             summary(Advanced_Experience)$adj.r.squared, summary(Combined_Experience)$adj.r.squared),
  
  Quadratic = c(summary(Playing_Time_Quadratic_Model)$adj.r.squared, summary(Traditional_Quadratic)$adj.r.squared,
                summary(Advanced_Quadratic)$adj.r.squared, summary(Combined_Quadratic)$adj.r.squared)
)

Final_Playing_Time_Comparison$Difference <-
  Final_Playing_Time_Comparison$Quadratic -
  Final_Playing_Time_Comparison$Linear

print(Final_Playing_Time_Comparison)

write.csv(Final_Playing_Time_Comparison,
          "NBA_Salary_Results/Final_Playing_Time_Comparison.csv",
          row.names = FALSE)
#################################
# PLAYING TIME INTERACTION TEST #
#################################

#Create interaction variable
nba_data$G_MPG <- nba_data$G * nba_data$MPG

#Quadratic playing time with interaction
Playing_Time_Interaction_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + G +
                                       GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                                       nba_data)

#Total minutes alternative
Total_Minutes_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + Undrafted + TOTMP +
                            factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare adjusted R-squared
summary(Playing_Time_Quadratic_Model)$adj.r.squared
summary(Playing_Time_Interaction_Model)$adj.r.squared
summary(Total_Minutes_Model)$adj.r.squared
linearHypothesis(Playing_Time_Interaction_Model,
                 c("G_MPG=0"),
                 vcov. = vcovHC(
                   Playing_Time_Interaction_Model,
                   type = "HC1"))
######################################
# DRAFT POSITION SPECIFICATION TESTS #
######################################

#Graph the first-year NBA rookie salary scale for 2024-2025
#Source: NBA (2024), CBA 101, Exhibit A, p. 28 (100% scale amounts)
#https://cms.nba.com/wp-content/uploads/sites/4/2024/11/2024-25-CBA-101.pdf#page=32
Rookie_Scale <- data.frame(
  DraftPosition = 1:30,
  Salary = c(10474200, 9371400, 8415800, 7587600, 6871100,
             6240600, 5697000, 5219100, 4797400, 4557600,
             4329600, 4113300, 3907500, 3712400, 3526500,
             3350300, 3182600, 3023700, 2887500, 2771800,
             2661000, 2554700, 2452600, 2354600, 2260100,
             2185300, 2122200, 2109000, 2093900, 2078600)
)

png("NBA_Salary_Results/Rookie_Salary_Scale_2024_2025.png",
    width = 1800, height = 1200, res = 200)
plot(Rookie_Scale$DraftPosition, Rookie_Scale$Salary / 1000000,
     type = "b", pch = 16, lwd = 2,
     main = "2024-2025 NBA Rookie Salary Scale by Draft Position",
     xlab = "Overall Draft Pick",
     ylab = "First-Year Scale Salary ($ Millions)",
     xaxt = "n")
axis(1, at = c(1, 5, 10, 15, 20, 25, 30))
dev.off()

#Check minimum draft position
min(nba_data$DraftPosition)

#Create natural log of draft position
nba_data$lnDraftPosition <- log(nba_data$DraftPosition)

#Alternative 1: Logarithmic draft position
Log_Draft_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G + GSquared +
                        MPG + MPGSquared + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Alternative 2: Quadratic draft position
nba_data$DraftPositionSquared <- nba_data$DraftPosition^2

Quadratic_Draft_Model <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                            data = nba_data)

#Test significance of quadratic draft position
linearHypothesis(Quadratic_Draft_Model,
                 c("DraftPositionSquared=0"),
                 vcov. = vcovHC(Quadratic_Draft_Model, type = "HC1"))

#Compare draft position specifications
Draft_Comparison <- data.frame(
  Model = c("Linear Draft Position", "Log Draft Position", "Quadratic Draft Position"),
  
  R_Squared = c(summary(Playing_Time_Quadratic_Model)$r.squared, summary(Log_Draft_Model)$r.squared,
                summary(Quadratic_Draft_Model)$r.squared),
  
  Adjusted_R_Squared = c( summary(Playing_Time_Quadratic_Model)$adj.r.squared,
                          summary(Log_Draft_Model)$adj.r.squared, summary(Quadratic_Draft_Model)$adj.r.squared),
  
  Residual_SE = c(summary(Playing_Time_Quadratic_Model)$sigma, summary(Log_Draft_Model)$sigma,
                  summary(Quadratic_Draft_Model)$sigma)
)

print(Draft_Comparison)

write.csv(Draft_Comparison,
          "NBA_Salary_Results/Draft_Comparison.csv",
          row.names = FALSE)

#########################################
# DRAFT POSITION ACROSS ALL FOUR MODELS #
#########################################

#Logarithmic draft position in the performance models
Traditional_Log_Draft <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G +
                              GSquared + MPG + MPGSquared + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + factor(Year) +
                              factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Log_Draft <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G + GSquared +
                           MPG + MPGSquared + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` +
                           `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                           factor(PositionFE5), data = nba_data)

Combined_Log_Draft <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G + GSquared +
                           MPG + MPGSquared + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr +
                           `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM +
                           DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Quadratic draft position in the performance models
Traditional_Quadratic_Draft <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                    DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + `2PM` + `3PM` + FT + ORB + DRB +
                                    AST + STL + BLK + TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Quadratic_Draft <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                 Undrafted + G + GSquared + MPG + MPGSquared + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP +
                                 `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                                 factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Combined_Quadratic_Draft <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                 Undrafted + G + GSquared + MPG + MPGSquared + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV +
                                 PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` +
                                 `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                                 nba_data)

#Test significance of quadratic draft position
linearHypothesis(Traditional_Quadratic_Draft,
                 c("DraftPositionSquared=0"),
                 vcov. = vcovHC(Traditional_Quadratic_Draft, type = "HC1"))

linearHypothesis(Advanced_Quadratic_Draft,
                 c("DraftPositionSquared=0"),
                 vcov. = vcovHC(Advanced_Quadratic_Draft, type = "HC1"))

linearHypothesis(Combined_Quadratic_Draft,
                 c("DraftPositionSquared=0"),
                 vcov. = vcovHC(Combined_Quadratic_Draft, type = "HC1"))

#Compare draft position specifications across all four models
All_Draft_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined"),
  
  Linear = c( summary(Playing_Time_Quadratic_Model)$adj.r.squared, summary(Traditional_Quadratic)$adj.r.squared,
              summary(Advanced_Quadratic)$adj.r.squared, summary(Combined_Quadratic)$adj.r.squared),
  
  Logarithmic = c( summary(Log_Draft_Model)$adj.r.squared, summary(Traditional_Log_Draft)$adj.r.squared,
                   summary(Advanced_Log_Draft)$adj.r.squared, summary(Combined_Log_Draft)$adj.r.squared),
  
  Quadratic = c( summary(Quadratic_Draft_Model)$adj.r.squared, summary(Traditional_Quadratic_Draft)$adj.r.squared,
                 summary(Advanced_Quadratic_Draft)$adj.r.squared, summary(Combined_Quadratic_Draft)$adj.r.squared)
)

print(All_Draft_Comparison)

write.csv(All_Draft_Comparison,
          "NBA_Salary_Results/All_Draft_Comparison.csv",
          row.names = FALSE)

###################################################
# PLAYING TIME INTERACTION ACROSS ALL FOUR MODELS #
###################################################

#Use logarithmic draft position provisionally for this comparison
Control_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G + GSquared +
                            MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Traditional_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G +
                                GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV +
                                factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G +
                             GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` +
                             `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                             factor(PositionFE5), data = nba_data)

Combined_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + G +
                             GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + TOV + PER +
                             `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` +
                             `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Test significance of the playing time interaction
linearHypothesis(Control_Interaction,
                 c("G_MPG=0"),
                 vcov. = vcovHC(Control_Interaction, type = "HC1"))

linearHypothesis(Traditional_Interaction,
                 c("G_MPG=0"),
                 vcov. = vcovHC(Traditional_Interaction, type = "HC1"))

linearHypothesis(Advanced_Interaction,
                 c("G_MPG=0"),
                 vcov. = vcovHC(Advanced_Interaction, type = "HC1"))

linearHypothesis(Combined_Interaction,
                 c("G_MPG=0"),
                 vcov. = vcovHC(Combined_Interaction, type = "HC1"))

#Compare models with and without the playing time interaction
Interaction_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined"),
  
  Without_Interaction = c( summary(Log_Draft_Model)$adj.r.squared, summary(Traditional_Log_Draft)$adj.r.squared,
                           summary(Advanced_Log_Draft)$adj.r.squared, summary(Combined_Log_Draft)$adj.r.squared),
  
  With_Interaction = c( summary(Control_Interaction)$adj.r.squared, summary(Traditional_Interaction)$adj.r.squared,
                        summary(Advanced_Interaction)$adj.r.squared, summary(Combined_Interaction)$adj.r.squared)
)

Interaction_Comparison$Difference <-
  Interaction_Comparison$With_Interaction -
  Interaction_Comparison$Without_Interaction

print(Interaction_Comparison)

write.csv(Interaction_Comparison,
          "NBA_Salary_Results/Interaction_Comparison.csv",
          row.names = FALSE)

################################
# QUADRATIC TOTAL MINUTES TEST #
################################

#Create quadratic total minutes variable
nba_data$TOTMPSquared <- nba_data$TOTMP^2

#Linear total minutes with logarithmic draft position
Linear_Total_Minutes <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + TOTMP +
                             factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Quadratic total minutes with logarithmic draft position
Quadratic_Total_Minutes <- lm(lnSalary ~ YearsExp + YearsExpSquared + lnDraftPosition + Undrafted + TOTMP +
                                TOTMPSquared + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Test significance of quadratic total minutes
linearHypothesis(Quadratic_Total_Minutes,
                 c("TOTMPSquared=0"),
                 vcov. = vcovHC(Quadratic_Total_Minutes, type = "HC1"))

#Compare playing time specifications using the same draft control
Total_Minutes_Comparison <- data.frame(
  Model = c("Linear Total Minutes", "Quadratic Total Minutes", "Quadratic Games and MPG", "Quadratic Games and MPG
    with Interaction"),
  
  R_Squared = c( summary(Linear_Total_Minutes)$r.squared, summary(Quadratic_Total_Minutes)$r.squared,
                 summary(Log_Draft_Model)$r.squared, summary(Control_Interaction)$r.squared),
  
  Adjusted_R_Squared = c( summary(Linear_Total_Minutes)$adj.r.squared,
                          summary(Quadratic_Total_Minutes)$adj.r.squared, summary(Log_Draft_Model)$adj.r.squared,
                          summary(Control_Interaction)$adj.r.squared),
  
  Residual_SE = c( summary(Linear_Total_Minutes)$sigma, summary(Quadratic_Total_Minutes)$sigma,
                   summary(Log_Draft_Model)$sigma, summary(Control_Interaction)$sigma)
)

print(Total_Minutes_Comparison)

write.csv(Total_Minutes_Comparison,
          "NBA_Salary_Results/Total_Minutes_Comparison.csv",
          row.names = FALSE)

################################################
# QUADRATIC DRAFT AND PLAYING TIME INTERACTION #
################################################

#Use a common quadratic draft specification. Preserve earlier linear and log tests.
#Cluster by PlayerID to account for repeated observations.
#These specifications are candidates, not causal models.

Control_Quadratic_Draft_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                            DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) +
                                            factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

linearHypothesis(Control_Quadratic_Draft_Interaction, c("G_MPG=0"),
                 vcov. = vcovCL(Control_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))
linearHypothesis(Control_Quadratic_Draft_Interaction, c("DraftPositionSquared=0"),
                 vcov. = vcovCL(Control_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))

Traditional_Quadratic_Draft_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                                DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                                DRB + AST + STL + BLK + TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                                                nba_data)

linearHypothesis(Traditional_Quadratic_Draft_Interaction, c("G_MPG=0"),
                 vcov. = vcovCL(Traditional_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))
linearHypothesis(Traditional_Quadratic_Draft_Interaction, c("DraftPositionSquared=0"),
                 vcov. = vcovCL(Traditional_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))

Advanced_Quadratic_Draft_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                             DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr +
                                             `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM +
                                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

linearHypothesis(Advanced_Quadratic_Draft_Interaction, c("G_MPG=0"),
                 vcov. = vcovCL(Advanced_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))
linearHypothesis(Advanced_Quadratic_Draft_Interaction, c("DraftPositionSquared=0"),
                 vcov. = vcovCL(Advanced_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))

Combined_Quadratic_Draft_Interaction <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition +
                                             DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                             DRB + AST + STL + BLK + TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` +
                                             `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                                             factor(PositionFE5), data = nba_data)

linearHypothesis(Combined_Quadratic_Draft_Interaction, c("G_MPG=0"),
                 vcov. = vcovCL(Combined_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))
linearHypothesis(Combined_Quadratic_Draft_Interaction, c("DraftPositionSquared=0"),
                 vcov. = vcovCL(Combined_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))

Quadratic_Draft_Interaction_Comparison <- data.frame(
  Model = c("Control", "Traditional", "Advanced", "Combined"),
  N = c(nrow(Control_Quadratic_Draft_Interaction$model), nrow(Traditional_Quadratic_Draft_Interaction$model),
        nrow(Advanced_Quadratic_Draft_Interaction$model), nrow(Combined_Quadratic_Draft_Interaction$model)),
  Adjusted_R2 = c(summary(Control_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Traditional_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Advanced_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Combined_Quadratic_Draft_Interaction)$adj.r.squared)
)
print(Quadratic_Draft_Interaction_Comparison)
write.csv(Quadratic_Draft_Interaction_Comparison, "NBA_Salary_Results/Quadratic_Draft_Interaction_Comparison.csv", row.names = FALSE)

##############################################
# TRADITIONAL STATISTICS SPECIFICATION TESTS #
##############################################

cor(nba_data[, c("2PM", "2PA", "3PM", "3PA", "FT", "FTA")])

Traditional_With_Attempts <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                  Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                                  TOV + `2PA` + `3PA` + FTA + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                                  nba_data)

Traditional_With_Points <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PTS + ORB + DRB + AST + STL + BLK + TOV +
                                factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Traditional_Specification_Comparison <- data.frame(
  Model = c("Made shots", "Made and attempted shots", "Points"),
  N = c(nrow(Traditional_Quadratic_Draft_Interaction$model), nrow(Traditional_With_Attempts$model),
        nrow(Traditional_With_Points$model)),
  Adjusted_R2 = c(summary(Traditional_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Traditional_With_Attempts)$adj.r.squared, summary(Traditional_With_Points)$adj.r.squared)
)
print(Traditional_Specification_Comparison)
write.csv(Traditional_Specification_Comparison, "NBA_Salary_Results/Traditional_Specification_Comparison.csv", row.names = FALSE)

#Compare shooting multicollinearity
print(vif(Traditional_With_Attempts)[c("`2PM`", "`2PA`", "`3PM`", "`3PA`", "FT", "FTA"), "GVIF"])
print(vif(Traditional_Quadratic_Draft_Interaction)[c("`2PM`", "`3PM`", "FT"), "GVIF"])

###########################################
# ADVANCED STATISTICS SPECIFICATION TESTS #
###########################################

cor(nba_data[, c("PER", "OWS", "DWS", "VORP", "WS/48", "OBPM", "DBPM")])

Advanced_Without_PER <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP +
                             `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Without_OWS <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + DWS + VORP +
                             `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Without_DWS <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + VORP +
                             `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Without_VORP <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                              `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                              factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Without_WS48 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                              VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM + DBPM + factor(Year) +
                              factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Advanced_Reduced <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                         Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` +
                         `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                         factor(PositionFE5), data = nba_data)

Advanced_Removal_Comparison <- data.frame(
  Model = c("Full", "Without PER", "Without OWS", "Without DWS", "Without VORP", "Without WS/48", "Without PER, VORP
    and WS/48"),
  N = c(nrow(Advanced_Quadratic_Draft_Interaction$model), nrow(Advanced_Without_PER$model),
        nrow(Advanced_Without_OWS$model), nrow(Advanced_Without_DWS$model), nrow(Advanced_Without_VORP$model),
        nrow(Advanced_Without_WS48$model), nrow(Advanced_Reduced$model)),
  Adjusted_R2 = c(summary(Advanced_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Advanced_Without_PER)$adj.r.squared, summary(Advanced_Without_OWS)$adj.r.squared,
                  summary(Advanced_Without_DWS)$adj.r.squared, summary(Advanced_Without_VORP)$adj.r.squared,
                  summary(Advanced_Without_WS48)$adj.r.squared, summary(Advanced_Reduced)$adj.r.squared)
)
print(Advanced_Removal_Comparison)
write.csv(Advanced_Removal_Comparison, "NBA_Salary_Results/Advanced_Removal_Comparison.csv", row.names = FALSE)

Combined_Without_PER <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` +
                             `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                             nba_data)

Combined_Without_OWS <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` +
                             `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                             nba_data)

Combined_Without_DWS <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` +
                             `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                             nba_data)

Combined_Without_VORP <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                              TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` +
                              `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                              nba_data)

Combined_Without_WS48 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                              TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                              `BLK%` + `TOV%` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                              nba_data)

Combined_Reduced <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                         Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                         TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` +
                         OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Combined_Removal_Comparison <- data.frame(
  Model = c("Full", "Without PER", "Without OWS", "Without DWS", "Without VORP", "Without WS/48", "Without PER, VORP
    and WS/48"),
  N = c(nrow(Combined_Quadratic_Draft_Interaction$model), nrow(Combined_Without_PER$model),
        nrow(Combined_Without_OWS$model), nrow(Combined_Without_DWS$model), nrow(Combined_Without_VORP$model),
        nrow(Combined_Without_WS48$model), nrow(Combined_Reduced$model)),
  Adjusted_R2 = c(summary(Combined_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Combined_Without_PER)$adj.r.squared, summary(Combined_Without_OWS)$adj.r.squared,
                  summary(Combined_Without_DWS)$adj.r.squared, summary(Combined_Without_VORP)$adj.r.squared,
                  summary(Combined_Without_WS48)$adj.r.squared, summary(Combined_Reduced)$adj.r.squared)
)
print(Combined_Removal_Comparison)
write.csv(Combined_Removal_Comparison, "NBA_Salary_Results/Combined_Removal_Comparison.csv", row.names = FALSE)

###############################################
# TRADITIONAL AND ADVANCED SUBSTITUTION TESTS #
###############################################

#Compare the overlapping advanced metrics before selecting Model 4.
print(vif(Advanced_Quadratic_Draft_Interaction)[c("PER", "OWS", "DWS", "VORP", "`WS/48`", "OBPM", "DBPM"), "GVIF"])
print(vif(Advanced_Reduced))
print(vif(Combined_Quadratic_Draft_Interaction))
print(vif(Combined_Reduced))

#Use the reduced combined model as the common starting point.
#For each paired skill, compare both, traditional only, advanced only, and neither.
#Review coefficient stability, VIF and model fit before selecting variables.
cor(nba_data[, c("ORB", "ORB%", "DRB", "DRB%", "AST", "AST%",
                 "STL", "STL%", "BLK", "BLK%", "TOV", "TOV%")])

ORB_Traditional_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

ORB_Advanced_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + DRB + AST + STL + BLK + TOV +
                          `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                          DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

ORB_Neither <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared + Undrafted +
                    G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + DRB + AST + STL + BLK + TOV + `TS%` +
                    `3PAr` + FTr + `USG%` + OWS + DWS + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM + DBPM +
                    factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare coefficients and VIFs for the two ORB measures.
print(coeftest(Combined_Reduced, vcov. = vcovCL(Combined_Reduced, cluster = nba_data$PlayerID, type = "HC1"))[c("ORB", "`ORB%`"), ])
print(coeftest(ORB_Traditional_Only, vcov. = vcovCL(ORB_Traditional_Only, cluster = nba_data$PlayerID, type = "HC1"))["ORB", ])
print(coeftest(ORB_Advanced_Only, vcov. = vcovCL(ORB_Advanced_Only, cluster = nba_data$PlayerID, type = "HC1"))["`ORB%`", ])
print(vif(Combined_Reduced)[c("ORB", "`ORB%`"), "GVIF"])

ORB_Substitution_Comparison <- data.frame(
  Model = c("Both", "Traditional", "Advanced", "Neither"),
  N = c(nrow(Combined_Reduced$model), nrow(ORB_Traditional_Only$model), nrow(ORB_Advanced_Only$model),
        nrow(ORB_Neither$model)),
  Adjusted_R2 = c(summary(Combined_Reduced)$adj.r.squared, summary(ORB_Traditional_Only)$adj.r.squared,
                  summary(ORB_Advanced_Only)$adj.r.squared, summary(ORB_Neither)$adj.r.squared)
)
print(ORB_Substitution_Comparison)
write.csv(ORB_Substitution_Comparison, "NBA_Salary_Results/ORB_Substitution_Comparison.csv", row.names = FALSE)

DRB_Traditional_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

DRB_Advanced_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + AST + STL + BLK + TOV +
                          `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                          DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

DRB_Neither <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared + Undrafted +
                    G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + AST + STL + BLK + TOV + `TS%` +
                    `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM + DBPM +
                    factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare coefficients and VIFs for the two DRB measures.
print(coeftest(Combined_Reduced, vcov. = vcovCL(Combined_Reduced, cluster = nba_data$PlayerID, type = "HC1"))[c("DRB", "`DRB%`"), ])
print(coeftest(DRB_Traditional_Only, vcov. = vcovCL(DRB_Traditional_Only, cluster = nba_data$PlayerID, type = "HC1"))["DRB", ])
print(coeftest(DRB_Advanced_Only, vcov. = vcovCL(DRB_Advanced_Only, cluster = nba_data$PlayerID, type = "HC1"))["`DRB%`", ])
print(vif(Combined_Reduced)[c("DRB", "`DRB%`"), "GVIF"])

DRB_Substitution_Comparison <- data.frame(
  Model = c("Both", "Traditional", "Advanced", "Neither"),
  N = c(nrow(Combined_Reduced$model), nrow(DRB_Traditional_Only$model), nrow(DRB_Advanced_Only$model),
        nrow(DRB_Neither$model)),
  Adjusted_R2 = c(summary(Combined_Reduced)$adj.r.squared, summary(DRB_Traditional_Only)$adj.r.squared,
                  summary(DRB_Advanced_Only)$adj.r.squared, summary(DRB_Neither)$adj.r.squared)
)
print(DRB_Substitution_Comparison)
write.csv(DRB_Substitution_Comparison, "NBA_Salary_Results/DRB_Substitution_Comparison.csv", row.names = FALSE)

AST_Traditional_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

AST_Advanced_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + STL + BLK + TOV +
                          `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                          DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

AST_Neither <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared + Undrafted +
                    G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + STL + BLK + TOV + `TS%` +
                    `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `STL%` + `BLK%` + `TOV%` + OBPM + DBPM +
                    factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare coefficients and VIFs for the two AST measures.
print(coeftest(Combined_Reduced, vcov. = vcovCL(Combined_Reduced, cluster = nba_data$PlayerID, type = "HC1"))[c("AST", "`AST%`"), ])
print(coeftest(AST_Traditional_Only, vcov. = vcovCL(AST_Traditional_Only, cluster = nba_data$PlayerID, type = "HC1"))["AST", ])
print(coeftest(AST_Advanced_Only, vcov. = vcovCL(AST_Advanced_Only, cluster = nba_data$PlayerID, type = "HC1"))["`AST%`", ])
print(vif(Combined_Reduced)[c("AST", "`AST%`"), "GVIF"])

AST_Substitution_Comparison <- data.frame(
  Model = c("Both", "Traditional", "Advanced", "Neither"),
  N = c(nrow(Combined_Reduced$model), nrow(AST_Traditional_Only$model), nrow(AST_Advanced_Only$model),
        nrow(AST_Neither$model)),
  Adjusted_R2 = c(summary(Combined_Reduced)$adj.r.squared, summary(AST_Traditional_Only)$adj.r.squared,
                  summary(AST_Advanced_Only)$adj.r.squared, summary(AST_Neither)$adj.r.squared)
)
print(AST_Substitution_Comparison)
write.csv(AST_Substitution_Comparison, "NBA_Salary_Results/AST_Substitution_Comparison.csv", row.names = FALSE)

STL_Traditional_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `BLK%` + `TOV%` + OBPM +
                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

STL_Advanced_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + BLK + TOV +
                          `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                          DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

STL_Neither <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared + Undrafted +
                    G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + BLK + TOV + `TS%` +
                    `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `BLK%` + `TOV%` + OBPM + DBPM +
                    factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare coefficients and VIFs for the two STL measures.
print(coeftest(Combined_Reduced, vcov. = vcovCL(Combined_Reduced, cluster = nba_data$PlayerID, type = "HC1"))[c("STL", "`STL%`"), ])
print(coeftest(STL_Traditional_Only, vcov. = vcovCL(STL_Traditional_Only, cluster = nba_data$PlayerID, type = "HC1"))["STL", ])
print(coeftest(STL_Advanced_Only, vcov. = vcovCL(STL_Advanced_Only, cluster = nba_data$PlayerID, type = "HC1"))["`STL%`", ])
print(vif(Combined_Reduced)[c("STL", "`STL%`"), "GVIF"])

STL_Substitution_Comparison <- data.frame(
  Model = c("Both", "Traditional", "Advanced", "Neither"),
  N = c(nrow(Combined_Reduced$model), nrow(STL_Traditional_Only$model), nrow(STL_Advanced_Only$model),
        nrow(STL_Neither$model)),
  Adjusted_R2 = c(summary(Combined_Reduced)$adj.r.squared, summary(STL_Traditional_Only)$adj.r.squared,
                  summary(STL_Advanced_Only)$adj.r.squared, summary(STL_Neither)$adj.r.squared)
)
print(STL_Substitution_Comparison)
write.csv(STL_Substitution_Comparison, "NBA_Salary_Results/STL_Substitution_Comparison.csv", row.names = FALSE)

BLK_Traditional_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `TOV%` + OBPM +
                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

BLK_Advanced_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + TOV +
                          `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                          DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

BLK_Neither <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared + Undrafted +
                    G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + TOV + `TS%` +
                    `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `TOV%` + OBPM + DBPM +
                    factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare coefficients and VIFs for the two BLK measures.
print(coeftest(Combined_Reduced, vcov. = vcovCL(Combined_Reduced, cluster = nba_data$PlayerID, type = "HC1"))[c("BLK", "`BLK%`"), ])
print(coeftest(BLK_Traditional_Only, vcov. = vcovCL(BLK_Traditional_Only, cluster = nba_data$PlayerID, type = "HC1"))["BLK", ])
print(coeftest(BLK_Advanced_Only, vcov. = vcovCL(BLK_Advanced_Only, cluster = nba_data$PlayerID, type = "HC1"))["`BLK%`", ])
print(vif(Combined_Reduced)[c("BLK", "`BLK%`"), "GVIF"])

BLK_Substitution_Comparison <- data.frame(
  Model = c("Both", "Traditional", "Advanced", "Neither"),
  N = c(nrow(Combined_Reduced$model), nrow(BLK_Traditional_Only$model), nrow(BLK_Advanced_Only$model),
        nrow(BLK_Neither$model)),
  Adjusted_R2 = c(summary(Combined_Reduced)$adj.r.squared, summary(BLK_Traditional_Only)$adj.r.squared,
                  summary(BLK_Advanced_Only)$adj.r.squared, summary(BLK_Neither)$adj.r.squared)
)
print(BLK_Substitution_Comparison)
write.csv(BLK_Substitution_Comparison, "NBA_Salary_Results/BLK_Substitution_Comparison.csv", row.names = FALSE)

TOV_Traditional_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + OBPM +
                             DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

TOV_Advanced_Only <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                          Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                          `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + OBPM +
                          DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

TOV_Neither <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared + Undrafted +
                    G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK + `TS%` +
                    `3PAr` + FTr + `USG%` + OWS + DWS + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + OBPM + DBPM +
                    factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Compare coefficients and VIFs for the two TOV measures.
print(coeftest(Combined_Reduced, vcov. = vcovCL(Combined_Reduced, cluster = nba_data$PlayerID, type = "HC1"))[c("TOV", "`TOV%`"), ])
print(coeftest(TOV_Traditional_Only, vcov. = vcovCL(TOV_Traditional_Only, cluster = nba_data$PlayerID, type = "HC1"))["TOV", ])
print(coeftest(TOV_Advanced_Only, vcov. = vcovCL(TOV_Advanced_Only, cluster = nba_data$PlayerID, type = "HC1"))["`TOV%`", ])
print(vif(Combined_Reduced)[c("TOV", "`TOV%`"), "GVIF"])

TOV_Substitution_Comparison <- data.frame(
  Model = c("Both", "Traditional", "Advanced", "Neither"),
  N = c(nrow(Combined_Reduced$model), nrow(TOV_Traditional_Only$model), nrow(TOV_Advanced_Only$model),
        nrow(TOV_Neither$model)),
  Adjusted_R2 = c(summary(Combined_Reduced)$adj.r.squared, summary(TOV_Traditional_Only)$adj.r.squared,
                  summary(TOV_Advanced_Only)$adj.r.squared, summary(TOV_Neither)$adj.r.squared)
)
print(TOV_Substitution_Comparison)
write.csv(TOV_Substitution_Comparison, "NBA_Salary_Results/TOV_Substitution_Comparison.csv", row.names = FALSE)

#############################################################
# COLLECTIVE SUBSTITUTIONS AND SELECTED COMBINED CANDIDATES #
#############################################################

Selected_Candidate_1 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                             factor(PositionFE5), data = nba_data)

Selected_Candidate_2 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + `ORB%` + `DRB%` + `AST%` +
                             `STL%` + `BLK%` + `TOV%` + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Selected_Candidate_3 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + `TS%` + `3PAr` + FTr + `USG%` +
                             OWS + DWS + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Selected_Candidate_4 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + `STL%` +
                             BLK + `TOV%` + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + OBPM + DBPM + factor(Year) +
                             factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

Selected_Candidate_5 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + `STL%` +
                             BLK + `TOV%` + `TS%` + OWS + DWS + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) +
                             factor(PositionFE5), data = nba_data)

Selected_Candidate_6 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + `STL%` +
                             BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                           data = nba_data)

Selected_Candidate_7 <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                             TOV + `TS%` + `USG%` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                             nba_data)

Selected_Combined_Comparison <- data.frame(
  Model = c("Full combined", "Reduced combined", "All traditional counterparts", "All advanced counterparts",
            "Neither counterpart", "Mixed counterparts", "Mixed without USG and shot rates", "Mixed VORP instead of win
    shares", "Earlier selected combined"),
  N = c(nrow(Combined_Quadratic_Draft_Interaction$model), nrow(Combined_Reduced$model),
        nrow(Selected_Candidate_1$model), nrow(Selected_Candidate_2$model), nrow(Selected_Candidate_3$model),
        nrow(Selected_Candidate_4$model), nrow(Selected_Candidate_5$model), nrow(Selected_Candidate_6$model),
        nrow(Selected_Candidate_7$model)),
  Adjusted_R2 = c(summary(Combined_Quadratic_Draft_Interaction)$adj.r.squared,
                  summary(Combined_Reduced)$adj.r.squared, summary(Selected_Candidate_1)$adj.r.squared,
                  summary(Selected_Candidate_2)$adj.r.squared, summary(Selected_Candidate_3)$adj.r.squared,
                  summary(Selected_Candidate_4)$adj.r.squared, summary(Selected_Candidate_5)$adj.r.squared,
                  summary(Selected_Candidate_6)$adj.r.squared, summary(Selected_Candidate_7)$adj.r.squared)
)
print(Selected_Combined_Comparison)
write.csv(Selected_Combined_Comparison, "NBA_Salary_Results/Selected_Combined_Comparison.csv", row.names = FALSE)

###########################
# FINAL MODEL 4 SELECTION #
###########################

#Compare the same mixed traditional/advanced core with alternative impact measures.
#Candidates 5 and 6 already use OWS/DWS and VORP, respectively.
Selected_No_Impact <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                           Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + `STL%` +
                           BLK + `TOV%` + `TS%` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data =
                           nba_data)

Selected_All_Impact <- lm(lnSalary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                            Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + `STL%` +
                            BLK + `TOV%` + `TS%` + OBPM + DBPM + OWS + DWS + VORP + factor(Year) + factor(TeamFE_Group) +
                            factor(PositionFE5), data = nba_data)

Final_Impact_Comparison <- data.frame(
  Model = c("VORP", "OWS and DWS", "No VORP or win shares", "VORP and win shares"),
  N = c(nrow(Selected_Candidate_6$model), nrow(Selected_Candidate_5$model), nrow(Selected_No_Impact$model),
        nrow(Selected_All_Impact$model)),
  R_Squared = c(summary(Selected_Candidate_6)$r.squared, summary(Selected_Candidate_5)$r.squared,
                summary(Selected_No_Impact)$r.squared, summary(Selected_All_Impact)$r.squared),
  Adjusted_R2 = c(summary(Selected_Candidate_6)$adj.r.squared, summary(Selected_Candidate_5)$adj.r.squared,
                  summary(Selected_No_Impact)$adj.r.squared, summary(Selected_All_Impact)$adj.r.squared),
  Residual_SE = c(summary(Selected_Candidate_6)$sigma, summary(Selected_Candidate_5)$sigma,
                  summary(Selected_No_Impact)$sigma, summary(Selected_All_Impact)$sigma)
)
print(Final_Impact_Comparison)
write.csv(Final_Impact_Comparison, "NBA_Salary_Results/Final_Impact_Comparison.csv", row.names = FALSE)

#Performance-variable VIFs and player-clustered coefficients
print(vif(Selected_Candidate_6)[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "VORP"), "GVIF"])
print(coeftest(Selected_Candidate_6, vcov. = vcovCL(Selected_Candidate_6, cluster = nba_data$PlayerID, type = "HC1"))[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "VORP"), ])

print(vif(Selected_Candidate_5)[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "OWS", "DWS"), "GVIF"])
print(coeftest(Selected_Candidate_5, vcov. = vcovCL(Selected_Candidate_5, cluster = nba_data$PlayerID, type = "HC1"))[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "OWS", "DWS"), ])

print(vif(Selected_No_Impact)[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM"), "GVIF"])
print(coeftest(Selected_No_Impact, vcov. = vcovCL(Selected_No_Impact, cluster = nba_data$PlayerID, type = "HC1"))[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM"), ])

print(vif(Selected_All_Impact)[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "OWS", "DWS", "VORP"), "GVIF"])
print(coeftest(Selected_All_Impact, vcov. = vcovCL(Selected_All_Impact, cluster = nba_data$PlayerID, type = "HC1"))[c("`2PM`", "`3PM`", "FT", "ORB", "DRB", "AST", "`STL%`", "BLK", "`TOV%`", "`TS%`", "OBPM", "DBPM", "OWS", "DWS", "VORP"), ])

#Test whether the full combined model contains additional information.
Selected_Omitted_Test <- linearHypothesis(Combined_Quadratic_Draft_Interaction,
                                          c("STL = 0", "TOV = 0", "PER = 0", "`3PAr` = 0", "FTr = 0", "`USG%` = 0", "OWS = 0", "DWS = 0", "`ORB%` = 0", "`DRB%` = 0", "`AST%` = 0", "`BLK%` = 0", "`WS/48` = 0"),
                                          vcov. = vcovCL(Combined_Quadratic_Draft_Interaction, cluster = nba_data$PlayerID, type = "HC1"))
print(Selected_Omitted_Test)
write.csv(Selected_Omitted_Test, "NBA_Salary_Results/Specification_Selected_Omitted_Test.csv")
#Model 4 is a parsimonious exploratory specification, not a replacement for Model 3.
#The 13-variable VORP candidate balances fit and multicollinearity; negative
#conditional coefficients do not establish negative causal effects.
Final_Control_Model <- Control_Quadratic_Draft_Interaction

Final_Traditional_Model <- Traditional_Quadratic_Draft_Interaction

Final_Advanced_Model <- Advanced_Quadratic_Draft_Interaction

Final_Combined_Model <- Combined_Quadratic_Draft_Interaction

Final_Selected_Combined_Model <- Selected_Candidate_6

Specification_Five_Model_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(Final_Control_Model$model), nrow(Final_Traditional_Model$model), nrow(Final_Advanced_Model$model),
        nrow(Final_Combined_Model$model), nrow(Final_Selected_Combined_Model$model)),
  R_Squared = c(summary(Final_Control_Model)$r.squared, summary(Final_Traditional_Model)$r.squared,
                summary(Final_Advanced_Model)$r.squared, summary(Final_Combined_Model)$r.squared,
                summary(Final_Selected_Combined_Model)$r.squared),
  Adjusted_R2 = c(summary(Final_Control_Model)$adj.r.squared, summary(Final_Traditional_Model)$adj.r.squared,
                  summary(Final_Advanced_Model)$adj.r.squared, summary(Final_Combined_Model)$adj.r.squared,
                  summary(Final_Selected_Combined_Model)$adj.r.squared),
  Residual_SE = c(summary(Final_Control_Model)$sigma, summary(Final_Traditional_Model)$sigma,
                  summary(Final_Advanced_Model)$sigma, summary(Final_Combined_Model)$sigma,
                  summary(Final_Selected_Combined_Model)$sigma)
)
print(Specification_Five_Model_Comparison)
write.csv(Specification_Five_Model_Comparison, "NBA_Salary_Results/Specification_Five_Model_Comparison.csv", row.names = FALSE)

###################################################
# SALARY LEVEL ROBUSTNESS CHECK
# Run after NBA_Salary_Analysis.R in the same R session.
# Same observations, controls, fixed effects, and performance variables.
# Only the dependent variable changes from lnSalary to Salary.
###################################################

#Controls Only
Salary_Control_Model <- lm(Salary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                             Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + factor(Year) + factor(TeamFE_Group) +
                             factor(PositionFE5), data = nba_data)

#Traditional
Salary_Traditional_Model <- lm(Salary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                                 Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                                 TOV + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Advanced
Salary_Advanced_Model <- lm(Salary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS +
                              VORP + `ORB%` + `DRB%` + `AST%` + `STL%` + `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) +
                              factor(TeamFE_Group) + factor(PositionFE5), data = nba_data)

#Combined
Salary_Combined_Model <- lm(Salary ~ YearsExp + YearsExpSquared + DraftPosition + DraftPositionSquared +
                              Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB + DRB + AST + STL + BLK +
                              TOV + PER + `TS%` + `3PAr` + FTr + `USG%` + OWS + DWS + VORP + `ORB%` + `DRB%` + `AST%` + `STL%` +
                              `BLK%` + `TOV%` + `WS/48` + OBPM + DBPM + factor(Year) + factor(TeamFE_Group) + factor(PositionFE5),
                            data = nba_data)

#Selected Combined
Salary_Selected_Combined_Model <- lm(Salary ~ YearsExp + YearsExpSquared + DraftPosition +
                                       DraftPositionSquared + Undrafted + G + GSquared + MPG + MPGSquared + G_MPG + `2PM` + `3PM` + FT + ORB +
                                       DRB + AST + `STL%` + BLK + `TOV%` + `TS%` + OBPM + DBPM + VORP + factor(Year) + factor(TeamFE_Group) +
                                       factor(PositionFE5), data = nba_data)

Salary_Level_Comparison <- data.frame(
  Model = c("Controls Only", "Traditional", "Advanced", "Combined", "Selected Combined"),
  N = c(nrow(Salary_Control_Model$model), nrow(Salary_Traditional_Model$model), nrow(Salary_Advanced_Model$model),
        nrow(Salary_Combined_Model$model), nrow(Salary_Selected_Combined_Model$model)),
  R_Squared = c(summary(Salary_Control_Model)$r.squared, summary(Salary_Traditional_Model)$r.squared,
                summary(Salary_Advanced_Model)$r.squared, summary(Salary_Combined_Model)$r.squared,
                summary(Salary_Selected_Combined_Model)$r.squared),
  Adjusted_R2 = c(summary(Salary_Control_Model)$adj.r.squared, summary(Salary_Traditional_Model)$adj.r.squared,
                  summary(Salary_Advanced_Model)$adj.r.squared, summary(Salary_Combined_Model)$adj.r.squared,
                  summary(Salary_Selected_Combined_Model)$adj.r.squared),
  Residual_SE = c(summary(Salary_Control_Model)$sigma, summary(Salary_Traditional_Model)$sigma,
                  summary(Salary_Advanced_Model)$sigma, summary(Salary_Combined_Model)$sigma,
                  summary(Salary_Selected_Combined_Model)$sigma)
)
Salary_Level_Comparison$Negative_Fitted <- c(sum(fitted(Salary_Control_Model) < 0),
                                             sum(fitted(Salary_Traditional_Model) < 0),
                                             sum(fitted(Salary_Advanced_Model) < 0),
                                             sum(fitted(Salary_Combined_Model) < 0),
                                             sum(fitted(Salary_Selected_Combined_Model) < 0))
print(Salary_Level_Comparison)
write.csv(Salary_Level_Comparison, "NBA_Salary_Results/Salary_Level_Comparison.csv", row.names = FALSE)


#Compare coefficients using the same player-clustered standard errors
coeftest(Salary_Control_Model,
         vcov. = vcovCL(Salary_Control_Model, cluster = nba_data$PlayerID, type = "HC1"))

coeftest(Salary_Traditional_Model,
         vcov. = vcovCL(Salary_Traditional_Model, cluster = nba_data$PlayerID, type = "HC1"))

coeftest(Salary_Advanced_Model,
         vcov. = vcovCL(Salary_Advanced_Model, cluster = nba_data$PlayerID, type = "HC1"))

coeftest(Salary_Combined_Model,
         vcov. = vcovCL(Salary_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))

coeftest(Salary_Selected_Combined_Model,
         vcov. = vcovCL(Salary_Selected_Combined_Model, cluster = nba_data$PlayerID, type = "HC1"))

#Sensitivity tests and final inference are in NBA_Salary_Analysis.R.