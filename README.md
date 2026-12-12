# The Explanatory Power of Traditional and Advanced Statistics in Determining NBA Player Salaries

### An Analysis of NBA Player Performance and Compensation from 2010–2025

Andrew Combs  
Temple University | Independent Study  
Professor James M. Kelly  
December 2026

## Overview

This study examines whether adding advanced statistics to traditional statistics provides additional explanatory power when determining NBA player salaries from 2010–2025. I compare five multiple linear regression models to determine how much explanatory power traditional and advanced statistics provide individually and when combined.

## Data

The original dataset was collected from Kaggle and contained traditional box score statistics and NBA player salary information. I collected additional player statistics, years of NBA experience, and draft information using Basketball-Reference and NBA.com.

The final sample includes 7,275 player-season observations for 1,655 individual NBA players across sixteen NBA seasons.

## Methodology

I use multiple linear regression with the natural logarithm of NBA player salary as my dependent variable. I compare five regression models:

Model 0: Baseline Control Model

Model 1: Traditional Statistics Model

Model 2: Advanced Statistics Model

Model 3: Full Combined Model

Model 4: Selected Combined Model

All five models include the same control variables and year, team, and position fixed effects, with standard errors clustered by player.

I use adjusted R-squared as my primary measure of model fit because the models have different numbers of independent variables. I also conduct specification tests to account for multicollinearity and sensitivity tests to determine whether my findings change depending on which players are included in the sample or how player salary is measured.

## Findings

When comparing my main regression models, I found that the traditional statistics model had a slightly higher adjusted R-squared (0.6496) than the advanced statistics model (0.6492).

The full combined model had the highest adjusted R-squared (0.6533) of the five regression models. However, adding all 17 advanced statistics to the traditional statistics model only increased adjusted R-squared by roughly 0.0036.

After removing 13 of the 26 performance statistics from the full combined model, I was able to reduce multicollinearity while maintaining a similar level of explanatory power.

Although the traditional statistics model performed slightly better when using the full sample, the advanced statistics model performed better when I restricted the sample based on total minutes played or NBA experience.

These findings show that adding advanced statistics to traditional statistics provides additional explanatory power, although the increase is small and the explanatory power of each group of statistics can differ depending on which players are included in the sample.

## Repository Contents

NBA player salary and performance dataset

R script used to conduct the statistical analysis

R script used to conduct model specification tests

Descriptive statistics

Regression model results

Model specification tests

Regression diagnostics

Sensitivity analysis

Figures generated in R

Software

R, RStudio, and Microsoft Excel

R packages: car, sandwich, lmtest, and readxl.
