'
Data peparation, bivariate and multivariate analysis
Course: FU quants
Lab instructor: Karina Shyrokykh
Date: 6 March, 2026
Stockholm University
'

# To clean up the environment
rm(list = ls())

# Install packages required for TSCS analysis 
install.packages("readxl")
install.packages("tseries")
install.packages("lmtest")
install.packages("plm")
install.packages("Formula")
install.packages("arm")
install.packages("pcse")
install.packages("stargazer") 
install.packages("pastecs")
install.packages("dplyr")

library(readxl)
library(stargazer)
library(MASS)
library(tseries)
library(lmtest)
library(lme4)
library(plm)
library(Formula)
library(arm) 
library(tseries)
library (ggplot2)
library(dplyr)

#######################################################################
### Step 1. Loading data and cutting it 
#######################################################################

getwd()
data <- read_excel("/Users/kash7423/Desktop/SU teaching/2026/VT26/FU Quants/OLS/data/V-Dem-CY-Core-v8.xlsx")

df <- as.data.frame(data) # save the data as a data frame
head(df)

eu_ms <- c(
  "Austria","Belgium","Bulgaria","Croatia","Cyprus","Czech Republic",
  "Denmark","Estonia","Finland","France","Germany","Greece","Hungary",
  "Ireland","Italy","Latvia","Lithuania","Luxembourg","Malta",
  "Netherlands","Poland","Portugal","Romania","Slovakia","Slovenia",
  "Spain","Sweden"
)

vdem_eu_2017 <- df %>%
  filter(country_name %in% eu_ms & year == 2017)

head(vdem_eu_2017$country_name)
head(vdem_eu_2017$year)
head(vdem_eu_2017$v2xel_frefair)
head(vdem_eu_2017$v2x_delibdem)
head(vdem_eu_2017$v2x_egaldem)
head(vdem_eu_2017$v2x_gender)
head(vdem_eu_2017$v2x_rule)
head(vdem_eu_2017$v2x_pubcorr)


# country_name   : Country name
# year           : Observation year
# v2xel_frefair  : Free and fair elections index (extent to which elections are free from fraud, intimidation, and irregularities)
# v2x_delibdem   : Deliberative democracy index (extent to which political decisions are based on public reasoning and deliberation)
# v2x_egaldem    : Egalitarian democracy index (degree to which political power is distributed equally across social groups)
# v2x_gender     : Gender equality index (extent of women's political empowerment and equal participation)
# v2x_rule       : Rule of law index (extent to which laws are transparent, enforced, and applied equally)
# v2x_pubcorr    : Political corruption index (extent to which public officials engage in corruption)


selected <- c( "country_name","year","v2xel_frefair","v2x_delibdem", "v2x_egaldem",
               "v2x_gender","v2x_rule", "v2x_pubcorr")

my_data_subset <- vdem_eu_2017[selected]
head(my_data_subset)

# Export data in csv
install.packages("writexl")
library(writexl)
write_xlsx(my_data_subset, "vdem_eu_2017.xlsx")


# Run a linear model, regressing wage on the regressors
model_1 <- lm(v2xel_frefair ~ v2x_rule, my_data_subset)
summary(model_1)

model_2 <- lm(v2xel_frefair ~ v2x_rule + v2x_pubcorr, my_data_subset)
summary(model_2)

####################
# TASK 1: design your own model and call it model_3
# Select your own dependent and independent variables
####################

# Report the results in a table
stargazer::stargazer(
  model_1, 
  model_2, 
  type = "text",
  column.labels = c("Bivariate Model", "Multivariate Model"),
  dep.var.labels = "Dependent varibale: Free and Fair Elections",
  align = TRUE,
  digits = 3
)

# in a separate file changing the names of the variables
stargazer::stargazer(
  model_1, 
  model_2, 
  type = "text",
  column.labels = c("Bivariate Model", "Multivariate Model"),
  dep.var.labels = "Dependent varibale: Free and Fair Elections",
  covariate.labels = c(
    "Rule of law",
    "Political corruption"),
  align = TRUE,
  digits = 3,
  out = "Table 1.txt"
)

# Pearson's correlation coef (r)
cor(my_data_subset$v2x_rule, my_data_subset$v2x_pubcorr)


####################
# TASK 2: Now create a new table for your model_3
####################


# The End!
# Thank you!