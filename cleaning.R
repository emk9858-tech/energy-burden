# Data Cleaning
# ==================================================
# MONROE COUNTY ENERGY BURDEN DATA CLEANING 
# ==================================================

#Load Packages
library(tidyverse)
library(car)
library(skimr)
library(janitor)
library(ggplot2)
library(dplyr)
library(psych)
library(tibble)
library(broom)
library(modelsummary)
library(knitr)
library(kableExtra)
# ==================================================
# 1. IMPORT DATA
# ==================================================

ami150 <- read_csv("NY AMI Counties 2022.csv")

# ==================================================
# 2. TRANSFORM 
# ==================================================


ami150 <- ami150 %>%
  mutate(FIP = sprintf("%.0f", FIP))

monroe <- ami150 %>%
  filter(substr(FIP, 1, 5) == "36055")

# Check number of census tracts
nrow(monroe)



options(scipen = 999)




# ==================================================
# 3. INSPECT DATA
# ==================================================

glimpse(monroe)

names(monroe)

skim(monroe) 

summary(monroe$units)

# ==================================================
# 4. RENAME VARIABLE NAMES 
# ==================================================

#Lowercase
monroe_clean <- monroe %>%
  clean_names() 

# Clean the dataset 

monroe_clean <- monroe_clean %>%
  mutate(
    total_education =
      less_than_high_school +
      high_school +
      associates_or_some_college +
      bachelors_or_higher,
    
    pct_bachelors =
      (bachelors_or_higher / total_education) * 100
  )



#RACE VARIABLE 

monroe_clean <- monroe_clean %>%
  mutate(
    other_race =
      american_indian_and_alaska_native_alone +
      native_hawaiian_and_other_pacific_islander_alone +
      some_other_race_alone +
      two_or_more_races
  ) 



monroe_clean <- monroe_clean %>%
  mutate(
    total_population =
      white_alone_hispanic_or_latino +
      white_alone_not_hispanic_or_latino +
      black_or_african_american_alone +
      asian_alone +
      other_race,
    
    pct_white =
      white_alone_not_hispanic_or_latino /
      total_population * 100,
    
    pct_black =
      black_or_african_american_alone /
      total_population * 100,
    
    pct_hispanic_white =
      white_alone_hispanic_or_latino /
      total_population * 100,
    
    pct_asian =
      asian_alone /
      total_population * 100,
    
    pct_other =
      other_race /
      total_population * 100
  ) 


#Reconstruct income and energy costs

monroe_clean <- monroe_clean %>%
  mutate(
    hincp = hincp_units / hincp_units_2, 
    elep = elep_units / elep_units_2,
    gasp = gasp_units / gasp_units_2,
    fulp = fulp_units / fulp_units_2
  )

monroe_clean <- monroe_clean %>%
  mutate(
    hincp = ifelse(is.nan(hincp), NA, hincp),
    elep = ifelse(is.nan(elep), NA, elep),
    gasp = ifelse(is.nan(gasp), NA, gasp),
    fulp = ifelse(is.nan(fulp), NA, fulp)
  )


monroe_analysis <- monroe_clean %>% 
  select(frequency,ten,ten_ybl6,ten_bld, ten_hfl,pct_bachelors,pct_other, 
         pct_black,pct_hispanic_white, pct_asian, pct_bachelors, pct_white,
         hincp,elep,gasp,fulp)




# RENAME VARIABLES FOR READABILITY 

monroe_analysis <- monroe_clean %>%
  select(
    frequency,
    income_group = ami150,
    tenure = ten,
    building_age = ten_ybl6,
    building_type = ten_bld,
    heating = ten_hfl,
    
    bachelors_pct = pct_bachelors,
    other_race_pct = pct_other,
    black_pct = pct_black,
    hispanic_white_pct = pct_hispanic_white,
    asian_pct = pct_asian,
    white_pct = pct_white,
    
    income = hincp,
    electricity = elep,
    gas = gasp,
    other_fuel = fulp
  )

# ==================================================
# 5. CREATE FACTOR VARIABLES    
# ==================================================

# Building year category

monroe_analysis <- monroe_analysis %>%
  mutate(
    building_age = factor(
      building_age,
      levels = c(
        "OWNER BEFORE 1940",
        "RENTER BEFORE 1940",
        "OWNER 1940-59",
        "RENTER 1940-59",
        "OWNER 1960-79",
        "RENTER 1960-79",
        "OWNER 1980-99",
        "RENTER 1980-99",
        "OWNER 2000-19",
        "RENTER 2000-19",
        "OWNER 2020+",
        "RENTER 2020+"
      ),
      ordered = TRUE
    )
  )

monroe_analysis <- monroe_analysis %>% 
  mutate(
    building_age = case_when(
      grepl("BEFORE 1940", building_age) ~ "Before 1940",
      grepl("1940-59", building_age) ~ "1940-1959",
      grepl("1960-79", building_age) ~ "1960-1979",
      grepl("1980-99", building_age) ~ "1980-1999",
      grepl("2000-19", building_age) ~ "2000-2019",
      grepl("2020\\+", building_age) ~ "2020+",
      TRUE ~ NA_character_
    ),
    building_age = factor(
      building_age,
      levels = c(
        "Before 1940",
        "1940-1959",
        "1960-1979",
        "1980-1999",
        "2000-2019",
        "2020+"
      )
    )
  )

# AMI Levels 

monroe_analysis <- monroe_analysis %>%
  mutate(
    income_group = factor(
      income_group,
      levels = c(
        "0-30%",
        "30-60%",
        "60-80%",
        "80-100%",
        "100-150%",
        "150%+"
      ),
      labels = c(
        "Extremely Low Income",
        "Very Low Income",
        "Low Income",
        "Moderate Income",
        "Middle Income",
        "High Income"
      )
    )
  )

monroe_analysis <- monroe_analysis %>%
  mutate(
    housing_category = case_when(
      grepl("1 DETACHED", building_type) ~ "Single Family",
      grepl("1 ATTACHED", building_type) ~ "Attached Housing",
      grepl("2 UNIT|3-4 UNIT", building_type) ~ "Small Multifamily",
      grepl("5-9 UNIT|10-19 UNIT", building_type) ~ "Medium Multifamily",
      grepl("20-49 UNIT|50+ UNIT", building_type) ~ "Large Multifamily",
      grepl("MOBILE", building_type) ~ "Mobile Home",
      TRUE ~ "Other"
    )
  )

#Convert to Factor Variables 

monroe_analysis <- monroe_analysis %>%
  mutate(
    housing_category = factor(housing_category),
    heating = factor(heating),
    tenure = factor(tenure),
    building_age = factor(building_age), 
    building_type = factor(building_type)
  )


# ==================================================
# 6. INITIAL DATA INSPECTION
# ==================================================

# First 6 rows
head(monroe_analysis)

# First 10 rows
head(monroe_analysis, 10)

# Last 6 rows
tail(monroe_analysis)

summary(monroe_analysis)

# To check any missing values 
colSums(is.na(monroe_analysis))

# ==================================================
# 7. DATA CLEANING
# ==================================================

sum(duplicated(monroe_analysis))


# ==================================================
# 7. CREATE DEPENDENT VARIABLE
# ==================================================
# Replace missing energy expenditures with 0
monroe_analysis <- monroe_analysis %>%
  mutate(
    gas = ifelse(is.na(gas), 0, gas),
    electricity = ifelse(is.na(electricity), 0, electricity),
    other_fuel = ifelse(is.na(other_fuel), 0, other_fuel)
  )

# Recalculate energy burden
monroe_analysis <- monroe_analysis %>%
  mutate(
    energy_burden = ((electricity + gas + other_fuel) / income) * 100
  )

# Remove frequency less than 1 and income less than 5,000

monroe_analysis <- monroe_analysis %>%
  filter(
    frequency >= 1,
    !is.na(income),
    income >= 5000
  )
# Remove missing energy burden values
monroe_analysis <- monroe_analysis %>%
  filter(!is.na(energy_burden))

# Round continuous variables
monroe_analysis <- monroe_analysis %>%
  mutate(
    frequency = round(frequency, 1),
    income = round(income, 3),
    electricity = round(electricity, 3),
    gas = round(gas, 3),
    other_fuel = round(other_fuel, 3),
    energy_burden = round(energy_burden, 3)
  )

# Make sure that all variables processed correctly 

all_vars <- names(monroe_analysis) 

all_vars <- data.frame(
  Variable = names(monroe_analysis)
)

all_vars$values <- sapply(all_vars$Variable, function(var) {
  
  x <- monroe_analysis[[var]]
  
  if (is.factor(x) || is.character(x)) {
    paste(unique(na.omit(as.character(x))), collapse = "; ")
  } else {
    paste0(
      "[",
      min(x, na.rm = TRUE),
      ", ",
      max(x, na.rm = TRUE),
      "]"
    )
  }
}) 



