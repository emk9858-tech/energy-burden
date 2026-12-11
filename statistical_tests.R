## Statistical Tests ### 

#### Descriptive Statistics #### 
energy_table <- data.frame(
  Variable = c(
    "Energy Burden (%)",
    "Electricity",
    "Gas",
    "Other Fuel"
  ),
  
  Mean = c(
    mean(monroe_analysis$energy_burden, na.rm = TRUE),
    mean(monroe_analysis$electricity, na.rm = TRUE),
    mean(monroe_analysis$gas, na.rm = TRUE),
    mean(monroe_analysis$other_fuel, na.rm = TRUE)
  ),
  
  SD = c(
    sd(monroe_analysis$energy_burden, na.rm = TRUE),
    sd(monroe_analysis$electricity, na.rm = TRUE),
    sd(monroe_analysis$gas, na.rm = TRUE),
    sd(monroe_analysis$other_fuel, na.rm = TRUE)
  ),
  
  Min = c(
    min(monroe_analysis$energy_burden, na.rm = TRUE),
    min(monroe_analysis$electricity, na.rm = TRUE),
    min(monroe_analysis$gas, na.rm = TRUE),
    min(monroe_analysis$other_fuel, na.rm = TRUE)
  ),
  
  Max = c(
    max(monroe_analysis$energy_burden, na.rm = TRUE),
    max(monroe_analysis$electricity, na.rm = TRUE),
    max(monroe_analysis$gas, na.rm = TRUE),
    max(monroe_analysis$other_fuel, na.rm = TRUE)
  )
)

knitr::kable(
  energy_table,
  caption = "Energy Burden and Energy Expenditures",
  digits = 2,
  booktabs = TRUE
) 

edu_race_table <- data.frame(
  Variable = c(
    
    "Bachelor's (%)",
    "Other Race (%)",
    "Black (%)",
    "Hispanic White (%)",
    "Asian (%)",
    "White (%)"
  ),
  
  Mean = c(
    mean(monroe_analysis$bachelors_pct, na.rm = TRUE),
    mean(monroe_analysis$other_race_pct, na.rm = TRUE),
    mean(monroe_analysis$black_pct, na.rm = TRUE),
    mean(monroe_analysis$hispanic_white_pct, na.rm = TRUE),
    mean(monroe_analysis$asian_pct, na.rm = TRUE),
    mean(monroe_analysis$white_pct, na.rm = TRUE)
  ),
  
  SD = c(
    sd(monroe_analysis$bachelors_pct, na.rm = TRUE),
    sd(monroe_analysis$other_race_pct, na.rm = TRUE),
    sd(monroe_analysis$black_pct, na.rm = TRUE),
    sd(monroe_analysis$hispanic_white_pct, na.rm = TRUE),
    sd(monroe_analysis$asian_pct, na.rm = TRUE),
    sd(monroe_analysis$white_pct, na.rm = TRUE)
  ),
  
  Min = c(
    min(monroe_analysis$bachelors_pct, na.rm = TRUE),
    min(monroe_analysis$other_race_pct, na.rm = TRUE),
    min(monroe_analysis$black_pct, na.rm = TRUE),
    min(monroe_analysis$hispanic_white_pct, na.rm = TRUE),
    min(monroe_analysis$asian_pct, na.rm = TRUE),
    min(monroe_analysis$white_pct, na.rm = TRUE)
  ),
  
  Max = c(
    max(monroe_analysis$bachelors_pct, na.rm = TRUE),
    max(monroe_analysis$other_race_pct, na.rm = TRUE),
    max(monroe_analysis$black_pct, na.rm = TRUE),
    max(monroe_analysis$hispanic_white_pct, na.rm = TRUE),
    max(monroe_analysis$asian_pct, na.rm = TRUE),
    max(monroe_analysis$white_pct, na.rm = TRUE)
  )
)

knitr::kable(
  edu_race_table,
  caption = "Race and Education Characteristics",
  digits = 2,
  booktabs = TRUE
)

ggplot(
  monroe_analysis,
  aes(
    x = housing_category,
    y = energy_burden,
    fill = tenure
  )
) +
  geom_boxplot(position = position_dodge2(preserve = "single")) +
  scale_x_discrete(
    labels = c(
      "Attached Housing" = "Attached\n(1 attached unit)",
      "Single Family" = "Single family\n(1 detached unit)",
      "Small Multifamily" = "Small multifamily\n(2–4 units)",
      "Medium Multifamily" = "Medium multifamily\n(5–19 units)",
      "Large Multifamily" = "Large multifamily\n(20+ units)",
      "Mobile Home" = "Mobile home",
      "Other" = "Other"
    )
  ) +
  scale_fill_manual(
    values = c(
      "OWN" = "#0072F0",
      "REN" = "#E69F00"
    ),
    labels = c(
      "OWN" = "Owner",
      "REN" = "Renter"
    )
  ) +
  coord_cartesian(ylim = c(0, 40)) +
  labs(
    title = "Energy Burden by Housing Category and Tenure",
    x = "Housing Category",
    y = "Energy Burden (%)",
    fill = "Tenure"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) 

 

#### T-Test #### 

ttest <- t.test(energy_burden ~ tenure, data = monroe_analysis)

ttest_table <- data.frame(
  `t Statistic` = round(ttest$statistic, 3),
  `df` = round(ttest$parameter, 2),
  `p Value` = round(ttest$p.value, 3),
  `Mean (Owners)` = round(ttest$estimate[1], 3),
  `Mean (Renters)` = round(ttest$estimate[2], 3),
  check.names = FALSE
)

knitr::kable(
  ttest_table,
  caption = "Energy Burden Comparison Between Owners and Renters",
  digits = 4,
  booktabs = TRUE
) 

### Multiple Linear Regression #### 

mlr_model <- lm(
  energy_burden ~
    bachelors_pct +
    black_pct +
    asian_pct +
    other_race_pct +
    tenure +
    housing_category +
    heating +
    building_age,
  data = monroe_analysis
)

modelsummary(
  mlr_model,
  coef_map = c(
    "bachelors_pct" = "Bachelor's (%)",
    "black_pct" = "Black (%)",
    "other_race_pct" = "Other Race (%)"
  ),
  stars = TRUE,
  title = "Significant Predictors of Energy Burden"
) 


# Model Fit 

model_fit <- data.frame(
  R2 = summary(mlr_model)$r.squared,
  Adjusted_R2 = summary(mlr_model)$adj.r.squared,
  F_Statistic = summary(mlr_model)$fstatistic[1],
  DF1 = summary(mlr_model)$fstatistic[2],
  DF2 = summary(mlr_model)$fstatistic[3]
)

knitr::kable(
  model_fit,
  caption = "Multiple Linear Regression Model Fit",
  digits = 3,
  booktabs = TRUE
)


# Model Normality 

qqnorm(residuals(mlr_model),
       main = "Normal Q-Q Plot of Regression Residuals")
qqline(residuals(mlr_model), col = "red", lwd = 2)