# -------------------------------------------------------------------------------------------
# QM3 final: 
# 2025/6/11
# -------------------------------------------------------------------------------------------

#Preparation
library(dplyr)
library(tidyverse)
library(stargazer)
library(lfe)
library(fixest)
library(haven)
library(modelsummary)
library(ggplot2)
library(gridExtra)

# working directory
setwd("C:/Users/jasmi/Desktop/GPS 2025 Spring/QM3/Final Data Exercise 2025")

#load the data
load("traffic_fat.Rda")

###————————————————————————
#PART 1: Background check and Research Setup
###_________________________
tf <- mutate(traffic_fat)

#variable check
summary(tf)

#make the outcome variable
tf$fat_rate <- (tf$totfat / tf$totpop) * 100000

# Quick summary to check
summary(tf$fat_rate)

# Check treatment variable timing
table(tf$intlck1, tf$year)
table(tf$admin, tf$year)
table(tf$bac08, tf$year)

# Plot raw trends (optional but good idea!)
ggplot(tf, aes(x = year, y = fat_rate, group = state, color = as.factor(admin))) +
  geom_line(alpha = 0.4) +
  labs(title = "Traffic Fatality Rate by Year and Interlock Law Status",
       y = "Fatalities per 100,000", x = "Year")


# Define treatment timing: admin law adoption per state
tf <- tf %>%
  group_by(state) %>%
  mutate(treated = max(admin, na.rm = TRUE),
         treat_year = ifelse(treated == 1, min(year[admin == 1]), NA),
         leadlag = ifelse(!is.na(treat_year), year - treat_year, NA),
         post = ifelse(!is.na(treat_year), year >= treat_year, 0),
         did = treated * post,
         treat_group = ifelse(treated == 1, "Treated (ALS Law)", "Control"))

###————————————————————————
#PART 2: data visualization
###_________________________

# Group by treatment status and year for visualization
admin_treat_avg <- tf %>%
  group_by(year, admin) %>%
  summarise(avg_fatality = mean(fat_rate, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(admin = ifelse(admin == 1, "Treated (ALS Law)", "Control"))

# Plot average fatality rates over time
ggplot(admin_treat_avg, aes(x = year, y = avg_fatality, color = admin)) +
  geom_smooth(method = "loess", se = FALSE, span = 0.3, size = 1.2) +
  labs(
    title = "Figure 1: Loess-Smoothed Fatality Rates by ALS Law Adoption (1983–2012)",
    x = "Year",
    y = "Traffic Fatalities per 100,000 Population",
    color = "Group"
  ) +
  theme_minimal(base_size = 13)

###————————————————————————
#PART 3: regression model
###_________________________
#Run DiD Regression: Without Controls
model_basic <- lm(fat_rate ~ treated + post + did, data = tf)
summary(model_basic)

# Run DiD Regression: With State and Year Fixed Effects
model_fe <- feols(fat_rate ~ did | state + year, data = tf, vcov = "cluster")
summary(model_fe)

# Run DiD Regression: With Controls (optional, more robust)
model_controls <- feols(fat_rate ~ did +
                          pcinc + vcrimerte + urbdense + rurdense | state + year, data = tf, vcov = "cluster")
summary(model_controls)

#table
# Create a named list of your models
models_list <- list(
  "Basic DiD (No FE)" = model_basic,
  "DiD with State & Year FE" = model_fe,
  "DiD + Controls + FE" = model_controls
)

# Output a publication-ready regression table
modelsummary(models_list,
             estimate  = "{estimate}{stars} ({std.error})",  # Estimates with SEs and stars
             statistic = NULL,  # Show only std. errors in parentheses
             title     = "Table: Effect of Administrative License Revocation on Traffic Fatality Rate",
             coef_rename = c(
               "did"       = "Treatment (DiD)",
               "pcinc"     = "Per Capita Income",
               "vcrimerte" = "Violent Crime Rate",
               "urbdense"  = "Urban Road Density",
               "rurdense"  = "Rural Road Density"
             ),
             stars     = TRUE,
             gof_omit  = "IC|Log|F|RMSE|AIC|BIC|R2 Adj",
             notes = c(
               "Standard errors clustered at the state level, shown in parentheses.",
               "All models use state and year fixed effects except the basic model.",
               "*** p<0.01, ** p<0.05, * p<0.1"
             ))

###————————————————————————
#PART 4: event survey
###_________________________
# Convert leadlag to a factor, excluding the baseline year -1
tf$leadlag_f <- factor(tf$leadlag)
tf$leadlag_f <- relevel(tf$leadlag_f, ref = "-1")  # reference category is -1 (pre-treatment)

# Run the event study regression with state and year fixed effects
event_model <- feols(fat_rate ~ i(leadlag_f) | state + year, 
                     data = tf, 
                     vcov = "cluster")

# Summarize coefficients
event_coefs <- broom::tidy(event_model, conf.int = TRUE) %>%
  filter(grepl("leadlag_f::", term)) %>%
  mutate(
    event_time = as.numeric(gsub("leadlag_f::", "", term)),
    significance = ifelse(p.value < 0.05, "Significant", "Not Significant")
  )

# Plot the event study
ggplot(event_coefs, aes(x = event_time, y = estimate)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +  # treatment point
  geom_point(aes(color = significance), size = 2) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high, color = significance), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dotted") +
  scale_color_manual(values = c("Significant" = "blue", "Not Significant" = "gray")) +
  labs(title = "Event Study: Dynamic Effects of DUI Law on Fatality Rate",
       x = "Event Time (Years Before and After Treatment)",
       y = "Estimate (Fatality Rate Change)",
       color = "p < 0.05") +
  theme_minimal()