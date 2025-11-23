# -----------------------
# University of California, San Diego
# School of Global Policy and Strategy
# Applied Data Analysis and Statistical Decision Making (Quantitative Methods 3)
# HW 1
# Updated: 2025-04-25
# -----------------------

# Set the Working Directory
setwd("C:/Users/jasmi/Desktop/GPS 2025 Spring/QM3/HW1")

# Load packages 
library(fixest)
library(stargazer)
library(multcomp)
library(tidyverse)   # for data manipulation and visualization
library(gtsummary)   # for professional summary tables
library(binsreg)     # for binned scatterplots
library(haven)
library(marginaleffects)

# Load data
load("loanapplications.Rda")
data_frame <- loanapplications

# -----------------------
# Question 1 - Continuous Dependant Variable:
# -----------------------
## 1a ##
#1a.  First test for the significance of community-level variables on loan amounts by testing whether loanamt is related to the following three variables:
# Census tract income is greater than the MSA median
#	Census tract vacancy rate is greater than the MSA median.
#	Minority population over 30%

#view
view(loanapplications)
summary(loanapplications$mi)
summary(loanapplications$vr)
summary(loanapplications$min30)


## Running simple versions

model_mi <- 
  feols(loanamt ~ mi, data = data_frame,vcov = "HC1")
model_vr <- 
  feols(loanamt ~ vr, data = data_frame,vcov = "HC1")
model_min30 <- 
  feols(loanamt ~ min30, data = data_frame,vcov = "HC1")

a_table <- 
  rbind(
summary(model_mi, vcov = "HC1")$coeftable[2,], 
summary(model_vr, vcov = "HC1")$coeftable[2,],
summary(model_min30, vcov = "HC1")$coeftable[2,])
# summary()$coeftable will print the estimate, SE, t stat, and p-value
# adjust row/col names
colnames(a_table) <- c("Estimate", "Std. Error", "t value", "P>|stat|") 
rownames(a_table) <- c("Income > median", "Vacancy rate > median", "Minority pop > 30%") 
a_table


## 1b ##
#1b. Next test for whether the individual–level characteristics 
#(married, number of dependents, and years employed in line of work) are significant in determining loan amounts.  

model_married <- 
  feols(loanamt ~ married, data = data_frame,vcov = "HC1")
model_dep <- 
  feols(loanamt ~ dep, data = data_frame,vcov = "HC1")
model_emp <- 
  feols(loanamt ~ emp, data = data_frame,vcov = "HC1")

b_table <- 
  rbind(
    summary(model_married, vcov = "HC1")$coeftable[2,], 
    summary(model_dep, vcov = "HC1")$coeftable[2,],
    summary(model_emp, vcov = "HC1")$coeftable[2,])
# summary()$coeftable will print the estimate, SE, t stat, and p-value
# adjust row/col names
colnames(b_table) <- c("Estimate", "Std. Error", "t value", "P>|stat|") 
rownames(b_table) <- c("married", "#dependents", "year employed") 
b_table


## 1c ##
#1c.  Now run a regression including all six control variables, and perform a test for 
#whether the group of regional variables or the group of individual-specific variables are jointly more significant.  

model_all <- 
  feols(loanamt ~ mi + vr + min30 + married + dep + emp, data = data_frame,vcov = "HC1")

#Test of Significance
test_region <- glht(model_all, linfct = c("mi=0","vr=0","min30=0"))
summary(test_region)

test_indiv <- glht(model_all, linfct = c("married = 0", "dep = 0", "emp = 0"))
summary(test_indiv)


### 1d ###
#1d. We are interested in seeing whether marriage has different financial repercussions on the net worth of an individual 
#for men versus for women.  Please address this question empirically, explaining in simple English what every coefficient in your regression tells you.  

# Run regression with interaction term
model_d <- feols(netw ~ married + male + married * male, data = data_frame, vcov = "HC1")
model_d

# -----------------------
# Question 2 - Binary Dependant Variable:
# -----------------------
### 2a ###
#2a. Use normal OLS (uncorrected standard errors) to explain the probability of a loan being accepted (‘approve’), 
#controlling for the anticipated housing expense of the applicant (‘hexp’), and the number of units on the property (‘units’).

#clean data
data_frame <- data_frame %>% drop_na(unit)

model1 <- lm(approve ~ hexp + unit, data = data_frame)
model2 <- lm(approve ~ hexp + unit + price, data = data_frame)

# Summarize all models
stargazer(
  model1, model2,
  type = "text",
  title = "Regression Table of probability of a loan being accepted",
  align = TRUE,
  dep.var.labels = "approve",
  covariate.labels = c("propose housing expense",
                       "number of units in property",
                       "purchase price"),
  omit.stat = c("f", "ser"),
  notes = "Dependent variable is approve.",
  out = "regression_table_2a.txt"
)


### 2b ###
model_probit_mfx_1 <- 
  probitmfx(approve ~ hexp + unit, 
    data_frame,
    robust = TRUE
  ) 
model_probit_mfx_1
model_probit_mfx_2 <- 
  probitmfx(approve ~ hexp + unit + price, 
    data_frame,
    robust = TRUE
  ) 
model_probit_mfx_2

### 2c ###
model_2c <-
  feols(
    approve ~ hexp + unit + price + pubrec, 
    data_frame, vcov = "HC1")
model_2c

model_probit_mfx_3 <- 
  probitmfx(approve ~ hexp + unit + price + pubrec, 
            data_frame,
            robust = TRUE
  ) 
model_probit_mfx_3
#？？？#

### 2d ###
#running regression model
model_probit <- 
  feglm(
    approve ~ hexp + unit + price + pubrec, 
    data_frame,
    family = binomial(link = "probit"))
    
model_logit <- 
  feglm(
    approve ~ hexp + unit + price + pubrec, 
    data_frame,
    family = binomial(link = "logit"))

#rerun
model_LPM_2d <-
  feols(
    approve ~ hexp + unit + price + pubrec, 
    data_frame)

model_probit_2d <- 
  probitmfx(approve ~ hexp + unit + price + pubrec, 
            data_frame,robust = TRUE) 

model_logit_2d <- 
  logitmfx(
    approve ~ hexp + unit + price + pubrec, 
    data_frame,robust = TRUE)

model_LPM_2d
model_probit_2d
model_logit_2d

## Put coefficients into a table
q2d_table <- 
  rbind( 
    summary(model_LPM_2d, vcov = "HC1")$coeftable[2:5,],
    model_probit_2d$mfxest,
    model_logit_2d$mfxest) 
# can adjust row/col names for aesthetic/clarity purposes
colnames(q2d_table) <- c("Estimate", "Std. Error", "t- or z-stat", "P>|stat|") 
row_labels <- rep(c("hexp", "unit", "price", "pubrec"), times = 3)
model_labels <- rep(c("LPM", "Probit", "Logit"), each = 4)
rownames(q2d_table) <- paste(row_labels, model_labels, sep = " - ")

q2d_table

#————————————————————————
#maybe rearrange it!!!
#--------------------------

## Create fitted values and residuals from the feglm models
data_frame <- 
  data_frame %>%
  mutate(
    yhat_LPM = model_LPM_2d$fitted.values,
    yhat_probit = model_probit$fitted.values,
    yhat_logit = model_logit$fitted.values, 
    resid_LPM = model_LPM_2d$residuals,
    resid_probit = model_probit$residuals,
    resid_logit = model_logit$residuals)
#____________________
#maybe not neccessary
#____________

### 2e ###
#Creating a high_income dummy variable:
data_frame <- data_frame %>%
  mutate(high_income = if_else(appinc > median(appinc), 1, 0))

model_2e <- 
  probitmfx(approve ~ pubrec + high_income + pubrec * high_income, data_frame, robust = TRUE) 
model_2e


###2f###
model_2f <- 
  feglm(
    approve ~ hexp + unit + price + pubrec + gdlin, 
    data_frame,
    family = binomial(link = "probit"))
model_2f

model_probit_mfx_2f <- 
  probitmfx(approve ~ hexp + unit + price + pubrec + gdlin, 
            data_frame,
            robust = TRUE
  ) 
model_probit_mfx_2f

#hit-miss
pred_2c <- predict(model_2c, type = "response")
pred_2f <- predict(model_2f, type = "response")

table(data_frame$approve, pred_2c >= 0.5)
table(data_frame$approve, pred_2f >= 0.5)

# If caret isn't installed yet:
# install.packages("caret")

library(caret)

# Model 2c
confusionMatrix(
  as.factor(ifelse(pred_2c >= 0.5, 1, 0)),
  as.factor(data_frame$approve),
  positive = "1"
)

# Model 2f
confusionMatrix(
  as.factor(ifelse(pred_2f >= 0.5, 1, 0)),
  as.factor(data_frame$approve),
  positive = "1"
)
# 'sensitivity' is the proportion of actual 1s correctly classified
# 'specificity' is the proportion of actual 0s correctly classified

#----------------------------
### 3 ###
# Replace 666 with NA in the appinc column
data_frame$appinc[data_frame$appinc == 666] <- NA
# Remove rows with NA in appinc column
data_frame <- data_frame %>% drop_na(appinc)
colSums(is.na(data_frame))

#create dummy variables for different income groupsdata_frame <- 
data_frame <- data_frame %>%
  mutate(
    income_group = case_when(
    appinc < quantile(appinc, 1/3) ~ 1, #low
    appinc < quantile(appinc, 2/3) ~ 0, #middle
    TRUE ~ 2)) #high

#regression
model_3 <- 
  feols(loanamt ~ income_group, data = data_frame,vcov = "HC1")
model_3

# Create income groups with proper labeling
data_frame <- data_frame %>%
  mutate(
    income_tercile = ntile(appinc, 3),
    income_group = factor(income_tercile, 
                          levels = c(1, 2, 3),
                          labels = c("Low Income", "Middle Income", "High Income"))
  )

# Summary statistics by income group
loan_summary <- data_frame %>%
  group_by(income_group) %>%
  summarise(
    mean_loan = mean(loanamt, na.rm = TRUE),
    median_loan = median(loanamt, na.rm = TRUE),
    count = n(),
    mean_income = mean(appinc, na.rm = TRUE)
  )

#bar plot
ggplot(loan_summary, aes(x = income_group, y = mean_loan, fill = income_group)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0("$", round(mean_loan, 1), "k")), 
            position = position_stack(vjust = 0.9), 
            color = "white", 
            fontface = "bold") +
  labs(
    x = NULL,
    y = "Average Loan Amount ($1000s)",
    title = "Are Middle-Income Borrowers Taking Larger Loans?",
    subtitle = "Average loan amounts by income group"
  ) +
  scale_fill_manual(values = c("Low Income" = "blue", 
                               "Middle Income" = "red", 
                               "High Income" = "green")) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

#Loan amount as percentage of income
data_frame <- data_frame %>%
  mutate(loan_to_income = loanamt / appinc * 100)

# Create a boxplot of loan-to-income ratio by income group
ggplot(data_frame, aes(x = income_group, y = loan_to_income, fill = income_group)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) + # Hide outliers for cleaner visualization
  coord_cartesian(ylim = quantile(data_frame$loan_to_income, c(0.05, 0.95), na.rm = TRUE)) + # Focus on the middle 90%
  scale_fill_manual(values = c("Low Income" = "blue", 
                               "Middle Income" = "red", 
                               "High Income" = "green")) +
  labs(
    x = NULL,
    y = "Loan Amount as % of Income",
    title = "Debt Burden Across Income Groups",
    subtitle = "Middle-income borrowers may take on proportionally larger debt"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )




