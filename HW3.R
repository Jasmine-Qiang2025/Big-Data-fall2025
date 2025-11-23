# -------------------------------------------------------------------------------------------
# QM3 HW3: 
# 2025/5/21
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
setwd("C:/Users/jasmi/Desktop/GPS 2025 Spring/QM3/HW3")

### PART 1 ###
load("pset3_dealers.Rda")
load("pset3_payments.Rda")
load("pset3_tables.Rda")

#clean data
summary(duplicated(payments %>% select(dealer, table))) 
length(unique(payments$dealer))

#join dealer
data_d <- 
  left_join(
    payments,
    dealers,
    by = "dealer"
  )
#join table
data_full <- 
  left_join(
    data_d,
    tables,
    by = "table"
  )
data_full

#1a
#largest periods
most_periods <- data_full %>%
  group_by(dealer) %>%
  summarise(num_periods = n()) %>%
  arrange(desc(num_periods)) %>%
  slice(1)

print(most_periods)

#work longest
longest_time <- data_full %>%
  group_by(dealer) %>%
  summarise(
    start = min(pay_date),
    end = max(pay_date),
    span_days = as.numeric(end - start)
  ) %>%
  arrange(desc(span_days)) %>%
  slice(1)

print(longest_time)

#1b,1c
# Calculate age and add it as a new column
data_full$age <- floor(interval(start = data_full$dob, end = Sys.Date()) / years(1))

#add span_days
data_full <- data_full %>%
  group_by(dealer) %>%
  mutate( start = min(pay_date),
          end = max(pay_date),
          span_days = as.numeric(end - start))

data_full <- data_full %>%
  mutate(
    gender = as_factor(gender),  # converts haven_labelled to factor
  )

#run regression
model_monit <- feols(
  winnings ~ csw(
    monitor,
    monitor * (span_days + gender + educ +age)
  ),
  data = data_full
)
# Extract individual models from csw()
model1 <- model_monit[[1]]  # monitor only
model2 <- model_monit[[2]]  # monitor + interactions

#make a table
qq1c <- modelsummary(
  list(
    "No Interactions" = model1,
    "With Heterogeneity" = model2
  ),
  estimate = "{estimate}{stars} ({std.error})",
  statistic = "std.error",
  title = "Table: Effect of Monitoring on Dealer Winnings",
  stars = TRUE,
  coef_map = c(
    "monitor" = "Monitoring",
    "span_days" = "Working Experience (Days)",
    "genderF" = "Female",
    "educ" = "Education",
    "age" = "Age",
    "monitor:span_days" = "Monitoring × Experience",
    "monitor:genderF" = "Monitoring × Female",
    "monitor:educ" = "Monitoring × Education",
    "monitor:age" = "Monitoring × Age"
  ),
  notes = "Significance levels: * p < 0.1,  p < 0.05, * p < 0.01")



#1d
# Step 1: Label the suspects
data_full <- data_full %>%
  mutate(
    dealer_group = case_when(
      dealer == "33622" ~ "Suspect 33622",
      dealer == "14711" ~ "Suspect 14711",
      TRUE ~ "Other Dealers"
    )
  )

# Step 2: Create a color palette
group_colors <- c(
  "Suspect 33622" = "#E74C3C",  # strong red
  "Suspect 14711" = "#2980B9",  # deep blue
  "Other Dealers" = "#BDC3C7"   # soft gray
)

# Step 3: Make the boxplot with enhanced colors
ggplot(data_full, aes(x = dealer_group, y = winnings, fill = dealer_group)) +
  geom_boxplot(outlier.shape = NA, color = "black") +
  scale_fill_manual(values = group_colors) +
  labs(
    title = "Distribution of Winnings by Dealer Group",
    subtitle = "Suspect dealers show consistently lower-than-average winnings",
    x = "",
    y = "Winnings per Shift"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none",
        plot.subtitle = element_text(size = 10))



# Full fixed effect model with dealer dummies
#run the regression
fe_model <- feols(
  winnings ~ monitor| dealer,
  data = data_full,
  vcov = "iid"
)
etable(fe_model, drop = "dealer")

# Now you can extract fixed effects safely
dealer_effects <- fixef(fe_model)$dealer
dealer_effects[c("33622", "14711")]

#make the table!!!?  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
modelsummary(
  fe_model,
  drop = "dealer",
  estimate = "{estimate}{stars} ({std.error})",
  statistic = "std.error",
  title = "Table: Effect of Monitoring on Dealer Winnings",
  stars = TRUE,
  coef_map = c(
    "monitor" = "Monitoring"
  ),
  notes = "Significance levels: * p < 0.1, ** p < 0.05, *** p < 0.01"
)


# Prepare data
dealer_df <- data.frame(
  dealer = names(dealer_effects),
  effect = as.numeric(dealer_effects)
) %>%
  mutate(
    suspect = case_when(
      dealer == "33622" ~ "Suspect 33622",
      dealer == "14711" ~ "Suspect 14711",
      TRUE ~ NA_character_
    )
  )


# Estimate density
dens <- density(dealer_df$effect)
density_df <- data.frame(x = dens$x, y = dens$y)

# Join density values to each dealer
dealer_df$density <- approx(dens$x, dens$y, xout = dealer_df$effect)$y

dealer_df$effect <- round(dealer_df$effect, 0)

# Compute CI for "fail to reject" zone
mu <- mean(dealer_df$effect)
sd <- sd(dealer_df$effect)
lower <- mu - 1.96 * sd
upper <- mu + 1.96 * sd

# Plot
ggplot(dealer_df, aes(x = effect, y = density)) +
  geom_point(aes(color = suspect), alpha = 0.7, size = 2) +
  geom_vline(xintercept = c(lower, upper), linetype = "dashed", color = "black", size = 0.8) +
  # Add vertical lines for suspects
  geom_vline(data = filter(dealer_df, !is.na(suspect)),
             aes(xintercept = effect, color = suspect),
             size = 1.1, linetype = "solid",alpha = 0.6) +
  geom_text(data = filter(dealer_df, !is.na(suspect)),
            aes(label = suspect), hjust = -0.1, vjust = -0.5, fontface = "bold", size = 4.5) +
  scale_color_manual(values = c("Suspect 33622" = "red", "Suspect 14711" = "blue"), na.value = "gray60") +
  labs(
    title = "Distribution of Dealer Fixed Effects",
    subtitle = "Dashed lines = 95% confidence region under normality\nHigher values may suggest unusual payout behavior",
    x = "Dealer Fixed Effect",
    y = "Estimated Density"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")

# Compute z-scores
dealer_df <- dealer_df %>%
  mutate(z_score = (effect - mu) / sd)

# View suspects' z-scores
dealer_df %>% filter(dealer %in% c("33622", "14711"))



#1e#
# Convert paydate to Date type if it's not already
data_full$pay_date <- as.Date(data_full$pay_date)

# Filter for date range and dealers
focus_data <- data_full %>%
  filter(pay_date >= as.Date("2001-09-01") & pay_date <= as.Date("2001-12-31"))

#biuld time trend indicator
focus_data <- focus_data %>%
  mutate(week = floor_date(pay_date, "week")) %>%
  group_by(dealer, week) %>%
  summarise(weekly_winnings = sum(winnings), .groups = "drop") %>%
  group_by(dealer) %>%
  mutate(time = row_number()) %>%
  ungroup()

focus_data <- focus_data %>%
  mutate(
    suspect33622 = as.integer(dealer == 33622),
    suspect14711 = as.integer(dealer == 14711))


focus_data <- focus_data %>%
  mutate(
    dealer_group = case_when(
      dealer == 33622 ~ "Suspect 33622",
      dealer == 14711 ~ "Suspect 14711",
      TRUE ~ "Others"
    )
  )

ggplot(focus_data, aes(x = time, y = weekly_winnings, color = dealer_group)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(method = "lm", se = FALSE, size = 1.2) +
  theme_minimal() +
  labs(
    title = "Weekly Winnings Over Time During Monitoring Period",
    subtitle = "Comparison of suspect dealers vs. others",
    x = "Time (days since Sept 1, 2001)",
    y = "Weekly Winnings",
    color = "Dealer Group"
  ) +
  scale_color_manual(values = c(
    "Suspect 33622" = "#D55E00",
    "Suspect 14711" = "#0072B2",
    "Others" = "grey70"
  ))

# Combined interaction model
model_compare <- feols(
  weekly_winnings ~ time + time:suspect33622 + time:suspect14711 | dealer,
  data = focus_data
)
summary(model_compare)

#make the table
modelsummary(
  model_compare,
  estimate  = "{estimate}{stars} ({std.error})", # Add stars inline with estimates
  statistic = NULL,  # Only show std.error in parentheses
  title     = "Table: Effect of Time on Weekly Winnings for All Dealers and Suspects",
  subtitle  = "Fixed Effects by Dealer, Clustered SEs by Dealer",
  stars     = TRUE,
  coef_map  = c(
    "time" = "Time Trend (All Dealers)",
    "time:suspect33622" = "Time × Suspect 33622",
    "time:suspect14711" = "Time × Suspect 14711"
  ),
  gof_map = c("nobs", "r.squared", "adj.r.squared", "rmse"),
  notes = list(
    "Significance levels: * p < 0.1, ** p < 0.05, *** p < 0.01",
    "Standard errors clustered by dealer."
  ))



#----------------------------
#Part 2 : governance & growth
#----------------------------
#prepare package
load("Africa_GDP.Rda")
library(wbstats)
library(dplyr)
library(tidyr)
library(plm)      # For panel data analysis
library(dplyr)    # For data manipulation
library(lme4)     # For mixed effects models (random effects with time dummies)
library(modelsummary) # For comprehensive regression tables
library(stargazer) # For nice regression tables
library(car) 

# Get list of unique countries from the governance data
# Adjust column name as needed - common names might be "country", "Country", "country_name", etc.
countries <- unique(Africa_GDP$country)  # Adjust column name as needed
print(paste("Number of countries:", length(countries)))
print("Countries in dataset:")
print(countries)

# Fix common country name mismatches for World Bank API
country_name_fixes <- c(
  "Cape Verde" = "Cabo Verde",
  "Swaziland" = "Eswatini",
  "Congo, Dem. Rep." = "Congo, Dem. Rep.",
  "Congo, Rep." = "Congo, Rep."
)

# Apply name fixes
countries_fixed <- countries
for(old_name in names(country_name_fixes)) {
  countries_fixed[countries_fixed == old_name] <- country_name_fixes[old_name]
}

print(paste("Number of countries:", length(countries)))
print("Original countries in dataset:")
print(countries)
if(any(countries != countries_fixed)) {
  print("Country names adjusted for World Bank API:")
  changes <- data.frame(
    Original = countries[countries != countries_fixed],
    WorldBank = countries_fixed[countries != countries_fixed]
  )
  print(changes)
}
# World Bank indicator for GDP per capita (constant 2015 US$)
gdp_indicator <- "NY.GDP.PCAP.KD"

# Download GDP data from World Bank for 1985-1998
print("Downloading GDP data from World Bank...")
gdp_data <- wb_data(
  indicator = gdp_indicator,
  country = countries_fixed,  # Use the fixed country names
  start_date = 1985,
  end_date = 1998,
  return_wide = FALSE
)

# Clean and prepare the GDP data
gdp_clean <- gdp_data %>%
  select(country, date, value) %>%
  rename(
    year = date,
    gdp_per_capita = value
  ) %>%
  filter(!is.na(gdp_per_capita))
summary(gdp_clean)
print(paste("Countries with GDP data:", length(unique(gdp_clean$country))))
print(paste("Years covered:", min(gdp_clean$year), "to", max(gdp_clean$year)))

# Check which countries from governance data are missing from GDP data
missing_countries <- setdiff(countries, unique(gdp_clean$country))
if(length(missing_countries) > 0) {
  print("Countries in governance data but not found in World Bank data:")
  print(missing_countries)
}
# Clean and prepare the GDP data
gdp_clean <- gdp_data %>%
  select(country, date, value) %>%
  rename(
    year = date,
    gdp_per_capita = value
  ) %>%
  # Map World Bank country names back to original names for merging
  mutate(country = case_when(
    country == "Cabo Verde" ~ "Cape Verde",
    country == "Eswatini" ~ "Swaziland",
    TRUE ~ country
  )) %>%
  filter(!is.na(gdp_per_capita))

# Display summary of downloaded data
print(paste("Countries with GDP data:", length(unique(gdp_clean$country))))
print(paste("Years covered:", min(gdp_clean$year), "to", max(gdp_clean$year)))

# Merge governance and GDP data
merged_data <- Africa_GDP %>%
  left_join(gdp_clean, by = c("country", "year"))
  
  ####linear check...
  #1. Create log GDP
  merged_data <- merged_data %>%
    mutate(log_gdp_pc = log(gdp_per_capita))
  
  # Plot 1: GDP vs Governance
  ggplot(merged_data, aes(x = pol_lib, y = gdp_per_capita)) +
    geom_point(alpha = 0.5) +
    geom_smooth(method = "loess", color = "blue", se = FALSE) +
    labs(title = "GDP per Capita vs Governance Score",
         x = "Governance Score (0–4)",
         y = "GDP per Capita (constant USD)")
  
  # Plot 2: log(GDP) vs Governance
  ggplot(merged_data, aes(x = pol_lib, y = log_gdp_pc)) +
    geom_point(alpha = 0.5) +
    geom_smooth(method = "loess", color = "red", se = FALSE) +
    labs(title = "Log(GDP per Capita) vs Governance Score",
         x = "Governance Score (0–4)",
         y = "Log(GDP per Capita)")

###2a
merged_data <- merged_data %>%
  filter(!is.na(log_gdp_pc), !is.na(pol_lib),!is.na(bigimp))

# Generate numeric country identifier
merged_data <- merged_data %>%
  arrange(country, year) %>%
  mutate(
    country_id = as.numeric(as.factor(country)),
    # Generate year dummies (will be used in some regressions)
    year_factor = as.factor(year)
  )

# 1. BETWEEN REGRESSION (Cross-sectional variation only)
cat("\n=== ESTIMATING BETWEEN REGRESSION ===\n")
between_reg <- plm(gdp_per_capita ~ pol_lib, 
                   data = merged_data, 
                   model = "between")

# 2. POOLED OLS (with year dummies)
cat("\n=== ESTIMATING POOLED OLS ===\n")
pooled_reg <- plm(gdp_per_capita ~ pol_lib + factor(year), 
                  data = merged_data, 
                  model = "pooling")

# 3. RANDOM EFFECTS (with year dummies)
cat("\n=== ESTIMATING RANDOM EFFECTS ===\n")
random_reg <- lmer(gdp_per_capita ~ pol_lib + factor(year) + (1 | country_id), 
                  data = merged_data,
                  REML = FALSE)
# Version 2: Basic RE without year dummies (for Hausman test)
random_reg_basic <- plm(gdp_per_capita ~ pol_lib, 
                        data = merged_data, 
                        model = "random")

# 4. WITHIN REGRESSION (Fixed Effects - time demeaned)
cat("\n=== ESTIMATING WITHIN REGRESSION (FIXED EFFECTS) ===\n")
within_reg <- plm(gdp_per_capita ~ pol_lib + factor(year), 
                  data = merged_data, 
                  model = "within")

# Version 2: Basic FE without year dummies (for Hausman test)
within_reg_basic <- plm(gdp_per_capita ~ pol_lib, 
                        data = merged_data, 
                        model = "within")

# Create a list of models for modelsummary
models_list <- list(
  "Between" = between_reg,
  "Pooled OLS" = pooled_reg,
  "Random Effects" = random_reg,
  "Within (FE)" = within_reg
)

# Generate comprehensive table using modelsummary
modelsummary(models_list,
             drop = "year",
             estimate  = "{estimate}{stars} ({std.error})", # Add stars inline with estimates
             title = "Table: Panel Data Analysis: Political Liberties and GDP per Capita in Africa (1985-1998)",
             coef_rename = c("pol_lib" = "Political Liberties"),
             statistic = NULL,  # Only show std.error in parentheses
             stars     = TRUE,
             gof_omit = "IC|Log|F|RMSE",
             notes = c("Standard errors in parentheses.",
                       "Year dummies included in Pooled OLS, RE (lme4), and Within models but not shown.",
                       "*** p<0.01, ** p<0.05, * p<0.1"))
###2b
# Hausman test (Fixed Effects vs Random Effects - using basic RE model)
hausman_test <- phtest(within_reg_basic, random_reg_basic)
cat("\nHausman Test (Fixed Effects vs Random Effects - Basic):\n")
print(hausman_test)

###--------can be deleted--------------
#Extract key statistics
h_statistic <- hausman_test$statistic
h_p_value <- hausman_test$p.value
h_df <- hausman_test$parameter

cat(sprintf("\nHausman Test Summary:\n"))
cat(sprintf("Chi-square statistic: %.4f\n", h_statistic))
cat(sprintf("Degrees of freedom: %d\n", h_df))
cat(sprintf("P-value: %.4f\n", h_p_value))
# Interpretation
cat("\n=== HAUSMAN TEST INTERPRETATION ===\n")
alpha <- 0.05
if (h_p_value < alpha) {
  cat(sprintf("Result: REJECT the null hypothesis (p-value = %.4f < %.2f)\n", h_p_value, alpha))
  cat("Conclusion: FIXED EFFECTS estimator is appropriate\n")
  cat("Explanation: The individual effects are correlated with the explanatory variables\n")
} else {
  cat(sprintf("Result: FAIL TO REJECT the null hypothesis (p-value = %.4f >= %.2f)\n", h_p_value, alpha))
  cat("Conclusion: RANDOM EFFECTS estimator is appropriate\n")
  cat("Explanation: The individual effects are uncorrelated with the explanatory variables\n")
}

cat("\n=== DETAILED IMPLICATIONS ===\n")
cat("The Hausman test examines the null hypothesis:\n")
cat("H0: E[αᵢ|Xᵢₜ] = 0 (individual effects are uncorrelated with explanatory variables)\n")
cat("H1: E[αᵢ|Xᵢₜ] ≠ 0 (individual effects are correlated with explanatory variables)\n\n")

if (h_p_value < alpha) {
  cat("INTERPRETATION OF REJECTION:\n")
  cat("1. Fixed effects are NOT orthogonal to explanatory variables\n")
  cat("2. Country-specific unobserved characteristics are correlated with political liberties\n")
  cat("3. Random effects estimator would be inconsistent due to this correlation\n")
  cat("4. Fixed effects estimator is consistent and should be preferred\n")
  cat("5. This suggests omitted variable bias if we ignore country fixed effects\n\n")
  
  cat("PRACTICAL MEANING:\n")
  cat("- Countries with better political liberties may have other unobserved characteristics\n")
  cat("  (e.g., institutional quality, cultural factors, historical legacies)\n")
  cat("- These unobserved factors also affect GDP per capita\n")
  cat("- Ignoring country fixed effects would lead to biased estimates\n")
} else {
  cat("INTERPRETATION OF NON-REJECTION:\n")
  cat("1. Fixed effects appear to be orthogonal to explanatory variables\n")
  cat("2. Country-specific unobserved characteristics are uncorrelated with political liberties\n")
  cat("3. Random effects estimator is consistent and efficient\n")
  cat("4. Both estimators are consistent, but RE is more efficient\n")
  cat("5. The majority of variance in residuals is common across countries (i.i.d.)\n\n")
  
  cat("PRACTICAL MEANING:\n")
  cat("- Political liberties variation is essentially random across countries\n")
  cat("- No systematic relationship between country characteristics and governance\n")
  cat("- Random effects model captures the data generating process well\n")
}
#--------------------------------------------------------------------------------

###2c
#run two-way dummy variable regression
library(fixest)
library(dplyr)

# Run the two-way fixed effects model
twoway_fe <- feols(gdp_per_capita ~ i(year) + i(country), data = merged_data)
cat("Two-way Fixed Effects Model (Country + Year dummies only):\n")
twoway_fe
print(summary(twoway_fe))


# Step 1: Create the leadlag variable
# For each country, find the year of big improvement and create relative time
merged_data <- merged_data %>%
  group_by(country) %>%
  mutate(
    # Find the year of big improvement for each country
    bigimp_year = ifelse(any(bigimp == 1), year[bigimp == 1], NA),
    # Create leadlag variable (-5 to +5)
    leadlag = ifelse(!is.na(bigimp_year), year - bigimp_year, NA)
  ) %>%
  ungroup()

# Keep only observations within the event window (-5 to +5) and countries with improvements
event_data <- merged_data %>%
  filter(!is.na(leadlag), leadlag >= -5, leadlag <= 5)

# Run two-way fixed effects regression
fe_model_gdp <- feols(
  gdp_per_capita ~ 1 | year + country,  # no controls, just fixed effects
  data = event_data,
  cluster = ~country
)

# Output the table
etable(fe_model_gdp)
etable(fe_model_gdp, file = "FE_gdp.txt", tex = FALSE)

# Save the model
save(fe_model_gdp, file = "FE_gdp.rda")

##event study
# Generate factor version of leadlag
event_data <- event_data %>% mutate(fleadlag = factor(leadlag))

# Run event study regression with country fixed effects
event_model <- feols(
  gdp_per_capita ~ fleadlag | country,
  cluster = ~country,
  data = filter(event_data, leadlag >= -5 & leadlag <= 5)
)

# Extract coefficient table
coefdat <- as_tibble(event_model$coeftable)
coefdat$leadlag <- as.numeric(levels(event_data$fleadlag)[-1])  # drop the base category
coefdat$Est <- coefdat$Estimate - coefdat$Estimate[which(coefdat$leadlag == -1)]  # normalize to year -1

# Plot coefficients with confidence intervals and lowess smoothing
p_event <- ggplot(data = coefdat, aes(x = leadlag, y = Est)) +
  theme_minimal(base_size = 14) +
  xlab("Years Pre/Post Big Improvement in Governance") +
  ylab("GDP per Capita (residualized)") +
  geom_point() +
  geom_errorbar(aes(ymax = Est + 1.96 * `Std. Error`, ymin = Est - 1.96 * `Std. Error`)) +
  geom_vline(xintercept = 0, col = "darkred", lty = "dashed") +
  geom_hline(yintercept = 0, col = "darkgrey") +
  geom_smooth(data = subset(coefdat, leadlag < 0), se = TRUE, method = "loess") +
  geom_smooth(data = subset(coefdat, leadlag >= 0), se = TRUE, method = "loess")

# Show and save plot
p_event
ggsave("Eventstudy_GDP.png", width = 7, height = 5, units = "in", dpi = 300, bg = "white")

##2e
# 1. ACQUIRE POPULATION DATA
cat("=== ACQUIRING POPULATION DATA ===\n")

# Get population data from World Bank for the same countries and years
# Using total population (SP.POP.TOTL)
population_data <- wb_data(
  indicator = "SP.POP.TOTL",
  country = unique(merged_data$country),  # Assuming your merged_data has country names
  start_date = min(merged_data$year),
  end_date = max(merged_data$year)
)

# Clean and prepare population data
population_clean <- population_data %>%
  select(country, date, SP.POP.TOTL) %>%
  rename(
    year = date,
    population = SP.POP.TOTL
  ) %>%
  filter(!is.na(population))

# Merge population data with existing dataset
merged_data_pop <- merged_data %>%
  left_join(population_clean, by = c("country", "year")) %>%
  filter(!is.na(population))

# Create population weights (as proportion of total African population each year)
merged_data_pop <- merged_data_pop %>%
  group_by(year) %>%
  mutate(
    total_pop_year = sum(population, na.rm = TRUE),
    pop_weight = population / total_pop_year
  ) %>%
  ungroup()

# 2. RE-ESTIMATE REGRESSIONS WITH POPULATION WEIGHTS
cat("\n=== RE-ESTIMATING WITH POPULATION WEIGHTS ===\n")

# Convert to pdata.frame for weighted analysis
pdata_weighted <- pdata.frame(merged_data_pop, index = c("country_id", "year"))

# Pooled OLS with weights
pooled_weighted <- lm(gdp_per_capita ~ pol_lib + factor(year), 
                      data = merged_data_pop, 
                      weights = pop_weight)

# Random Effects with weights (using lmer for weights)
random_weighted <- lmer(gdp_per_capita ~ pol_lib + factor(year) + (1 | country_id), 
                        data = merged_data_pop,
                        weights = pop_weight,
                        REML = FALSE)

# Fixed Effects with weights
# Note: plm doesn't handle weights well, so we'll use lm with country dummies
within_weighted <- lm(gdp_per_capita ~ pol_lib + factor(year) + factor(country_id), 
                      data = merged_data_pop, 
                      weights = pop_weight)

# 3. CREATE COMPARISON TABLE
cat("\n=== CREATING COMPARISON TABLE ===\n")

# Extract coefficients for comparison
get_pol_lib_coef <- function(model, model_type) {
  if (model_type == "lmer") {
    coef_val <- fixef(model)["pol_lib"]
    se_val <- sqrt(diag(vcov(model)))["pol_lib"]
  } else {
    coef_val <- summary(model)$coefficients["pol_lib", "Estimate"]
    se_val <- summary(model)$coefficients["pol_lib", "Std. Error"]
  }
  return(data.frame(
    coefficient = coef_val,
    std_error = se_val,
    t_stat = coef_val / se_val
  ))
}

# Create comparison dataframe
comparison_results <- data.frame(
  Model = c("Pooled OLS (Unweighted)", "Random Effects (Unweighted)", 
            "Fixed Effects (Unweighted)", "Pooled OLS (Weighted)", 
            "Random Effects (Weighted)", "Fixed Effects (Weighted)"),
  Coefficient = c(
    summary(pooled_reg)$coefficients["pol_lib", "Estimate"],
    fixef(random_reg)["pol_lib"],
    summary(within_reg)$coefficients["pol_lib", "Estimate"],
    summary(pooled_weighted)$coefficients["pol_lib", "Estimate"],
    fixef(random_weighted)["pol_lib"],
    summary(within_weighted)$coefficients["pol_lib", "Estimate"]
  ),
  Std_Error = c(
    summary(pooled_reg)$coefficients["pol_lib", "Std. Error"],
    sqrt(diag(vcov(random_reg)))["pol_lib"],
    summary(within_reg)$coefficients["pol_lib", "Std. Error"],
    summary(pooled_weighted)$coefficients["pol_lib", "Std. Error"],
    sqrt(diag(vcov(random_weighted)))["pol_lib"],
    summary(within_weighted)$coefficients["pol_lib", "Std. Error"]
  )
)

comparison_results$T_Statistic <- comparison_results$Coefficient / comparison_results$Std_Error
comparison_results$P_Value <- 2 * pt(-abs(comparison_results$T_Statistic), df = 100)  # Approximate df

# ===================================================================
# Part 2e: Population-Weighted Analysis for Representative Person
# ===================================================================

# Load required libraries
library(wbstats)
library(dplyr)
library(plm)
library(lme4)
library(ggplot2)
library(stargazer)
library(gridExtra)

# 1. ACQUIRE POPULATION DATA
cat("=== ACQUIRING POPULATION DATA ===\n")

# Get population data from World Bank for the same countries and years
# Using total population (SP.POP.TOTL)
population_data <- wb_data(
  indicator = "SP.POP.TOTL",
  country = unique(merged_data$country),  # Assuming your merged_data has country names
  start_date = min(merged_data$year),
  end_date = max(merged_data$year)
)

# Clean and prepare population data
population_clean <- population_data %>%
  select(country, date, SP.POP.TOTL) %>%
  rename(
    year = date,
    population = SP.POP.TOTL
  ) %>%
  filter(!is.na(population))

# Merge population data with existing dataset
merged_data_pop <- merged_data %>%
  left_join(population_clean, by = c("country", "year")) %>%
  filter(!is.na(population))

# Create population weights (as proportion of total African population each year)
merged_data_pop <- merged_data_pop %>%
  group_by(year) %>%
  mutate(
    total_pop_year = sum(population, na.rm = TRUE),
    pop_weight = population / total_pop_year
  ) %>%
  ungroup()

# 2. RE-ESTIMATE REGRESSIONS WITH POPULATION WEIGHTS
cat("\n=== RE-ESTIMATING WITH POPULATION WEIGHTS ===\n")

# Convert to pdata.frame for weighted analysis
pdata_weighted <- pdata.frame(merged_data_pop, index = c("country_id", "year"))

# Pooled OLS with weights
pooled_weighted <- lm(gdp_per_capita ~ pol_lib + factor(year), 
                      data = merged_data_pop, 
                      weights = pop_weight)

# Random Effects with weights (using lmer for weights)
random_weighted <- lmer(gdp_per_capita ~ pol_lib + factor(year) + (1 | country_id), 
                        data = merged_data_pop,
                        weights = pop_weight,
                        REML = FALSE)

# Fixed Effects with weights
# Note: plm doesn't handle weights well, so we'll use lm with country dummies
within_weighted <- lm(gdp_per_capita ~ pol_lib + factor(year) + factor(country_id), 
                      data = merged_data_pop, 
                      weights = pop_weight)

# 3. CREATE COMPARISON TABLE USING MODELSUMMARY
cat("\n=== CREATING COMPARISON TABLE ===\n")

# Load modelsummary library
library(modelsummary)

# Create list of models for comparison
# Unweighted models (assuming you have these from previous parts)
models_unweighted <- list(
  "Pooled OLS" = pooled_reg,
  "Random Effects" = random_reg, 
  "Fixed Effects" = within_reg
)

# Weighted models
models_weighted <- list(
  "Pooled OLS (Pop-Weighted)" = pooled_weighted,
  "Random Effects (Pop-Weighted)" = random_weighted,
  "Fixed Effects (Pop-Weighted)" = within_weighted
)

# Combine all models
models_comparison <- c(models_unweighted, models_weighted)

# Create the comparison table
comparison_table <- modelsummary(
  models_comparison,
  estimate  = "{estimate}{stars} ({std.error})", 
  title = "Table: Unweighted vs Population-Weighted Analysis: Political Liberties and GDP per Capita",
  coef_rename = c("pol_lib" = "Political Liberties"),
  statistic = NULL,  
  stars     = TRUE,
  gof_omit = "IC|Log|F|RMSE|Within|Between",
  drop = "factor\\(year\\)|factor\\(country_id\\)",  # Drop all year & country fixed effects
  notes = c("Standard errors in parentheses.",
            "Year dummies included but not shown.",
            "Population-weighted models weight observations by country's share of total African population.",
            "*** p<0.01, ** p<0.05, * p<0.1")
)

# Print the table
cat("\n=== COMPARISON: UNWEIGHTED vs POPULATION-WEIGHTED RESULTS ===\n")
print(comparison_table)

# 4. CREATE VISUALIZATION
cat("\n=== CREATING VISUALIZATION ===\n")

# Calculate weighted vs unweighted summary statistics by year
summary_stats <- merged_data_pop %>%
  group_by(year) %>%
  summarise(
    # Unweighted (country-average)
    mean_gdp_unweighted = mean(gdp_per_capita, na.rm = TRUE),
    mean_gov_unweighted = mean(pol_lib, na.rm = TRUE),
    # Weighted (person-average)
    mean_gdp_weighted = weighted.mean(gdp_per_capita, pop_weight, na.rm = TRUE),
    mean_gov_weighted = weighted.mean(pol_lib, pop_weight, na.rm = TRUE),
    .groups = 'drop'
  )

# Create comparison plots
p1 <- ggplot(summary_stats, aes(x = year)) +
  geom_line(aes(y = mean_gdp_unweighted, color = "Country-Average"), size = 1) +
  geom_line(aes(y = mean_gdp_weighted, color = "Population-Weighted"), size = 1) +
  labs(title = "GDP per Capita Over Time",
       subtitle = "Country-Average vs Population-Weighted",
       x = "Year", y = "GDP per Capita (USD)",
       color = "Measure") +
  theme_minimal() +
  scale_color_manual(values = c("Country-Average" = "blue", "Population-Weighted" = "red"))

p2 <- ggplot(summary_stats, aes(x = year)) +
  geom_line(aes(y = mean_gov_unweighted, color = "Country-Average"), size = 1) +
  geom_line(aes(y = mean_gov_weighted, color = "Population-Weighted"), size = 1) +
  labs(title = "Political Liberties Over Time",
       subtitle = "Country-Average vs Population-Weighted",
       x = "Year", y = "Political Liberties Score (0-4)",
       color = "Measure") +
  theme_minimal() +
  scale_color_manual(values = c("Country-Average" = "blue", "Population-Weighted" = "red"))

# Combine plots
combined_plot <- grid.arrange(p1, p2, ncol = 1)

# Save the comparison table
comparison_results

# Save the plot
ggsave("population_weighted_trends.png", combined_plot, width = 10, height = 8, dpi = 300)
