# -----------------------
# University of California, San Diego
# School of Global Policy and Strategy
# Applied Data Analysis and Statistical Decision Making (Quantitative Methods 3)
# Homework 2
# Updated: 2025-05-06
# -----------------------

# ------------------------------------------------------------------------------
# Time Series
# ------------------------------------------------------------------------------

# Insert your opening commands here
# Set the Working Directory
setwd("C:/Users/jasmi/Desktop/GPS 2025 Spring/QM3/HW2")
getwd

install.packages("kableExtra")

# Load packages 
library(tidyverse)
library(fixest)
library(tseries) # this is for the Dickey-Fuller test
library(zoo) # this is for quarter dates
library(forecast) # this is for forecasting with arima models
library(ggplot2)
library(stargazer)
library(kableExtra)
library(modelsummary)


# Load data
load(file = "ezanders.Rda")

## 1a ##
# Extract Month
#Continuous one
ezanders <-
  mutate(
    ezanders, monthnum = as.numeric(rownames(ezanders)))
#Uncontinuous one
ezanders$month1 <- ezanders$monthnum %% 12
ezanders$month1 <- ifelse(ezanders$month1 == 0, 12, ezanders$month1)
ezanders$year1 <- ezanders$year - 1980

#draw a time plot
ggplot(ezanders, aes(x = monthnum, y = uclms)) +
  geom_line(color = "steelblue") +
  geom_vline(xintercept = 49,color = "red") +
  annotate("text", x = 49, y = max(ezanders$uclms, na.rm = TRUE), 
           label = "Enterprise Zone Introduced", 
           color = "red", angle = 0, vjust = -0.5, hjust = 0) +
  ylab("Unemployment Claims") +
  xlab("Month") +
  ggtitle("Monthly Unemployment Claims (1980–1988)")+
  theme_minimal()
ggsave("unemployment_plot.png", width = 8, height = 5, dpi = 300, bg = "white")

#smooth it with loess
ggplot(ezanders, aes(x = monthnum, y = uclms)) +
  geom_smooth(method = "loess", span = 0.3, color = "blue") +
  geom_vline(xintercept = 49,color = "red") +
  annotate("text", x = 49, y = max(ezanders$uclms, na.rm = TRUE), 
           label = "Enterprise Zone Introduced", 
           color = "red", angle = 0, vjust = -0.5, hjust = 0) +
  ylab("Unemployment Claims") +
  xlab("Month") +
  ggtitle("Monthly Unemployment Claims (1980–1988)")+
  theme_minimal()
ggsave("unemployment_plot2.png", width = 8, height = 5, dpi = 300, bg = "white")

## 1b ##

model1 <- lm(uclms ~ ez, data = ezanders)
model2 <- lm(uclms ~ ez + year, data = ezanders)
model3 <- lm(uclms ~ ez + year + i(year^2) , data = ezanders)
model4 <- lm(uclms ~ ez + monthnum, data = ezanders)
model5 <- lm(uclms ~ ez + factor(month), data = ezanders)
model6 <- lm(uclms ~ ez + year + factor(month), data = ezanders)
model7 <- lm(uclms ~ ez + factor(month) + factor(year), data = ezanders)

#Output the table 
stargazer(model1, model2, model3, model4, model5, model6, model7,
          type = "latex",
          title = "Effect of Enterprise Zone on Unemployment Claims",
          label = "tab:ez_effects",
          column.labels = c("No Controls", "Year Trend", "Year + Year^2",
                            "Month Trend(counts up)", "Month FE", "Year Trend + Month FE", "Year FE + Month FE"),
          covariate.labels = c("EZ Effect"),
          dep.var.labels = "Unemployment Claims",
          omit.stat = c("rsq", "adj.rsq", "f", "ser"),
          digits = 3,
          out = "table.tex")



#--------------
 # List of new models
 models <- list(
   "Model 1" = model1,
   "Model 2" = model2,
   "Model 3" = model3,
   "Model 4" = model4,
   "Model 5" = model5,
   "Model 6" = model6,
   "Model 7" = model7
 )
 
 #Rename coefficients for better readability
 labels <- c(
   "(Intercept)" = "Constant",
   ez = "Enterprise Zone Dummy",
   "i(year)" = "Year",
   "i(year^2)" = "Year Squared",
   monthnum = "Month Counter",
   month1 = "Month Dummy",
   year1 = "Year Dummy"
 )
 
 # Create the summary table
 summary_table <- modelsummary(models,
                               coef_map = labels,
                               gof_map = c("nobs", "r.squared", "adj.r.squared"),
                               stars = TRUE,
                               output = "kableExtra",
                               escape = FALSE)
 
 # Add styling and notes
 summary_table %>%
   kable_styling(bootstrap_options = c("striped", "hover", "condensed"),
                 full_width = FALSE,
                 position = "center") %>%
   add_header_above(c(" " = 1, "Effect of Enterprise Zone on Monthly Unemployment Claims" = 7)) %>%
   kableExtra::footnote(
     general = c("Significance levels: + p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"),
     general_title = "Notes: ",
     footnote_as_chunk = TRUE
   ) %>%
   kableExtra::footnote(
     general = c("Standard errors are heteroskedasticity-robust."),
     footnote_as_chunk = TRUE
   )
 #————————————————————method 2----------
 modelsummary(
   list("Model 1" = model1,
        "Model 2" = model2,
        "Model 3" = model3,
        "Model 4" = model4,
        "Model 5" = model5,
        "Model 6" = model6,
        "Model 7" = model7),
   coef_omit = "^(?!ez)",  # show only 'ez' using negative lookahead regex
   statistic = "std.error",  # you can change to "conf.int" or "p.value"
   estimate = "{estimate} ({std.error})",
   title = "Marginal Effect of EZ on Unemployment Claims"
 )
 #____________________________________________
 modelsummary(
   list("No Controls" = model1,
        "Year Trend" = model2,
        "Year + Year^2" = model3,
        "Month Trend(counts up)" = model4,
        "Month FE" = model5,
        "Year Trend + Month FE" = model6,
        "Year FE + Month FE" = model7),
   coef_omit = "^(?!ez)",  # only show 'ez' using negative lookahead
   statistic = "std.error",
   estimate = "{estimate}{stars} ({std.error})",
   title = "Table 1:Marginal Effect of EZ on Unemployment Claims",
   stars = TRUE,  # use default stars: *, **, ***
   notes = "Significance levels: * p < 0.1, ** p < 0.05, *** p < 0.01")
 
 
 
 ### 1c ###
 ezanders$l_uclms <- dplyr::lag(ezanders$uclms, 1)
 
 model1l <- lm(uclms ~ ez + l_uclms, data = ezanders)
 model2l <- lm(uclms ~ ez + year + l_uclms, data = ezanders)
 model3l <- lm(uclms ~ ez + year + i(year^2) + l_uclms, data = ezanders)
 model4l <- lm(uclms ~ ez + monthnum + l_uclms, data = ezanders)
 model5l <- lm(uclms ~ ez + factor(month) + l_uclms, data = ezanders)
 model6l <- lm(uclms ~ ez + year + factor(month) + l_uclms, data = ezanders)
 model7l <- lm(uclms ~ ez + factor(month) + factor(year) + l_uclms, data = ezanders)
 
 modelsummary(
   list("No Controls" = model1l,
        "Year Trend" = model2l,
        "Year + Year^2" = model3l,
        "Month Trend(counts up)" = model4l,
        "Month FE" = model5l,
        "Year Trend + Month FE" = model6l,
        "Year FE + Month FE" = model7l),
   coef_omit = "^(?!ez$|l_uclms$)",  # keep only ez and l_uclms
   statistic = "std.error",
   estimate = "{estimate}{stars} ({std.error})",
   title = "Table 2: Marginal Effect of EZ on Unemployment Claims with lagged variable",
   stars = TRUE,  # use default stars: *, **, ***
   notes = "Significance levels: * p < 0.1, ** p < 0.05, *** p < 0.01")
 
### 1d ###
 adf.test(ezanders$uclms, k = 0)
 plot(ezanders$uclms, type = "l", main = "Unemployment Claims Over Time")
 #------------------------------------
 # Load necessary libraries
 library(tseries)
 library(knitr)
 
 # Perform the ADF test
 adf_result <- adf.test(ezanders$uclms, k = 0)
 
 # Extract relevant components
 adf_summary <- data.frame(
   Statistic = adf_result$statistic,
   `Lag Order` = adf_result$parameter,
   `P-Value` = adf_result$p.value,
   check.names = FALSE
 )
 
 # Display the results in a neat table
 kable(adf_summary, caption = "Augmented Dickey-Fuller Test Results")
 
 #===============================================
 acf(ezanders$uclms,
     lag.max = 26,
     main = "ACF of umemployment claims over time",
     ci.type = "ma",
     na.action = na.pass)
 pacf(ezanders$uclms,
      lag.max = 26,
      main = "PACF of umemployment claims over time",
      na.action = na.pass)
 
 ### 2a ###
 load(file = "hseinv.Rda")

 hseinv$t <- hseinv$year
 hseinv$t2 <- hseinv$t^2
 
 # Split the data
 train <- subset(hseinv, year <= 1970)
 test <- subset(hseinv, year >= 1971 & year <= 1988)
 
 # Run the regression on training data
 model_2a <- lm(linv ~ lpop + lprice + t + t2, data = train)
 
 #  Predict on the test data
 test$linv_hat <- predict(model_2a, newdata = test)
 test$linv_actual <- test$linv   
 
 #  Calculate Mean Squared Error (MSE)
 mse <- mean((test$linv_actual - test$linv_hat)^2)
 print(paste("Mean Squared Error (1971–1988):", round(mse, 4)))
 
 plot(test$year, test$linv_actual, type = "l", col = "blue", ylim = range(c(test$linv_actual, test$linv_hat)), ylab = "Investment", xlab = "Year")
 lines(test$year, test$linv_hat, col = "red")
 legend("topleft", legend=c("Actual", "Predicted"), col=c("blue", "red"), lty=1)
 
 ### 2b ###
 
 # Create lag variables(manually)
 hseinv$linv_lag1 <- dplyr::lag(hseinv$linv, 1)
 hseinv$linv_lag2 <- dplyr::lag(hseinv$linv, 2)
 hseinv$linv_lag3 <- dplyr::lag(hseinv$linv, 3)
 hseinv$linv_lag4 <- dplyr::lag(hseinv$linv, 4)
 
 #  Run regressions for ACF at lags 1 to 4
 acf_lag1 <- feols(linv ~ linv_lag1, data = hseinv)
 acf_lag2 <- feols(linv ~ linv_lag2, data = hseinv)
 acf_lag3 <- feols(linv ~ linv_lag3, data = hseinv)
 acf_lag4 <- feols(linv ~ linv_lag4, data = hseinv)
 
 acf_manual <- c(acf_lag1, acf_lag2, acf_lag3, acf_lag4)
 names(acf_manual) <- paste0("Lag", 1:4)
 print(acf_manual)
 
 acf_models <- list("ACF Lag 1" = acf_lag1, "Lag 2" = acf_lag2, "Lag 3" = acf_lag3, "Lag 4" = acf_lag4)
 modelsummary(acf_models,
              title = "Manual ACF via Regression",
              coef_omit = "(Intercept)",
              statistic = "std.error",
              stars = TRUE)
 
 #PACF
 pacf_lag1 <- feols(linv ~ linv_lag1, data = hseinv)
 pacf_lag2 <- feols(linv ~ linv_lag1 + linv_lag2, data = hseinv)
 pacf_lag3 <- feols(linv ~ linv_lag1 + linv_lag2 + linv_lag3, data = hseinv)
 pacf_lag4 <- feols(linv ~ linv_lag1 + linv_lag2 + linv_lag3 + linv_lag4, data = hseinv)
 
 pacf_models <- list("PACF Lag 1" = pacf_lag1, "Lag 2" = pacf_lag2, "Lag 3" = pacf_lag3, "Lag 4" = pacf_lag4)
 modelsummary(pacf_models,
              title = "Manual PACF via Regression",
              coef_omit = "(Intercept)",
              statistic = "std.error",
              stars = TRUE)
 
 # Plot manually
 # ACF
 acf_df <- data.frame(
   Lag = 1:4,
   Coefficient = c(
     coef(acf_lag1)["linv_lag1"],
     coef(acf_lag2)["linv_lag2"],
     coef(acf_lag3)["linv_lag3"],
     coef(acf_lag4)["linv_lag4"]
   )
 )
 
 # PACF
 pacf_df <- data.frame(
   Lag = 1:4,
   Coefficient = c(
     coef(pacf_lag1)["linv_lag1"],
     coef(pacf_lag2)["linv_lag2"],
     coef(pacf_lag3)["linv_lag3"],
     coef(pacf_lag4)["linv_lag4"]
   )
 )
 
 #plot for acf
 ggplot(acf_df, aes(x = factor(Lag), y = Coefficient)) +
   geom_col(fill ="#0073C2FF",width = 0.4) +
   geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
   labs(title = "Manual ACF Plot (Housing Investment)",
        x = "Lag", y = "ACF") +
   theme_minimal(base_size = 10)
 #plot for pacf
 ggplot(pacf_df, aes(x = factor(Lag), y = Coefficient)) +
   geom_col(fill = "#EFC000FF", width = 0.4) +
   geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
   labs(title = "Manual PACF Plot (Housing Investment)",
        x = "Lag", y = "PACF") +
   theme_minimal(base_size = 14)
 
 ### 2c ###
 ##  a Dickey-Fuller test of linv to see if it has a unit 
 ## root:
 adf.test(hseinv$linv, k = 0)
 #p-value: p < 0.05, reject the null, does not have unit root
 
 ### 2d ###
 # Create ts object if needed
 ts_linv <- ts(train$linv, start = 1947)
 
 # Fit ARIMA(1,0,0) 
 model_arima <- arima(ts_linv, order = c(1, 0, 0), method = "CSS")
 
 summary(model_arima)
 
 # Add residuals to original dataframe
 train$resid_arima <- residuals(model_arima)
 
 # ACF
 acf(train$resid_arima,
     lag.max = 26,
     ci.type = "ma",
     main = "ACF of Residuals (ARIMA model)",
     na.action = na.pass)
 
 # PACF
 pacf(train$resid_arima,
      lag.max = 26,
      main = "PACF of Residuals (ARIMA model)",
      na.action = na.pass)
 
 Box.test(train$resid_arima, lag = 10, type = "Ljung-Box")
 #p > 0.05 → residuals are not significantly autocorrelated → good!
 
 ### 2e & 2f ###
 ts_o <- ts(hseinv$linv, start = 1947)
 model_sa <- arima(ts_o, order = c(1, 0, 0), method = "CSS")
 
 # Dynamic forecast for 1971–1988
   hseinv_hat_dyn <- predict(model_arima,n.ahead = 18)$pred
   
 # Step-ahead forecasts (in-sample fitted values)
 hseinv_hat_sa <- fitted(model_sa)

 hseinv_predictions <- 
   bind_rows(list(
     # Put predictions in one column
     "predictions" = c(
       as.numeric(hseinv_hat_sa), 
       as.numeric(hseinv_hat_dyn), 
       ts_o),
     # Label the types of predictions
     type = factor(c(
       rep(2, 42),  # Step-Ahead for 42 values
       rep(1, 18),  # Dynamic for 18 values
       rep(0, 42)), # True for 42 values
       levels = c(2, 1, 0), labels = c("Step-Ahead", "Dynamic", "True")),
       # Paste corresponding dates
       "date" = c(
         seq(as.Date("1947-01-01"), as.Date("1988-01-01"), by = "1 year"),
         seq(as.Date("1971-01-01"), as.Date("1988-01-01"), by = "1 year"),
         seq(as.Date("1947-01-01"), as.Date("1988-01-01"), by = "1 year")
       )
     ))
     
     # Plot actual and predicted inv
     ggplot(data = hseinv_predictions, aes(x = date, y = predictions, color = type)) +
       geom_line() +
       ylab("Log Housing Investment") +
       xlab("Year") +
       ggtitle("Step-Ahead vs Dynamic Forecasts of Log Housing InvestmentLog Housing Investment")
     
     
     ### Add predicted series from 2a ###
     # Create a data frame for the 2a prediction series
     pred_2a_df <- data.frame(
       predictions = test$linv_hat,
       type = factor("Contemporaneous", levels = c("Step-Ahead", "Dynamic", "True", "Contemporaneous")),
       date = as.Date(paste0(test$year, "-01-01"))
     )
     
     ### Update the original predictions data frame ###
     # Add type label for others to match levels
     hseinv_predictions$type <- factor(hseinv_predictions$type, 
                                       levels = c("Step-Ahead", "Dynamic", "True", "Contemporaneous"))
     
     # Combine all four series
     all_predictions <- bind_rows(hseinv_predictions, pred_2a_df)
     
     ### Plot with all four series ###
     ggplot(data = all_predictions, aes(x = date, y = predictions, color = type)) +
       geom_line(size = 1) +
       ylab("Log Housing Investment") +
       xlab("Year") +
       ggtitle("Actual vs Forecasted Log Housing Investment (1971–1988)") +
     theme_minimal() +
       scale_color_manual(values = c("#ff9d3a", "red", "black", "#008dff"))
     
### 2g ###?
     true_linv <- window(ts_o, start = 1971)
     # Step-ahead: extract 1971–1988 portion (years 25 to 42 in the series)
     step_ahead_pred <- hseinv_hat_sa[25:42]  # Because 1947 + 24 = 1971
     
     # Dynamic already starts at 1971 (18 values)
     dynamic_pred <- hseinv_hat_dyn  # already aligned
     
     # Contemporaneous predictions from test set (already matched)
     contemporaneous_pred <- test$linv_hat
     # MSEs
     mse_contemporaneous <- mean((true_linv - contemporaneous_pred)^2)
     mse_step_ahead <- mean((true_linv - step_ahead_pred)^2)
     mse_dynamic <- mean((true_linv - dynamic_pred)^2)
     
     # Print results
     cat("MSE (Contemporaneous):", round(mse_contemporaneous, 4), "\n")
     cat("MSE (Step-Ahead):", round(mse_step_ahead, 4), "\n")
     cat("MSE (Dynamic):", round(mse_dynamic, 4), "\n")
     
### 3 ### --------------------------------------------
load(file = "nyse.Rda")
    
# Plot the closing prices
 ggplot(data = nyse, aes(x = t, y = price)) +
       geom_line(color = "blue") +
       labs(title = "NYSE Weekly Closing Prices",
            x = "Week",
            y = "Price") +
       theme_minimal()  
 
 #  Calculate weekly returns
 nyse <- 
   mutate(
     nyse,
     # create the diff vars, it's shorter so set first value to missing
     price_diff = c(NA, diff(price))
   )
 nyse$l_price <- dplyr::lag(nyse$price, 1)

 
 #check acf and pacf
 acf(nyse$price,
     lag.max = 26,
     main = "ACF of Weekly NYSE Returns",
     ci.type = "ma",
     na.action = na.pass)
 pacf(nyse$price,
      lag.max = 26,
      main = "PACF of Weekly NYSE Returns",
      na.action = na.pass)
 
 model_3 <- lm(price_diff ~ l_price, data = nyse)
 summary(model_3)
 #if it's small and statistically insignificant, this supports EMH.
 adf.test(nyse$price)  # H0: unit root present
# p-value is greater than 0.05 (p > 0.05),fail to reject,unit root exsit

 #plot
 modelsummary(
   list("Dickey-Fuller Regression: ΔPₜ = α + β·Pₜ₋₁ + εₜ" = model_3),
   coef_map = c(
     "l_price" = "Lagged Price (Pₜ₋₁)"
   ),
   statistic = "({statistic})",   # adds t-statistic in parentheses
   gof_omit = "Adj|AIC|BIC|Log|F", # simplify goodness-of-fit section
   title = "Table: Dickey-Fuller Test for Unit Root in NYSE Prices",
   stars = TRUE
 )
 
