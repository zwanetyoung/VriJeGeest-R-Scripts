## VriJeGeest data - Multiple regression analysis and visualization

## Author: Zwanet Young
## Date: 18-05-2026

# This r-script can be used to compute multiple regression analyses on the VriJeGeest data

# First, center scores on the IRI in both subsets
# Second, rescore gender in both subsets (-1 = males, 1 = females)
# Third, check assumptions of multiple regression in both subsets
# Fourth, run bootstrapped multiple regressions for self-concept and SCC
# Fifth, visualize results

## Empty environment
rm(list = ls())

# Install packages 
install.packages("boot")
install.packages("car")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("interactions")
install.packages("jtools")
install.packages("lm.beta")
install.packages("lmtest")
install.packages("lme4")
install.packages("olsrr")
install.packages("performance")
install.packages("readr")
install.packages("tidyr")

# Load packages 
library(boot)
library(car)
library(dplyr)
library(ggplot2)
library(interactions)
library(jtools)
library(lm.beta)
library(lmtest)
library(lme4)
library(olsrr)
library(performance)
library(readr)
library(tidyr)

# Import datasets
vrijegeest_data_c1c2 <- read_csv("total_data_c1c2.csv")
vrijegeest_data_c2 <- read_csv("total_data_c2.csv")

# Center scores on the IRI in both subsets 
vrijegeest_data_c1c2 <- vrijegeest_data_c1c2 %>%
  mutate(IRI_total_c = scale(IRI_total, center = TRUE, scale = FALSE))
vrijegeest_data_c2 <- vrijegeest_data_c2 %>%
  mutate(IRI_total_c = scale(IRI_total, center = TRUE, scale = FALSE))

# Ensure Gender is a factor in both subsets
vrijegeest_data_c1c2$Gender <- as.factor(vrijegeest_data_c1c2$Gender)
vrijegeest_data_c2$Gender <- as.factor(vrijegeest_data_c2$Gender)

# Rescore gender in both subsets (-1 = males, 1 = females)
vrijegeest_data_c1c2$Gender_coded <- ifelse(vrijegeest_data_c1c2$Gender == 0, -1, 1)
vrijegeest_data_c1c2$Gender_coded <- as.numeric(as.character(vrijegeest_data_c1c2$Gender_coded))
table(vrijegeest_data_c1c2$Gender_coded)

vrijegeest_data_c2$Gender_coded <- ifelse(vrijegeest_data_c2$Gender == 0, -1, 1)
vrijegeest_data_c2$Gender_coded <- as.numeric(as.character(vrijegeest_data_c2$Gender_coded))
table(vrijegeest_data_c2$Gender_coded)

###################################################################
### Check assumptions multiple regression analysis self-concept ###
###################################################################

# Create model
model_sc <- lm(BSCI_Y_total ~ IRI_total_c * Gender, data = vrijegeest_data_c1c2)

# Assumption 1: Linearity --> not violated (horizontal line at 0)
# Scatterplot of residuals vs IRI_total_c (continuous predictor)
plot(vrijegeest_data_c1c2$IRI_total_c, residuals(model_sc),
     xlab = "IRI_total", ylab = "Residuals",
     main = "Residuals vs IRI_total")
abline(h = 0, col = "red")

# Assumption 2: Independence of residuals
dwtest(model_sc) # DW = 1.9082 --> Durbin-Watson test: values close to 2 suggest independence.

# Basic residuals vs fitted plot
plot(model_sc, which = 1)  

# Autocorrelation function (ACF) plot
acf(residuals(model_sc))

# Assumption 3: Homoscedasticity
model_sc_emp <- lm(BSCI_Y_total ~ IRI_total_c, data = vrijegeest_data_c1c2)
summary(model_sc_emp)
plot(model_sc_emp, which = 1)           # Residuals vs fitted
plot(model_sc_emp, which = 3) #If it slopes upward/downward, variance is not constant.
bptest(model_sc_emp)                    # Breusch-Pagan test --> violated
# p-value = 0.0191 --> A small p-value (< 0.05) suggests heteroscedasticity.

plot(model_sc, which = 1)           # Residuals vs fitted
plot(model_sc, which = 3) #If it slopes upward/downward, variance is not constant.

# Visual check
plot(model_sc$fitted.values, model_sc$residuals,
     xlab = "Fitted Values", ylab = "Residuals",
     main = "Check for Homoscedasticity")

# Add residuals and fitted values to the dataset
vrijegeest_data_c1c2 <- vrijegeest_data_c1c2 %>%
  mutate(
    residuals_sc = residuals(model_sc),
    fitted_sc = fitted(model_sc)
  )

# 1. Residuals vs Fitted values (overall check)
ggplot(vrijegeest_data_c1c2, aes(x = fitted_sc, y = residuals_sc)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs Fitted values", x = "Fitted values", y = "Residuals")

# 2. Residuals vs IRI_total_c (continuous predictor)
ggplot(vrijegeest_data_c1c2, aes(x = IRI_total_c, y = residuals_sc)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs IRI_total_c", x = "IRI_total_c", y = "Residuals")

# 3. Residuals vs Gender (categorical predictor)
ggplot(vrijegeest_data_c1c2, aes(x = factor(Gender), y = residuals_sc)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs Gender", x = "Gender", y = "Residuals")

residuals <- resid(model_sc)
leveneTest(residuals, vrijegeest_data_c1c2$Gender)
# p = 0.6041 --> p ≥ .05 → Fail to reject the null → No significant difference in variances → Homoscedasticity assumption holds

# Assumption 4: Normality of residuals
plot(model_sc, which = 2)           # Q-Q plot
shapiro.test(residuals(model_sc))   # Shapiro-Wilk test --> violated
hist(model_sc$residuals, breaks = 20, main = "Histogram of Residuals")

# Q-Q plot
qqnorm(model_sc$residuals)
qqline(model_sc$residuals, col = "red")

# Shapiro-Wilk test
shapiro.test(model_sc$residuals)

# Assumption 5: no multicollinearity
vif(model_sc)   # Check VIF (should be < 5 ideally)

##############################################################
### Self-concept bootstrapped multiple regression analysis ###
##############################################################

### model 1 ###
boot_fn <- function(data, indices) {
  d <- data[indices, ]  # resample (with replacement)
  model <- lm(BSCI_Y_total ~ IRI_total_c, data = d)
  return(coef(model))   # extract coefficients
}

# Run the bootstrap (1000 resamples)
set.seed(123)  # for reproducibility
boot_results <- boot(data = vrijegeest_data_c1c2, statistic = boot_fn, R = 1000)
boot_results

# View 95% bootstrapped confidence intervals for specific coefficients
# (index = 1 is intercept, 2 = IRI_total_c, 3 = Gender, 4 = interaction)
boot.ci(boot_results, type = "bca", index = 2)  # for empathy

### model 2 ###
boot_fn <- function(data, indices) {
  d <- data[indices, ]  # resample (with replacement)
  model <- lm(BSCI_Y_total ~ IRI_total_c + Gender_coded, data = d)
  return(coef(model))   # extract coefficients
}

# Run the bootstrap (1000 resamples)
boot_results <- boot(data = vrijegeest_data_c1c2, statistic = boot_fn, R = 1000)
boot_results

# View 95% bootstrapped confidence intervals for specific coefficients
# (index = 1 is intercept, 2 = IRI_total_c, 3 = Gender, 4 = interaction)
boot.ci(boot_results, type = "bca", index = 2)  # for empathy
boot.ci(boot_results, type = "bca", index = 3)  # for gender

### model 3 ###
boot_fn <- function(data, indices) {
  d <- data[indices, ]  # resample (with replacement)
  model <- lm(BSCI_Y_total ~ IRI_total_c * Gender_coded, data = d)
  return(coef(model))   # extract coefficients
}

# Run the bootstrap (1000 resamples)
boot_results <- boot(data = vrijegeest_data_c1c2, statistic = boot_fn, R = 1000)
boot_results

# View 95% bootstrapped confidence intervals for specific coefficients
# (index = 1 is intercept, 2 = IRI_total_c, 3 = Gender, 4 = interaction)
boot.ci(boot_results, type = "bca", index = 2)  # for empathy
boot.ci(boot_results, type = "bca", index = 3)  # for gender
boot.ci(boot_results, type = "bca", index = 4)  # for interaction

# Bootstrapped simple slopes
model3 <- lm(SCC_total ~ IRI_total_c * Gender, data = vrijegeest_data_c1c2)
results <-  sim_slopes(model3, pred = IRI_total_c, modx = Gender, digits = 3, boot = TRUE, boot_ci = TRUE, sims = 1000)
print(results)
results$slopes

###################################################
### Visualize empathy - self-concept regression ###
###################################################

# Association between empathy and self-concept
ggplot(vrijegeest_data_c1c2, 
       aes(x = IRI_total_c, y = BSCI_Y_total)) +
  geom_point(alpha = 1, size = 1.5, color = "#FC4E07") +  # same color style as before
  geom_smooth(method = "lm", se = FALSE, color = "#FC4E07", linewidth = 1.2) +
  labs(title = "",
       x = "Empathy (IRI - centered)",
       y = "Self-concept (BSCI-Y)") +
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14), # centered title
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11)
  )

# Gender differences in the relationship between empathy and self-concept
ggplot(vrijegeest_data_c1c2, 
       aes(x = IRI_total_c, y = BSCI_Y_total, color = Gender)) +
  geom_point(alpha = 1, size = 1.5) +  # alpha=1 for solid color, adjust size if needed
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  theme_classic() +
  scale_color_manual(values = c("#00AFBB", "#bdbdff"),
                     name = "Gender",
                     labels = c("Male", "Female")) +
  labs(title = "",
       x = "Empathy (IRI - centered)",
       y = "Self-concept (BSCI-Y)") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14), # centered title
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11)
  )

##########################################################
### Check assumptions multiple regression analysis SCC ###----------------------
##########################################################

# Create model
model_scc <- lm(SCC_total ~ IRI_total_c * Gender, data = vrijegeest_data_c2)

# Assumption 1: Linearity --> check residuals vs continuous predictor
plot(vrijegeest_data_c2$IRI_total_c, residuals(model_scc),
     xlab = "IRI_total", ylab = "Residuals",
     main = "Residuals vs IRI_total")
abline(h = 0, col = "red")

# Assumption 3: Independence of residuals
dwtest(model_scc) # DW close to 2 suggests independence.

# Basic residuals vs fitted plot
plot(model_scc, which = 1)

# Autocorrelation function (ACF) plot
acf(residuals(model_scc))

# Assumption 3: Homoscedasticity
plot(model_scc, which = 1)           # Residuals vs fitted
bptest(model_scc)                    # Breusch-Pagan test
plot(model_scc, which = 3)           # Scale-Location plot

# Visual check
plot(model_scc$fitted.values, model_scc$residuals,
     xlab = "Fitted Values", ylab = "Residuals",
     main = "Check for Homoscedasticity")

# Add residuals and fitted values to the dataset
vrijegeest_data_c2 <- vrijegeest_data_c2 %>%
  mutate(
    residuals_scc = residuals(model_scc),
    fitted_scc = fitted(model_scc)
  )

# 1. Residuals vs Fitted values (overall check)
ggplot(vrijegeest_data_c2, aes(x = fitted_scc, y = residuals_scc)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs Fitted values", x = "Fitted values", y = "Residuals")

# 2. Residuals vs IRI_total_c (continuous predictor)
ggplot(vrijegeest_data_c2, aes(x = IRI_total_c, y = residuals_scc)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs IRI_total_c", x = "IRI_total_c", y = "Residuals")

# 3. Residuals vs Gender (categorical predictor)
ggplot(vrijegeest_data_c2, aes(x = factor(Gender), y = residuals_scc)) +
  geom_boxplot() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs Gender", x = "Gender", y = "Residuals")

residuals_SCC <- resid(model_scc)
leveneTest(residuals_SCC, vrijegeest_data_c2$Gender) # p =  0.1616 --> p ≥ .05 → Fail to reject the null → No significant difference in variances → Homoscedasticity assumption holds

# Assumption 4: Normality of residuals
plot(model_scc, which = 2)           # Q-Q plot
shapiro.test(residuals(model_scc))   # Shapiro-Wilk test
hist(model_scc$residuals, breaks = 20, main = "Histogram of Residuals")

# Q-Q plot (alternative)
qqnorm(model_scc$residuals)
qqline(model_scc$residuals, col = "red")

# Shapiro-Wilk test (again for clarity)
shapiro.test(model_scc$residuals)

# Assumption 5: No multicollinearity
vif(model_scc)   # Check VIF (should be < 5 ideally)

#####################################################
### SCC bootstrapped multiple regression analysis ###
#####################################################

### model 1 ###
boot_fn <- function(data, indices) {
  d <- data[indices, ]  # resample (with replacement)
  model <- lm(SCC_total ~ IRI_total_c, data = d)
  return(coef(model))   # extract coefficients
}

# Run the bootstrap (1000 resamples)
boot_results <- boot(data = vrijegeest_data_c2, statistic = boot_fn, R = 1000)
boot_results

# View 95% bootstrapped confidence intervals for specific coefficients
# (index = 1 is intercept, 2 = IRI_total_c, 3 = Gender, 4 = interaction)
boot.ci(boot_results, type = "bca", index = 2)  # for empathy

### model 2 ###
boot_fn <- function(data, indices) {
  d <- data[indices, ]  # resample (with replacement)
  model <- lm(SCC_total ~ IRI_total_c + Gender_coded, data = d)
  return(coef(model))   # extract coefficients
}

# Run the bootstrap (1000 resamples)
boot_results <- boot(data = vrijegeest_data_c2, statistic = boot_fn, R = 1000)
boot_results

# View 95% bootstrapped confidence intervals for specific coefficients
# (index = 1 is intercept, 2 = IRI_total_c, 3 = Gender, 4 = interaction)
boot.ci(boot_results, type = "bca", index = 2)  # for empathy
boot.ci(boot_results, type = "bca", index = 3)  # for gender


### model 3 ###
boot_fn <- function(data, indices) {
  d <- data[indices, ]  # resample (with replacement)
  model <- lm(SCC_total ~ IRI_total_c * Gender_coded, data = d)
  return(coef(model))   # extract coefficients
}

# Run the bootstrap (1000 resamples)
boot_results <- boot(data = vrijegeest_data_c2, statistic = boot_fn, R = 1000)
boot_results

# View 95% bootstrapped confidence intervals for specific coefficients
# (index = 1 is intercept, 2 = IRI_total_c, 3 = Gender, 4 = interaction)
boot.ci(boot_results, type = "bca", index = 2)  # for empathy
boot.ci(boot_results, type = "bca", index = 3)  # for gender
boot.ci(boot_results, type = "bca", index = 4)  # for interaction

# Bootstrapped simple slopes
model3 <- lm(SCC_total ~ IRI_total_c * Gender_coded, data = vrijegeest_data_c2)
results <-  sim_slopes(model3, pred = IRI_total_c, modx = Gender_coded, digits = 3, boot = TRUE, boot_ci = TRUE, sims = 1000)
print(results)
results$slopes











##########################################
### Visualize empathy - SCC regression ###
##########################################

# Association between empathy and SCC
ggplot(vrijegeest_data_c2, 
       aes(x = IRI_total_c, y = SCC_total)) +
  geom_point(alpha = 1, size = 1.5, color = "#FC4E07") +  # same color style as before
  geom_smooth(method = "lm", se = FALSE, color = "#FC4E07", linewidth = 1.2) +
  labs(title = "",
       x = "Empathy (IRI - centered)",
       y = "SCC (SCC scale)") +
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14), # centered title
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11)
  )

# Gender differences in the relationship between empathy and self-concept
ggplot(vrijegeest_data_c2, 
       aes(x = IRI_total_c, y = SCC_total, color = Gender)) +
  geom_point(alpha = 1, size = 1.5) +  # alpha=1 for solid color, adjust size if needed
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  theme_classic() +
  scale_color_manual(values = c("#00AFBB", "#bdbdff"),
                     name = "Gender",
                     labels = c("Male", "Female")) +
  labs(title = "",
       x = "Empathy (IRI - centered)",
       y = "SCC (SCC scale)")+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14), # centered title
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11)
  )






