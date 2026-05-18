## VriJeGeest data - ICC calculation

## Author: Zwanet Young
## Date: 18-05-2026

# This r-script can be used for calculating the ICC for the class level of the VriJeGeest data,
# to evaluate the variance in self-concept or SCC attributable to differences between classes

# First, differentiate all classes with participants (there are 38 distinct classes in the full sample, 11 in the SCC subset)
# Second, the class column contains the classes, with tags ending with -99 representing undefined classes
# Third, a subset without tags ending with -99 (no class) is created
# Fourth, calculate ICC with lmer and manually as check
 
## Empty environment
rm(list = ls())

## Install Packages
install.packages("lme4")
install.packages("jtools")
install.packages("tidyr")
install.packages("readr")
install.packages("dplyr")
install.packages("olsrr")
install.packages("performance")
install.packages("interactions")

# Load packages
library(lme4)
library(jtools)
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)
library(car)        
library(lmtest)     
library(olsrr)      
library(performance)
library(ggplot2)
library(interactions)

# Load dataset
vrijegeest_data_c1c2 <- read_csv("total_data_c1c2.csv")
View(vrijegeest_data_c1c2)

#############################
### Differentiate classes ###
#############################

vrijegeest_data_c1c2 <- vrijegeest_data_c1c2 %>%
  mutate(
    school = substr(SubjectID, 1, 2),
    class = substr(SubjectID, 1, 4)
  )

n_distinct(vrijegeest_data_c1c2$class) #38 distinct classes

vrijegeest_classes <- vrijegeest_data_c1c2 %>%
  count(class)

#########################################
### Create subset without classes -99 ### (-99 = undefined class)
#########################################

# Convert 'class' to character if it's numeric
vrijegeest_data_c1c2$class <- as.character(vrijegeest_data_c1c2$class)

# Filter out rows where the 3rd and 4th characters are "99"
Vrijegeest_without99class <- subset(vrijegeest_data_c1c2, substr(class, 3, 4) != "99")

############################
### Create subset for C2 ###
############################

vrijegeest_data_c2 <- subset(vrijegeest_data_c1c2, Cohort == 2)
# Remove SubjectID 0705545, which did not did not complete the SCC scale
vrijegeest_data_c2 <- vrijegeest_data_c2[vrijegeest_data_c2$SubjectID != "0705545", ] 

#####################
### Calculate ICC ###
#####################

### Self-concept (BSCI_Y) - FULL DATASET
vrijegeest_data_c1c2$class <- as.factor(vrijegeest_data_c1c2$class)
model_null <- lmer(BSCI_Y_total ~ 1 + (1 | class), data = vrijegeest_data_c1c2)
icc(model_null) 
# icc = 0.033

### Self-concept (BSCI_Y) - CLASSES -99 REMOVED
Vrijegeest_without99class$class <- as.factor(Vrijegeest_without99class$class)
model_null_withoutclass99 <- lmer(BSCI_Y_total ~ 1 + (1 | class), data = Vrijegeest_without99class)
icc(model_null) 
# icc = 0.033

### Self-concept clarity --> singularity issue
vrijegeest_data_c2$SCC_total <- as.numeric(vrijegeest_data_c2$SCC_total)
model_null <- lmer(SCC_total ~ 1 + (1 | class), data = vrijegeest_data_c2, REML=FALSE)
icc(model_null)  
length(unique(vrijegeest_data_c2$class))
table(vrijegeest_data_c2$class)

###############################################
### Manual icc calculation with all classes ###
###############################################

# Null model with random intercepts for SubjectID and class
null_model_class <- lmer(BSCI_Y_total ~ 1 + (1 | class), data = vrijegeest_data_c1c2)
summary(null_model_class)

# Extract variances
var_class <- as.numeric(VarCorr(null_model_class)$class)
var_residual <- attr(VarCorr(null_model_class), "sc")^2

# Compute ICC
icc_class <- var_class / (var_class + var_residual)

# Print result
icc_class

##################################################
### Manual icc calculation without -99 classes ###
##################################################

# Null model with random intercepts for SubjectID and class
null_model_without99class <- lmer(BSCI_Y_total ~ 1 + (1 | class), data = Vrijegeest_without99class)
summary(null_model_without99class)

# Extract variances
var_class <- as.numeric(VarCorr(null_model_without99class)$class)
var_residual <- attr(VarCorr(null_model_without99class), "sc")^2

# Compute ICC
icc_without99class <- var_class / (var_class + var_residual)

# Print result
icc_without99class

