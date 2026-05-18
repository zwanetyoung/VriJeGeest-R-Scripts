## VriJeGeest data - Study descriptives

## Author: Zwanet Young
## Date: 18-05-2026

# This r-script can be used to compute the descriptives of the VriJeGeest data.

# First, exclusion of participants based on gender (non-binary), completion of questionnaires, and duration of completion of questionnaires
# Second, total scores for the BSCI-Y, IRI, and SCC scale are created
# Third, sensitivity analysis, outliers are excluded
# Fourth, descriptives of questionnaires (mean, sd, min, max)
# Fifth, assessment of differences in questionnaires between genders 
# Sixth, Crohnbach's alpha 
# Seventh, descriptives of the sample (age, gender, nationality)

## Empty environment
rm(list = ls())

## Install Packages
install.packages("jtools")
install.packages("tidyr")
install.packages("haven")
install.packages("dplyr")
install.packages("car")
install.packages("psych")  

# Load packages
library(jtools)
library(tidyr)
library(haven)
library(dplyr)
library(car)
library(psych)

# Load data - wave 1 cohort 1 and 2 combined
raw_data <- read_sav(file.choose())

#######################################
### Exclude non-binary participants ###
#######################################
raw_data <- raw_data %>%
  filter(Gender != 2) ### one is not non-binary

###########################################
### Assess completion of questionnaires ###
###########################################

# Subset progress
subset_progress <- raw_data %>%
  filter(Progress != 100)

subject_ids_not_100 <- raw_data %>%
  filter(Progress != 100) %>%
  distinct(SubjectID) %>%
  pull(SubjectID)

# "0109125" -> registered wrong SubjectID. therefore, does NOT need to be excluded
# "0101012" -> registered wrong SubjectID. therefore, does NOT need to be excluded
# "0201199" -> registered wrong SubjectID. therefore, does NOT need to be excluded
# "0403306" -> finished 99%, all important measures, does NOT need to be excluded
# "0405331" -> did not fill in all measures (C1: BSCI_Y & IRI missing), needs to be EXCLUDED!
# "0405338" -> did not fill in all measures (C1: BSCI_Y & IRI missing), needs to be EXCLUDED!
# "0501373" -> did not fill in all measures (C1: BSCI_Y & IRI missing), needs to be EXCLUDED!
# "0703527" -> did not fill in all measures (C2: IRI and SCC missing). needs to be EXCLUDED!
# "0705545" -> did not fill in all measures (C2: SCC missing) --> include still for SC analyses

# Omit 4 progress exclusions from the dataset
excluded_subjects <- c("0405331", "0405338", "0501373", "0703527")
filtered_progress_data <- raw_data %>%
  filter(!SubjectID %in% excluded_subjects)

##############################################################
### Calculate the duration of finishing the questionnaires ###
##############################################################

# Create column with duration in minutes
filtered_progress_data <- filtered_progress_data %>%
  mutate(Duration_in_minutes = Duration__in_seconds_ / 60)
mean(filtered_progress_data$Duration_in_minutes, na.rm = TRUE) # mean duration 35.85311 mins including all participants

# Assess duration of under 10 mins
participants_under_10 <- filtered_progress_data %>%
  filter(Duration_in_minutes <= 10) %>%
  distinct(SubjectID) %>%
  pull(SubjectID)
# SubjectIDs: "0102029" "0107158" "0201199"

subset_duration10 <- filtered_progress_data %>%
  filter(SubjectID %in% participants_under_10)
# "0102029" --> finished in 8 mins. needs to be excluded. See exlusion criteria in the manuscript and preregistration.
# "0107158" --> registered wrong SubjectID. therefore, does NOT need to be excluded
# "0201199" --> registered wrong SubjectID. therefore, does NOT need to be excluded

# Omit progress exclusion from the dataset
excluded_duration_subjects <- c("0102029")
filtered_duration_data <- filtered_progress_data %>%
  filter(!SubjectID %in% excluded_duration_subjects)

# Rename clean data
clean_data <- filtered_duration_data

##############################################################
### Create total scores for the BSCI-Y, IRI, and SCC scale ###
##############################################################

### Sumscore BSCI_Y
total_data <- clean_data %>%
  mutate(BSCI_Y_total = rowSums(select(., BSCI_Y_1, BSCI_Y_2, BSCI_Y_3, BSCI_Y_4, BSCI_Y_5,
                                       BSCI_Y_6, BSCI_Y_7, BSCI_Y_8, BSCI_Y_9, BSCI_Y_10,
                                       BSCI_Y_11, BSCI_Y_12, BSCI_Y_13, BSCI_Y_14, BSCI_Y_15,
                                       BSCI_Y_16, BSCI_Y_17, BSCI_Y_18, BSCI_Y_19, BSCI_Y_20), 
                                na.rm = TRUE))

### IRI

# Items 3, 4, 13, 14, 15, 18, 19 need to be reverse coded
total_data <- total_data %>%
  mutate(
    IRI_3_RV  = 4 - IRI_3_RV,
    IRI_4_RV  = 4 - IRI_4_RV,
    IRI_13_RV = 4 - IRI_13_RV,
    IRI_14_RV = 4 - IRI_14_RV,
    IRI_15_RV = 4 - IRI_15_RV,
    IRI_18_RV = 4 - IRI_18_RV,
    IRI_19_RV = 4 - IRI_19_RV
  )

# Perspective taking subscale: 3_RV, 8, 11, 15_RV, 21, 25, 28
total_data <- total_data %>%
  mutate(PT_IRI_total = rowSums(select(., IRI_3_RV, IRI_8, IRI_11, IRI_15_RV, IRI_21, IRI_25, IRI_28), na.rm = TRUE))

# Empathic concern subscale: 2, 4_RV, 9, 14_RV, 18_RV, 20, 22
total_data <- total_data %>%
  mutate(EC_IRI_total = rowSums(select(., IRI_2, IRI_4_RV, IRI_9, IRI_14_RV, IRI_18_RV, IRI_20, IRI_22), na.rm = TRUE))

# Sumscore IRI (PT + EC subscales)
total_data <- total_data %>%
  mutate(IRI_total = EC_IRI_total + PT_IRI_total)

### SCC scale

# Items 1,2,3,4,5,7,8,9,10,12 need to be reverse coded (all except 6 & 11)
total_data <- total_data %>%
  mutate(
    SCC_1  = 6 - SCC_1,
    SCC_2  = 6 - SCC_2,
    SCC_3  = 6 - SCC_3,
    SCC_4  = 6 - SCC_4,
    SCC_5  = 6 - SCC_5,
    SCC_7  = 6 - SCC_7,
    SCC_8  = 6 - SCC_8,
    SCC_9  = 6 - SCC_9,
    SCC_10 = 6 - SCC_10,
    SCC_12 = 6 - SCC_12
  )

# Sumscore SCC
total_data <- total_data %>%
  mutate(SCC_total = rowSums(select(., SCC_1, SCC_2, SCC_3, SCC_4, SCC_5, SCC_6,
                                    SCC_7, SCC_8, SCC_9, SCC_10, SCC_11, SCC_12), 
                             na.rm = TRUE))


############################
### Sensitivity analyses ###
############################

### Assess BSCI_Y and IRI scores in the full sample (WITHOUT SCC SCALE)
sensitivity_data_fullsample <- total_data %>%
  select(SubjectID, BSCI_Y_total, IRI_total)

summary(sensitivity_data_fullsample)

sensitivity_data_fullsample <- sensitivity_data_fullsample %>%
  mutate(
    z_bsc = as.numeric(scale(BSCI_Y_total)),
    z_iri = as.numeric(scale(IRI_total)),
    outlier_bsc = abs(z_bsc) > 3,
    outlier_iri = abs(z_iri) > 3,
    is_outlier = outlier_bsc | outlier_iri
  )

outlier_subjects <- sensitivity_data_fullsample %>%
  filter(is_outlier == TRUE) %>%
  pull(SubjectID)

outlier_info_fullsample <- sensitivity_data_fullsample %>%
  filter(is_outlier) %>%
  select(SubjectID, BSCI_Y_total, IRI_total, z_bsc, z_iri, outlier_bsc, outlier_iri)

# SubjectID "0501436" shows outlying scores for the IRI

### Assess SCC scale scores in the cohort 2 
sensitivity_data_c2 <- total_data %>%
  select(SubjectID, Cohort, SCC_total)
sensitivity_data_c2 <- sensitivity_data_c2 %>%
  filter(Cohort != 1)

summary(sensitivity_data_c2)

sensitivity_data_c2 <- sensitivity_data_c2 %>%
  mutate(
    z_scc = as.numeric(scale(SCC_total)),
    outlier_scc = abs(z_scc) > 3,
    is_outlier = outlier_scc 
  )

outlier_info_c2 <- sensitivity_data_c2 %>%
  filter(is_outlier) %>%
  select(SubjectID, z_scc, outlier_scc)

outlier_scc_data <- sensitivity_data_c2 %>%
  filter(is_outlier) %>%
  select(SubjectID, SCC_total)

table(sensitivity_data_c2$is_outlier)

# SCC scale: no outliers
# SubjectID 0705545 did not perform the SCC scale

#####################################################
### Remove outliers based on sensitivity analyses ###
#####################################################

# Omit outlier exclusion from the dataset
# SubjectID "0501436"

excluded_sensitivity_subjects <- c("0501436")
final_data <- total_data %>%
  filter(!SubjectID %in% excluded_sensitivity_subjects)

##################################
### Create subsets data frames ###
##################################

# Filter cohort 2
final_data_c2 <- subset(total_data, Cohort == 2)
# Verwijder rij met SubjectID 0705545
final_data_c2 <- final_data_c2[final_data_c2$SubjectID != "0705545", ] ### SubjectID did not complete scc

# Save as CSV files
write.csv(final_data, file = "C:/Users/zyo201/OneDrive - Vrije Universiteit Amsterdam/Dokumente/PhD/2. VriJeGeest/Data analysis/total_data_c1c2.csv", row.names = FALSE)
write.csv(final_data_c2, file = "C:/Users/zyo201/OneDrive - Vrije Universiteit Amsterdam/Dokumente/PhD/2. VriJeGeest/Data analysis/total_data_c2.csv", row.names = FALSE)

###################################
### Descriptives questionnaires ###
###################################

# Open dataset
library(readr)
final_data <- read_csv("total_data_c1c2.csv")
View(final_data)
final_data$Gender <- factor(final_data$Gender, labels = c("Male", "Female"))

library(readr)
final_data_c2 <- read_csv("total_data_c2.csv")
View(final_data_c2)
final_data_c2$Gender <- factor(final_data_c2$Gender, labels = c("Male", "Female"))

### BSCI-Y
mean(final_data$BSCI_Y_total)
sd(final_data$BSCI_Y_total)
summary(final_data$BSCI_Y_total)

final_data %>%
  group_by(Gender) %>%
  summarise(
    Mean = sprintf("%.2f", mean(BSCI_Y_total, na.rm = TRUE)),
    SD = sprintf("%.2f", sd(BSCI_Y_total, na.rm = TRUE)),
    Min = sprintf("%.2f", min(BSCI_Y_total, na.rm = TRUE)),
    Max = sprintf("%.2f", max(BSCI_Y_total, na.rm = TRUE)),
    Median = sprintf("%.2f", median(BSCI_Y_total, na.rm = TRUE)),
    N = n()
  )

# Check assumptions for t-test
# Normality per gender
shapiro.test(final_data$BSCI_Y_total[final_data$Gender == "Male"])  # boys --> p-value = 0.03518
shapiro.test(final_data$BSCI_Y_total[final_data$Gender == "Female"])  # girls --> p-value = 0.01244

# Homogeneity of variances
leveneTest(BSCI_Y_total ~ as.factor(Gender), data = final_data) # 0.5694

# Non-parametric test
wilcox.test(BSCI_Y_total ~ Gender, data = final_data)


### IRI (full sample)
mean(final_data$IRI_total)
sd(final_data$IRI_total)
summary(final_data$IRI_total)

final_data %>%
  group_by(Gender) %>%
  summarise(
    Mean = sprintf("%.2f", mean(IRI_total, na.rm = TRUE)),
    SD = sprintf("%.2f", sd(IRI_total, na.rm = TRUE)),
    Min = sprintf("%.2f", min(IRI_total, na.rm = TRUE)),
    Max = sprintf("%.2f", max(IRI_total, na.rm = TRUE)),
    Median = sprintf("%.2f", median(IRI_total, na.rm = TRUE)),
    N = n()
  )

# Check assumptions for t-test
# Normality per group
shapiro.test(final_data$IRI_total[final_data$Gender == "Male"])  # boys --> p-value = 0.0194
shapiro.test(final_data$IRI_total[final_data$Gender == "Female"])  # girls --> p-value = 0.4646

# Homogeneity of variances
leveneTest(IRI_total ~ as.factor(Gender), data = final_data) # 0.6682

# Non-parametric test
wilcox.test(IRI_total ~ Gender, data = final_data)


### IRI (subset)
mean(final_data_c2$IRI_total)
sd(final_data_c2$IRI_total)
summary(final_data_c2$IRI_total)

final_data_c2 %>%
  group_by(Gender) %>%
  summarise(
    Mean = sprintf("%.2f", mean(IRI_total, na.rm = TRUE)),
    SD = sprintf("%.2f", sd(IRI_total, na.rm = TRUE)),
    Min = sprintf("%.2f", min(IRI_total, na.rm = TRUE)),
    Max = sprintf("%.2f", max(IRI_total, na.rm = TRUE)),
    Median = sprintf("%.2f", median(IRI_total, na.rm = TRUE)),
    N = n()
  )

# Check assumptions for t-test
# Normality per group
shapiro.test(final_data_c2$IRI_total[final_data$Gender == "Male"])  # boys --> p-value = 0.3867
shapiro.test(final_data_c2$IRI_total[final_data$Gender == "Female"])  # girls --> p-value = 0.4133

# Homogeneity of variances
leveneTest(IRI_total ~ as.factor(Gender), data = final_data_c2) # 0.8914

# t-test
t.test(IRI_total ~ Gender, data = final_data_c2, var.equal = TRUE)  # if Levene's p > .05


### SCC scale
mean(final_data_c2$SCC_total)
sd(final_data_c2$SCC_total)
summary(final_data_c2$SCC_total)

final_data_c2 %>%
  group_by(Gender) %>%
  summarise(
    Mean = sprintf("%.2f", mean(SCC_total, na.rm = TRUE)),
    SD = sprintf("%.2f", sd(SCC_total, na.rm = TRUE)),
    Min = sprintf("%.2f", min(SCC_total, na.rm = TRUE)),
    Max = sprintf("%.2f", max(SCC_total, na.rm = TRUE)),
    Median = sprintf("%.2f", median(SCC_total, na.rm = TRUE)),
    N = n()
  )


# Check assumptions for t-test
# Normality per group
shapiro.test(final_data_c2$SCC_total[final_data$Gender == "Male"])  # boys --> p-value = 0.5806
shapiro.test(final_data_c2$SCC_total[final_data$Gender == "Female"])  # girls --> p-value = 0.809

# Homogeneity of variances
leveneTest(SCC_total ~ as.factor(Gender), data = final_data_c2) # 0.4416

# t-test (if Levene's p > .05)
t.test(SCC_total ~ Gender, data = final_data_c2, var.equal = TRUE)  


#########################
### Crohnbach's alpha ###
#########################

bsci_items <- final_data %>%
  select(BSCI_Y_1, BSCI_Y_2, BSCI_Y_3, BSCI_Y_4, BSCI_Y_5,
         BSCI_Y_6, BSCI_Y_7, BSCI_Y_8, BSCI_Y_9, BSCI_Y_10,
         BSCI_Y_11, BSCI_Y_12, BSCI_Y_13, BSCI_Y_14, BSCI_Y_15,
         BSCI_Y_16, BSCI_Y_17, BSCI_Y_18, BSCI_Y_19, BSCI_Y_20)

iri_items <- final_data %>%
  select(IRI_3_RV, IRI_8, IRI_11, IRI_15_RV, IRI_21, IRI_25, IRI_28,   # PT_IRI items
         IRI_2, IRI_4_RV, IRI_9, IRI_14_RV, IRI_18_RV, IRI_20, IRI_22) # EC_IRI items

iri_pt_items <- final_data %>%
  select(IRI_3_RV, IRI_8, IRI_11, IRI_15_RV, IRI_21, IRI_25, IRI_28)

iri_ec_items <- final_data %>%
  select(IRI_2, IRI_4_RV, IRI_9, IRI_14_RV, IRI_18_RV, IRI_20, IRI_22)

scc_items <- final_data_c2 %>%
  select(SCC_1, SCC_2, SCC_3, SCC_4, SCC_5, SCC_7, SCC_8, SCC_9, SCC_10, SCC_12)

alpha(bsci_items) # 0.9 
alpha(iri_items) #0.79
alpha(iri_ec_items) #0.67
alpha(iri_pt_items) #0.73 
alpha(scc_items) #0.88

####################
### DESCRIPTIVES ###
####################

### FULL SAMPLE

### Age
mean(final_data$Age)
sd(final_data$Age)
summary(final_data$Age)
table(floor(final_data$Age))

final_data %>%
  group_by(Gender) %>%
  summarise(
    Mean = sprintf("%.2f", mean(Age, na.rm = TRUE)),
    SD = sprintf("%.2f", sd(Age, na.rm = TRUE)),
    Min = sprintf("%.2f", min(Age, na.rm = TRUE)),
    Max = sprintf("%.2f", max(Age, na.rm = TRUE)),
    Median = sprintf("%.2f", median(Age, na.rm = TRUE)),
    N = n()
  )

final_data_c2 %>%
  group_by(Gender) %>%
  summarise(
    Mean = sprintf("%.2f", mean(Age, na.rm = TRUE)),
    SD = sprintf("%.2f", sd(Age, na.rm = TRUE)),
    Min = sprintf("%.2f", min(Age, na.rm = TRUE)),
    Max = sprintf("%.2f", max(Age, na.rm = TRUE)),
    Median = sprintf("%.2f", median(Age, na.rm = TRUE)),
    N = n()
  )

### Gender
table(final_data$Gender)
table(raw_data$Gender)
table(final_data_c2$Gender)

# Educational track
table(final_data$Education_level)
table(final_data$Education_year)

# Nationality 
# 1 = Nederlands; 2 = Turks; 3 = Marokkaans; 4 = Surinaams; 5 = Indonesisch; 6 = Duits; 7 = Pools; 9 = anders, namelijk:
table(final_data$Nationality_1)
table(final_data$Nationality_2)
table(final_data$Nationality_3)
table(final_data$Nationality_4)
table(final_data$Nationality_5)
table(final_data$Nationality_6)
table(final_data$Nationality_7)
table(final_data$Nationality_8)
table(final_data$Nationality_9)
table(final_data$Nationality_9_TEXT)




