

# Load necessary libraries
library(tidyverse)
library(ggplot2)
library(forcats)  # For factor reordering
library(readxl)
library(caret)
library(naniar) # Missing values visualisation
library(caret)



mcollect1 <- read_excel("D:/DiskD/Master_program/Thesis2025/Data/Original_data/first_collection.xlsx", 
                        sheet = "maternal")

mcollect2 <- read_excel("D:/DiskD/Master_program/Thesis2025/Data/Original_data/Second_collection.xlsx", 
                        sheet = "maternal")


################################################################################
################################# Data cleaning ################################
################################################################################



#-------------------First questionnaire data collection -----------------------#



# Adjust the modality

mcollect1 <- mcollect1 %>%
  mutate(across(c(2,3,6,18,19,20,22,24,25), ~ case_when(
    . %in% c("yes", "Yes") ~ "YES",
    . %in% c("no", "No") ~ "NO",
    TRUE ~ .
  )))

# Replace the 0 in numeric variable by NA

mcollect1 <- mcollect1 %>%
  mutate(across(c(12:17), ~ na_if(., 0)))

## Replace the value, considering the first variable nulliparity
mcollect1 <- mcollect1 %>%
  mutate(MPREGNANCY = if_else(
    row_number() <= 8,                                   # only first 8 rows
    case_when(
      nulliparity == "no"  ~ "YES",                      # if nulliparity = no → YES
      nulliparity == "yes" ~ "NO",                       # if nulliparity = yes → NO
      TRUE ~ MPREGNANCY                                  # otherwise keep old value
    ),
    MPREGNANCY                                           # for rows > 8, keep unchanged
  ))

mcollect1 <- mcollect1 %>%
  mutate(DIAGNOSIS = case_when(
    DIAGNOSIS %in% c("Severe preeclampsia", "severe_preeclampsia") ~ "Severe Preeclampsia",
    TRUE ~ DIAGNOSIS
  ))

#------------------- Second questionnaire data collection ---------------------#

# Rearranging the modalities 
mcollect2 <- mcollect2 %>%
  mutate(across(c(2,3,6,18,19,20,22,24,25), ~ case_when(
    . %in% c("yes", "Yes") ~ "YES",
    . %in% c("no", "No") ~ "NO",
    TRUE ~ .
  )))

# Replace the 0 in numeric variable by NA

mcollect2 <- mcollect2 %>%
  mutate(across(c(12:17), ~ na_if(., 0)))


mcollect2 <- mcollect2 %>%
  mutate(DIAGNOSIS = case_when(
    DIAGNOSIS %in% c("Severe preeclampsia", "severe_preeclampsia") ~ "Severe Preeclampsia",
    TRUE ~ DIAGNOSIS
  ))
#------------------- Merging data ---------------------#


# find common columns
common_vars <- intersect(names(mcollect1), names(mcollect2))

# bind the datasets keeping only common columns
merged <- bind_rows(
  dplyr::select(mcollect1, all_of(common_vars)),
  dplyr::select(mcollect2, all_of(common_vars))
)

# Creates the variables GA in day for the Gestational age
merged <- merged %>%
  mutate(
    GA_DAYS = if_else(is.na(GA_DAYS), 0, GA_DAYS),   # replace NA by 0
    GA = GA_DAYS + GA_WEEK * 7                       # convert weeks → days, add to GA_DAYS
  )


# Converting the type of complications in factor and replace NA by 0
# Also remove the old  variable GA_WEEK and GA_DAYS
merged <- merged %>%
  mutate(across(c(26:33), ~ if_else(is.na(.), 0, .))) %>%     # replace NA by 0
  mutate(across(c(26:33), as.factor)) %>%                     # convert to factor
  dplyr::select(-GA_WEEK, -GA_DAYS)                               # remove variables

# Particularly modify the variable for other complication
merged <- merged %>%
  mutate(OCOMPLICATIONS = as.character(OCOMPLICATIONS)) %>%
  mutate(OCOMPLICATIONS = if_else(is.na(OCOMPLICATIONS), "0", "1")) %>%
  mutate(OCOMPLICATIONS = as.factor(OCOMPLICATIONS))

## Converting all the character in factor

merged <- merged %>%
  mutate(across(where(is.character), as.factor))


# Visualize now the NA variable

vis_miss(merged)





#----------------------------  COMORBIDITY -------------------------------------#


# Replacing all the Unknown comorbidity by 0 and 1 for the known
merged <- merged %>%
  mutate(
    COMORBIDITY = if_else(is.na(COMORBIDITY), "Unknown", as.character(COMORBIDITY)), # step 1
    COMORBIDITY = if_else(COMORBIDITY == "Unknown", "0", "1"),                       # step 2 & 3
    COMORBIDITY = as.factor(COMORBIDITY)                                           # back to factor
  )


#----------------------------  CREATININE -------------------------------------#
# Regarding the percentage of missing value in Creatinine, we should remove it
merged <- merged[,c(-7,-15)]





# Now we should remove outliers and non logic values, 
# regarding certain variables



#--------------------------  MCOMPLICATIONS ----------------------------------#


#  Remove rows with NA in MCOMPLICATIONS
merged <- merged %>%
  filter(!is.na(MCOMPLICATIONS))


#------------------------------- DIAGNOSIS-- ----------------------------------#


# Correct DIAGNOSIS spelling
merged <- merged %>%
  mutate(DIAGNOSIS = case_when(
    DIAGNOSIS %in% c("Severe preeclampsia", "severe_preeclampsia") ~ "Severe Preeclampsia",
    TRUE ~ DIAGNOSIS
  ))


#------------------------------- PLATELET--------------------------------------#
# Since there are only 6% of missing values, we gonna impute by the mean and filter
# to take only logic values

# Compute mean ignoring 0 and NA
mean_platelet <- merged %>%
  filter(!is.na(PLATELET)) %>%
  summarise(mean_val = mean(PLATELET)) %>%
  pull(mean_val)
# platelet_upper_limit <- quantile(merged$PLATELET, 0.99, na.rm = TRUE) 

merged <- merged %>%
  mutate(
    PLATELET = if_else(is.na(PLATELET) | PLATELET == 0, mean_platelet, PLATELET)
  ) 

#------------------------------- GA -------------------------------------------#

ga_upper_limit <- quantile(merged$GA, 0.99, na.rm = TRUE)  
ga_lower_limit <- quantile(merged$GA ,0.1, na.rm = TRUE)
merged <- merged %>%
  filter(GA <= ga_upper_limit  & GA >= ga_lower_limit )




#------------------------------- Women age ------------------------------------#

merged <- merged %>%
  filter(AGE >= 15 &  AGE<= 60)


#------------------------------- NCHILDREN ------------------------------------#
merged <- merged %>%
  filter(NCHILDREN > 0 &  NCHILDREN <= 3)

#-----------------------------TEMPERATURE  ------------------------------------#
# Compute mean ignoring 0 and NA
mean_temp <- merged %>%
  filter(!is.na(TEMPERATURE) & TEMPERATURE >= 39.80) %>%
  summarise(mean_val = mean(TEMPERATURE)) %>%
  pull(mean_val)

temp_upper_limit <- quantile(merged$TEMPERATURE, 0.99, na.rm = TRUE) 
temp_lower_limit <- quantile(merged$TEMPERATURE,0.1, na.rm = TRUE)

merged <- merged %>%
  mutate(
    TEMPERATURE = if_else(is.na(TEMPERATURE) | TEMPERATURE == 0, mean_temp, TEMPERATURE )
  ) %>%
  filter( TEMPERATURE >= temp_lower_limit & TEMPERATURE <= temp_upper_limit  ) 



#----------------------------- PULSE  ------------------------------------#


# Compute mean ignoring 0 and NA
mean_pulse <- merged %>%
  filter(!is.na(PULSE) & PULSE >= 140) %>%
  summarise(mean_val = mean(PULSE)) %>%
  pull(mean_val)

pulse_upper_limit <- quantile(merged$PULSE, 0.99, na.rm = TRUE) 


merged <- merged %>%
  mutate(
    PULSE = if_else(is.na(PULSE) | PULSE == 0, mean_pulse, PULSE )
  ) %>% filter(PULSE <= pulse_upper_limit & PULSE >= 70)



#----------------------------- DIASTOLIC  ------------------------------------#


DIASTOLI_upper_limit <- quantile(merged$DIASTOLIC , 0.99, na.rm = TRUE)
DIASTOLI_lower_limit <- quantile(merged$DIASTOLIC ,0.1, na.rm = TRUE)

merged <- merged %>%
  filter(DIASTOLIC >= DIASTOLI_lower_limit & DIASTOLIC <= DIASTOLI_upper_limit )

#----------------------------- SYSTOLIC  ------------------------------------#



# -----------------------------
#  Age recoding into 3 classes for cross-tab with MCOMPLICATIONS
# -----------------------------
merged <- merged %>%
  mutate(
    AGE_GROUP = case_when(
      AGE < 25 ~ "<25",
      AGE >= 20 & AGE <= 34 ~ "25-34",
      AGE >= 35 ~ ">=35"
    )
  )

merged$AGE_GROUP <- as.factor(merged$AGE_GROUP)


#---------------------------- Rhesus-------------------------------------#

merged <- merged %>%
  mutate(across(c(8), ~ case_when(
    . %in% c("Minus") ~ "Negative",
    . %in% c("Plus") ~ "Positive",
    TRUE ~ .
  )))


###########################

# Define the complication variables to check
complication_vars <- c(
  "ECLAMPSIA",
  "BLOOD_TRANSFUSION",
  "HEPATIC_DYSFUNCTION",
  "PLACENTA_ABRUPTION",
  "ANTEPARTUM_HEMORRHAGE",
  "POSTPARTUM_HEMORRHAGE",
  "MICUA",
  "TONIC_CLONIC"
)

# Create a copy of the original data
merged_clean <- merged

# Data cleaning logic
# Step 1: Identify rows where MCOMPLICATIONS is "YES"
yes_complications <- which(merged_clean$MCOMPLICATIONS == "YES")

# Step 2: For each row with MCOMPLICATIONS = "YES", check if at least one complication variable = 1
for (i in yes_complications) {
  # Check if at least one complication variable equals 1
  has_complication <- any(merged_clean[i, complication_vars] == "1", na.rm = TRUE)
  
  # If no complication is found, change MCOMPLICATIONS to "NO"
  if (!has_complication) {
    merged_clean$MCOMPLICATIONS[i] <- "NO"
    
    # Set all complication variables to 0
    merged_clean[i, complication_vars] <- "0"
    
    # Set OCOMPLICATIONS to 0
    merged_clean$OCOMPLICATIONS[i] <- "0"
  }
}

# Display summary of changes
cat("Data cleaning completed.\n")
cat("Original MCOMPLICATIONS summary:\n")
print(table(merged$MCOMPLICATIONS, useNA = "ifany"))
cat("\nCleaned MCOMPLICATIONS summary:\n")
print(table(merged_clean$MCOMPLICATIONS, useNA = "ifany"))

# Optional: View rows that were changed
# You can uncomment this to see which rows were modified
#changed_rows <- yes_complications[!(yes_complications %in% which(df$MCOMPLICATIONS == "YES"))]
#if (length(changed_rows) > 0) {
 #   cat("\nRows that were changed from YES to NO:\n")
 #   print(changed_rows)
 # }

summary(merged_clean)
merged_clean
df <- merged_clean



prepare_data <- function(df) {
  
  # Create a copy to avoid modifying original
  data <- df
  
  # Convert categorical variables to factors
  categorical_vars <- c("MPREGNANCY", "PARITY", "REFERRED", "DIAGNOSIS", 
                        "COMORBIDITY", "BLOOD", "RHESUS", "MgSO4", 
                        "LOXEN", "ALDOMET", "OTREATMENT", "CESAREAN", 
                        "AGE_GROUP", "MCOMPLICATIONS")
  
  data[categorical_vars] <- lapply(data[categorical_vars], as.factor)
  
  # Ensure numeric variables are numeric
  numeric_vars <- c("AGE", "SYSTOLIC", "DIASTOLIC", "TEMPERATURE", 
                    "PULSE", "PLATELET", "GA", "NCHILDREN")
  
  data[numeric_vars] <- lapply(data[numeric_vars], as.numeric)
  
  return(data)
}

df <- prepare_data(df)
# Mean Arterial Pressure (MAP) - critical predictor
# Pulse Pressure - indicator of arterial stiffness

# Complete treatment (MgSO4 + antihypertensive)

# 
# df <-  df %>% 
#   mutate(
#          PULSE_PRESSURE = SYSTOLIC - DIASTOLIC,
#          COMPLETE_TX = as.factor(ifelse(MgSO4 == "YES" & 
#                                           (LOXEN == "YES" | ALDOMET == "YES"), "YES", "NO"))
#   )

colnames(df)

df <- df[,c(2:5, 7:13,15, 16,18,19, 21, 32,33)]

# computing proportion for each modality
class_proportions <- prop.table(table(df$MCOMPLICATIONS))

df <-  df   %>%
 filter(DIAGNOSIS != "Preeclampsia" )
 count(df)




df <- df %>%
  mutate(  across(where(~ all(. %in% c("YES", "NO"))),
                ~ ifelse(. == "YES", 1, 0)))


prepare_data1 <- function(df) {
  
  # Create a copy to avoid modifying original
  data <- df
  
  # Convert categorical variables to factors
  categorical_vars <- c("MPREGNANCY", "PARITY", "REFERRED", "DIAGNOSIS", 
                         "BLOOD", "RHESUS", 
                        "LOXEN", "ALDOMET",  "CESAREAN", 
                        "AGE_GROUP", "MCOMPLICATIONS" )
  
  data[categorical_vars] <- lapply(data[categorical_vars], as.factor)
  
  # Ensure numeric variables are numeric
  numeric_vars <- c( "SYSTOLIC", "DIASTOLIC", "TEMPERATURE", 
                    "PULSE", "PLATELET", "GA", "NCHILDREN")
  
  data[numeric_vars] <- lapply(data[numeric_vars], as.numeric)
  
  return(data)
}




df <- prepare_data1(df)





levels(df$MCOMPLICATIONS) <- c("NO", "YES")



df$RHESUS <- df$RHESUS %>%
  fct_recode(
    "0" = "Negative",
    "1" = "Positive",)

######### One hot encoded for variable with more than 2 categories

#one_hot_encoded1 <- model.matrix(~ df$DIAGNOSIS- 1, df)
one_hot_encoded2 <- model.matrix(~ df$BLOOD - 1, df)



colnames(one_hot_encoded2) <-c("B0", "B1", 
                               "B2", "B3")

data1 <- cbind(df, one_hot_encoded2)
sum(is.na(data1))

colnames(data1)

data1 <-data1[,-5]
#data1 <-data1[,-4]
# Diviser les données en entraînement et test
set.seed(123)
train_index <- createDataPartition(data1$MCOMPLICATIONS, p = 0.80, list = FALSE)

train_data <- data1[train_index, ]
test_data <- data1[-train_index, ]

test_data$MCOMPLICATIONS
train_data$MCOMPLICATIONS
