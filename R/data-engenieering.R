# ============================================================================
# Feature Engineering Pipeline for Preeclampsia Complication Prediction
# ============================================================================

library(dplyr)
library(caret)
library(e1071)
library(recipes)

# ============================================================================
# 1. INITIAL DATA PREPARATION
# ============================================================================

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

# ============================================================================
# 2. ADVANCED FEATURE ENGINEERING
# ============================================================================

engineer_features <- function(data) {
  
  data_eng <- data %>%
    mutate(
      # ----- Blood Pressure Features -----
      # Mean Arterial Pressure (MAP) - critical predictor
      MAP = (SYSTOLIC + 2 * DIASTOLIC) / 3,
      
      # Pulse Pressure - indicator of arterial stiffness
      PULSE_PRESSURE = SYSTOLIC - DIASTOLIC,
      
      # Hypertension severity categories
      HTN_SEVERITY = case_when(
        SYSTOLIC >= 160 | DIASTOLIC >= 110 ~ "severe",
        SYSTOLIC >= 140 | DIASTOLIC >= 90 ~ "moderate",
        TRUE ~ "mild"
      ),
      
      # Binary severe hypertension flag
      SEVERE_HTN = as.factor(ifelse(SYSTOLIC >= 160 | DIASTOLIC >= 110, "YES", "NO")),
      
      # ----- Clinical Risk Scores -----
      # Modified shock index (Pulse/Systolic)
      SHOCK_INDEX = PULSE / SYSTOLIC,
      
      # Platelet abnormality flag (thrombocytopenia)
      LOW_PLATELET = as.factor(ifelse(PLATELET < 100, "YES", "NO")),
      
      # Temperature abnormality
      TEMP_ABNORMAL = as.factor(ifelse(TEMPERATURE < 36 | TEMPERATURE > 38, "YES", "NO")),
      
      # Tachycardia flag
      TACHYCARDIA = as.factor(ifelse(PULSE > 100, "YES", "NO")),
      
      # ----- Pregnancy-Related Features -----
      # Preterm delivery risk
      PRETERM = as.factor(ifelse(GA < 259, "YES", "NO")),  # <37 weeks
      
      # Very preterm
      VERY_PRETERM = as.factor(ifelse(GA < 224, "YES", "NO")),  # <32 weeks
      
      # Multiple pregnancy risk
      MULTIPLE_PREG = as.factor(ifelse(MPREGNANCY == "YES" | NCHILDREN > 1, "YES", "NO")),
      
 
      
      
      # ----- Age-Related Features -----
      # Advanced maternal age
      ADVANCED_AGE = as.factor(ifelse(AGE >= 35, "YES", "NO")),
      
      # Young maternal age
      YOUNG_AGE = as.factor(ifelse(AGE < 20, "YES", "NO")),
      
      # Age risk categories
      AGE_RISK = case_when(
        AGE < 20 ~ "high_risk_young",
        AGE >= 35 ~ "high_risk_old",
        TRUE ~ "normal"
      ),
      
      # ----- Treatment Intensity Score -----
      # Count of medications administered
      TREATMENT_COUNT = as.numeric(MgSO4 == "YES") + 
        as.numeric(LOXEN == "YES") + 
        as.numeric(ALDOMET == "YES"),
      
      # Any antihypertensive given
      ANY_ANTIHTN = as.factor(ifelse(LOXEN == "YES" | ALDOMET == "YES", "YES", "NO")),
      
      # Complete treatment (MgSO4 + antihypertensive)
      COMPLETE_TX = as.factor(ifelse(MgSO4 == "YES" & 
                                       (LOXEN == "YES" | ALDOMET == "YES"), "YES", "NO")),
      
      # ----- Composite Risk Factors -----
      # Severe preeclampsia criteria count
      SEVERE_CRITERIA = as.numeric(SYSTOLIC >= 160 | DIASTOLIC >= 110) +
        as.numeric(PLATELET < 100) +
        as.numeric(PULSE > 100),
      
      # Overall risk score (0-10 scale)
      RISK_SCORE = as.numeric(SYSTOLIC >= 160 | DIASTOLIC >= 110) * 3 +
        as.numeric(PLATELET < 100) * 2 +
        as.numeric(GA < 259) * 2 +
        as.numeric(AGE < 20 | AGE >= 35) * 1 +
        as.numeric(REFERRED == "YES") * 1 +
        as.numeric(MPREGNANCY == "YES") * 1,
      
      # High risk flag
      HIGH_RISK = as.factor(ifelse(RISK_SCORE >= 5, "YES", "NO")),
      
      # ----- Interaction Features -----
      # Age-Parity interaction
      AGE_PARITY_INTER = AGE * as.numeric(PARITY),
      
      # MAP-Platelet interaction
      MAP_PLATELET_INTER = MAP * PLATELET,
      
      # Gestational age - Blood pressure interaction
      GA_HTN_INTER = GA * SYSTOLIC
    ) %>%
    # Convert new categorical features to factors
    mutate(across(c(HTN_SEVERITY, AGE_RISK), as.factor))
  
  return(data_eng)
}

# # ============================================================================
# # 3. DATA PREPROCESSING FOR SVM
# # ============================================================================
# 
# preprocess_for_svm <- function(data, target_var = "MCOMPLICATIONS") {
#   
#   # Remove outcome variables that shouldn't be predictors
#   outcome_vars <- c("MDEATH", "IDEATH")  # Remove death outcomes as predictors
#   
#   data_model <- data %>%
#     select(-any_of(outcome_vars))
#   
#   # Identify numeric and categorical predictors
#   numeric_predictors <- data_model %>%
#     select(where(is.numeric), -all_of(target_var)) %>%
#     names()
#   
#   categorical_predictors <- data_model %>%
#     select(where(is.factor), -all_of(target_var)) %>%
#     names()
#   
#   # Create preprocessing recipe
#   rec <- recipe(as.formula(paste(target_var, "~ .")), data = data_model) %>%
#     # Handle missing values
#     step_impute_median(all_of(numeric_predictors)) %>%
#     step_impute_mode(all_of(categorical_predictors)) %>%
#     # Handle near-zero variance predictors
#     step_nzv(all_predictors()) %>%
#     # Create dummy variables for categorical predictors
#     step_dummy(all_nominal_predictors(), one_hot = FALSE) %>%
#     # Normalize numeric predictors (critical for SVM)
#     step_normalize(all_numeric_predictors()) %>%
#     # Remove highly correlated features
#     step_corr(all_numeric_predictors(), threshold = 0.9)
#   
#   return(rec)
# }
# 
# # ============================================================================
# # 4. COMPLETE PIPELINE FUNCTION
# # ============================================================================
# 
# prepare_modeling_data <- function(df, target_var = "MCOMPLICATIONS", 
#                                   train_ratio = 0.8, seed = 123) {
#   
#   set.seed(seed)
#   
#   # Step 1: Initial preparation
#   cat("Step 1: Preparing data...\n")
#   data_prep <- prepare_data(df)
#   
#   # Step 2: Feature engineering
#   cat("Step 2: Engineering features...\n")
#   data_eng <- engineer_features(data_prep)
#   
#   # Step 3: Split data
#   cat("Step 3: Splitting data...\n")
#   trainIndex <- createDataPartition(data_eng[[target_var]], 
#                                     p = train_ratio, 
#                                     list = FALSE)
#   
#   train_data <- data_eng[trainIndex, ]
#   test_data <- data_eng[-trainIndex, ]
#   
#   # Step 4: Create and prep recipe
#   cat("Step 4: Creating preprocessing recipe...\n")
#   rec <- preprocess_for_svm(train_data, target_var)
#   
#   # Prep recipe on training data
#   rec_prepped <- prep(rec, training = train_data)
#   
#   # Apply transformations
#   train_processed <- bake(rec_prepped, new_data = train_data)
#   test_processed <- bake(rec_prepped, new_data = test_data)
#   
#   cat("Data preparation complete!\n")
#   cat("Training set size:", nrow(train_processed), "\n")
#   cat("Test set size:", nrow(test_processed), "\n")
#   cat("Number of features:", ncol(train_processed) - 1, "\n")
#   
#   return(list(
#     train = train_processed,
#     test = test_processed,
#     recipe = rec_prepped,
#     original_train = train_data,
#     original_test = test_data
#   ))
# }
# 
# # ============================================================================
# # 5. USAGE EXAMPLE
# # ============================================================================
# 
# # Prepare your data
# # model_data <- prepare_modeling_data(df, target_var = "MCOMPLICATIONS")
# 
# # Access the prepared datasets
# # train_data <- model_data$train
# # test_data <- model_data$test
# 
# # Train SVM with optimized parameters for imbalanced data
# # ctrl <- trainControl(
# #   method = "cv",
# #   number = 10,
# #   classProbs = TRUE,
# #   summaryFunction = twoClassSummary,
# #   sampling = "smote"  # Handle class imbalance
# # )
# #
# # svm_model <- train(
# #   MCOMPLICATIONS ~ .,
# #   data = train_data,
# #   method = "svmRadial",
# #   trControl = ctrl,
# #   metric = "ROC",
# #   tuneLength = 10
# # )