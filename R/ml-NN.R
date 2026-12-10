# ==========================================
# LOAD REQUIRED LIBRARIES
# ==========================================

library(caret)
library(pROC)
library(keras)          # For deep learning
library(tensorflow)     # Backend for keras
library(lightgbm)       # LightGBM
library(gbm)            # For caret compatibility
library(ggplot2)
library(dplyr)

# Check if data is split
cat("Training set size:", nrow(train_data), "\n")
cat("Test set size:", nrow(test_data), "\n")
cat("Outcome distribution in training:\n")
print(table(train_data$MCOMPLICATIONS))





for(dataset_name in names(datasets)) {
  
  cat("\n", rep("-", 80), "\n", sep = "")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n\n", sep = "")
  
  train_set <- datasets[[dataset_name]]
  
  # ========================================================================
  # 1. Neural network
  # ========================================================================
  
  
  # ==========================================
  # DATA PREPARATION
  # ==========================================
  
  
  train_set  <- train_set  %>%
    mutate(MCOMPLICATIONS=ifelse(MCOMPLICATIONS == "YES", 1, 0))
  test_data <- test_data %>%
    mutate(MCOMPLICATIONS=ifelse(MCOMPLICATIONS == "YES", 1, 0))
  
  # Ensure outcome is factor with proper levels
  train_set $MCOMPLICATIONS <- factor(train_set $MCOMPLICATIONS, 
                                      levels = c("0", "1"),
                                      labels = c("NO", "YES"))
  test_data$MCOMPLICATIONS <- factor(test_data$MCOMPLICATIONS, 
                                     levels = c("0", "1"),
                                     labels = c("NO", "YES"))
  
  # Calculate class weights for imbalanced data
  outcome_table <- table(train_set $MCOMPLICATIONS)
  class_weight_ratio <- outcome_table["NO"] / outcome_table["YES"]
  
  cat("\nClass distribution:\n")
  print(outcome_table)
  cat("\nClass weight ratio:", class_weight_ratio, "\n")
  
  # ==========================================
  # 1. DEEP NEURAL NETWORK (using keras with caret)
  # ==========================================
  
  cat("\n=== IMPLEMENTING DEEP NEURAL NETWORK ===\n")
  
  # Method 1: Using keras directly (more control)
  # ==========================================
  
  # Prepare data - separate features and outcome
  train_features <- train_set  %>% dplyr::select(-MCOMPLICATIONS)
  train_outcome <- as.numeric(train_set $MCOMPLICATIONS == "YES")
  
  test_features <- test_data %>% dplyr::select(-MCOMPLICATIONS)
  test_outcome <- as.numeric(test_data$MCOMPLICATIONS == "YES")
  
  # Scale features (important for neural networks)
  scaler <- preProcess(train_features, method = c("center", "scale"))
  train_scaled <- predict(scaler, train_features)
  test_scaled <- predict(scaler, test_features)
  

  
  # Create scaled dataset for caret
  train_scaled_df <- as.data.frame(train_scaled)
  train_scaled_df$MCOMPLICATIONS <- train_set $MCOMPLICATIONS
  
  test_scaled_df <- as.data.frame(test_scaled)
  test_scaled_df$MCOMPLICATIONS <- test_data$MCOMPLICATIONS
  

  
  # ============================================================================
  # METHOD 1: OPTIMIZED SINGLE HIDDEN LAYER (FASTEST, OFTEN BEST)
  # ============================================================================
  
  cat("Method 1: Single Hidden Layer Neural Network\n")
  
  # Efficient training control
  ctrl <- trainControl(
    method = "cv",
    number = 5,              # Reduced from 10 to save time
    classProbs = TRUE,
    summaryFunction = twoClassSummary,
    savePredictions = "final",
    verboseIter = FALSE,
    allowParallel = FALSE    # Set TRUE if you have parallel backend
  )
  
  # SMART GRID: Small but effective
  # Rule of thumb: hidden units = (input + output) / 2
  n_features <- ncol(train_scaled_df) - 1
  optimal_size <- round((n_features + 2) / 2)
  

  

  # Calculate case weights
  case_weights <- ifelse(train_set$MCOMPLICATIONS == "YES",
                         class_weight_ratio,
                         1.0)
  # Smaller grid for ensemble (it's slower)
  avnnet_grid <- expand.grid(
    size = c(5, 10, 15),               # Fewer sizes
    decay = c(0.01, 0.1, 0.5),         # Fewer decay values
    bag = c(TRUE, FALSE)                # With/without bagging
  )
  
  cat("Grid size:", nrow(avnnet_grid), "combinations\n\n")
  
  set.seed(123)
  avnnet_model <- caret::train(
    MCOMPLICATIONS ~ .,
    data = train_scaled_df,
    method = "avNNet",
    trControl = ctrl,
    tuneGrid = avnnet_grid,
    weights = case_weights,
    repeats = 5,             # Number of neural nets to average
    maxit = 300,             # Reduced for speed
    MaxNWts = 3000,
    trace = FALSE,
    metric = "ROC",
    allowParallel = FALSE
  )
  
  
  
  
  # Predictions
  nnet_pred_prob <- predict(nnet_model, test_data, type = "prob")[,"YES"]
  nnet_pred_class <- predict(nnet_model, test_data,  type = "raw")
  # Evaluate
  nnet_results <- evaluate_model(nnet_pred_prob , nnet_pred_class,
                                    test_data$MCOMPLICATIONS,
                                    "nnet", dataset_name)
  all_results[[paste(dataset_name, "nnet", sep = "_")]] <- nnet_results
  
  
}



cat("\n\n", rep("=", 80), "\n", sep = "")
cat("COMPREHENSIVE RESULTS SUMMARY\n")
cat(rep("=", 80), "\n\n", sep = "")

# Create results dataframe
results_df <- do.call(rbind, lapply(all_results, as.data.frame))
results_df <- results_df[, c("Dataset", "Model", "AUC", "Accuracy", "F1_Score", 
                             "Sensitivity", "Specificity", "PPV", "NPV")]

# Round numeric columns
numeric_cols <- c("AUC", "Accuracy", "F1_Score", "Sensitivity", "Specificity", "PPV", "NPV")
results_df[numeric_cols] <- round(results_df[numeric_cols], 4)

print(results_df)

# ============================================================================
# RESULTS BY DATASET
# ============================================================================

cat("\n\n=== RESULTS BY DATASET ===\n\n")

for(dataset_name in names(datasets)) {
  cat(rep("-", 80), "\n")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n")
  
  dataset_results <- results_df[results_df$Dataset == dataset_name, ]
  dataset_results <- dataset_results[order(-dataset_results$AUC), ]
  
  print(dataset_results[, c("Model", "AUC", "Accuracy", "F1_Score")])
  
  cat("\nBest Model:", dataset_results$Model[1], "\n")
  cat(sprintf("  AUC: %.4f | Accuracy: %.4f | F1: %.4f\n\n",
              dataset_results$AUC[1],
              dataset_results$Accuracy[1],
              dataset_results$F1_Score[1]))
}
library(ggplot2)

# 1. Performance Comparison by Dataset
p1 <- ggplot(results_df, aes(x = Model, y = AUC, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "AUC Comparison: Statistical Models Across Datasets",
       x = "Model", y = "AUC") +
  scale_fill_brewer(palette = "Set2") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red")

print(p1)


# 2. F1-Score Comparison
p2 <- ggplot(results_df, aes(x = Model, y = F1_Score, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "F1-Score Comparison: Statistical Models Across Datasets",
       x = "Model", y = "F1-Score") +
  scale_fill_brewer(palette = "Set2")

print(p2)
ggsave("f1_comparison.png", p2, width = 10, height = 6)

# 3. Accuracy Comparison
p3 <- ggplot(results_df, aes(x = Model, y = Accuracy, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Accuracy Comparison: Statistical Models Across Datasets",
       x = "Model", y = "Accuracy") +
  scale_fill_brewer(palette = "Set2")

cat("\n\n", rep("=", 80), "\n", sep = "")
cat("COMPREHENSIVE RESULTS SUMMARY\n")
cat(rep("=", 80), "\n\n", sep = "")

# Create results dataframe
results_df <- do.call(rbind, lapply(all_results, as.data.frame))
results_df <- results_df[, c("Dataset", "Model", "AUC", "Accuracy", "F1_Score", 
                             "Sensitivity", "Specificity", "PPV", "NPV")]

# Round numeric columns
numeric_cols <- c("AUC", "Accuracy", "F1_Score", "Sensitivity", "Specificity", "PPV", "NPV")
results_df[numeric_cols] <- round(results_df[numeric_cols], 4)

print(results_df)

# ============================================================================
# RESULTS BY DATASET
# ============================================================================

cat("\n\n=== RESULTS BY DATASET ===\n\n")

for(dataset_name in names(datasets)) {
  cat(rep("-", 80), "\n")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n")
  
  dataset_results <- results_df[results_df$Dataset == dataset_name, ]
  dataset_results <- dataset_results[order(-dataset_results$AUC), ]
  
  print(dataset_results[, c("Model", "AUC", "Accuracy", "F1_Score")])
  
  cat("\nBest Model:", dataset_results$Model[1], "\n")
  cat(sprintf("  AUC: %.4f | Accuracy: %.4f | F1: %.4f\n\n",
              dataset_results$AUC[1],
              dataset_results$Accuracy[1],
              dataset_results$F1_Score[1]))
}
library(ggplot2)

# 1. Performance Comparison by Dataset
p1 <- ggplot(results_df, aes(x = Model, y = AUC, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "AUC Comparison: Statistical Models Across Datasets",
       x = "Model", y = "AUC") +
  scale_fill_brewer(palette = "Set2") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red")

print(p1)
ggsave("auc_comparison.png", p1, width = 10, height = 6)

# 2. F1-Score Comparison
p2 <- ggplot(results_df, aes(x = Model, y = F1_Score, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "F1-Score Comparison: Statistical Models Across Datasets",
       x = "Model", y = "F1-Score") +
  scale_fill_brewer(palette = "Set2")

print(p2)
ggsave("f1_comparison.png", p2, width = 10, height = 6)

# 3. Accuracy Comparison
p3 <- ggplot(results_df, aes(x = Model, y = Accuracy, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Accuracy Comparison: Statistical Models Across Datasets",
       x = "Model", y = "Accuracy") +
  scale_fill_brewer(palette = "Set2")

















# Hyperparameter grid for nnet
set.seed(123)
tuneGrid_random <- data.frame(
  size = sample(c(3, 5, 7, 10, 15, 20, 25), 15, replace = TRUE),
  decay = 10^runif(15, -4, -0.5)  # Log-uniform between 0.0001 and 0.316
)

# Calculate case weights
case_weights <- ifelse(train_data$MCOMPLICATIONS == "YES",
                       class_weight_ratio,
                       1.0)

# Train neural network with caret
set.seed(123)
nnet_model <- caret::train(
  MCOMPLICATIONS ~ .,
  data = train_scaled_df,
  method = 'mlpWeightDecay',
  trControl = ctrl,
  tuneGrid = tuneGrid_random,
  weights = case_weights,
  metric = "ROC"
)


cat("\nBest nnet parameters:\n")
print(nnet_model$bestTune)
print(nnet_model$results)

# Predictions
nnet_pred_prob <- predict(nnet_model, test_scaled_df, type = "prob")[, "YES"]
nnet_pred_class <- predict(nnet_model, test_scaled_df, type = "raw")




















# Hyperparameter grid for nnet
nnet_grid <- expand.grid(
  size = c(20, 30 , 40),      # Number of hidden units
  decay = c(0.0001, 0.001, 0.01, 0.1) # Weight decay
)

# Calculate case weights
case_weights <- ifelse(train_kde_100$MCOMPLICATIONS == "YES",
                       class_weight_ratio,
                       1.0)

# Train neural network with caret
set.seed(123)
nnet_model <- train(
  MCOMPLICATIONS ~ .,
  data = train_scaled_df,
  method = "nnet",
  trControl = ctrl,
  tuneGrid = nnet_grid,
  weights = case_weights,
  maxit = 500,
  trace = FALSE,
  metric = "ROC"
)

cat("\nBest nnet parameters:\n")
print(nnet_model$bestTune)
print(nnet_model$results)

# Predictions
nnet_pred_prob <- predict(nnet_model, test_scaled_df, type = "prob")[, "YES"]
nnet_pred_class <- predict(nnet_model, test_scaled_df, type = "raw")

predictionsNN <- predict(nnet_model , newdata = test_scaled_df)

cm_NN <- confusionMatrix(predictionsNN, test_scaled_df$MCOMPLICATIONS,positive = "YES")


F1_NN <- 2 * (cm_NN$byClass["Pos Pred Value"] * cm_NN$byClass["Sensitivity"]) /
  (cm_NN$byClass["Pos Pred Value"] + cm_NN$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsNN <- predict(nnet_model , newdata = test_scaled_df, type = "prob")

# Compute AUC with pROC
auc_NN <- roc(response = test_scaled_df$MCOMPLICATIONS,
               predictor = predictionsNN[,"YES"])  # adapt to positive class

auc_val <- auc(auc_NN)
print(auc_val)









## Using copula 100



# Prepare data - separate features and outcome
train_features <- train_copula_100 %>% select(-MCOMPLICATIONS)
train_outcome <- as.numeric(train_copula_100$MCOMPLICATIONS == "YES")

test_features <- test_data %>% select(-MCOMPLICATIONS)
test_outcome <- as.numeric(test_data$MCOMPLICATIONS == "YES")
# Scale features (important for neural networks)
scaler <- preProcess(train_features, method = c("center", "scale"))
train_scaled <- predict(scaler, train_features)
test_scaled <- predict(scaler, test_features)

# Create scaled dataset for caret
train_scaled_df <- as.data.frame(train_scaled)
train_scaled_df$MCOMPLICATIONS <- train_copula_100$MCOMPLICATIONS

test_scaled_df <- as.data.frame(test_scaled)
test_scaled_df$MCOMPLICATIONS <- test_data$MCOMPLICATIONS


# Calculate case weights
case_weights <- ifelse(train_copula_100$MCOMPLICATIONS == "YES",
                       class_weight_ratio,
                       1.0)

# Train neural network with caret
set.seed(123)
nnet_model_KDE100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_scaled_df,
  method = "nnet",
  trControl = ctrl_dnn,
  tuneGrid = nnet_grid,
  weights = case_weights,
  maxit = 500,
  trace = FALSE,
  metric = "ROC"
)

cat("\nBest nnet parameters:\n")
print(nnet_model_KDE100$bestTune)
print(nnet_model_KDE100$results)

# Predictions
NN_100et_pred_prob <- predict(nnet_model_KDE100, test_scaled_df, type = "prob")[, "YES"]
NN_100et_pred_class <- predict(nnet_model_KDE100, test_scaled_df, type = "raw")

predictionsNN_100 <- predict(nnet_model_KDE100 , newdata = test_scaled_df)

cm_NN_100 <- confusionMatrix(predictionsNN_100, test_scaled_df$MCOMPLICATIONS,positive = "YES")


F1_NN_100 <- 2 * (cm_NN_100$byClass["Pos Pred Value"] * cm_NN_100$byClass["Sensitivity"]) /
  (cm_NN_100$byClass["Pos Pred Value"] + cm_NN_100$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsNN_100 <- predict(nnet_model_KDE100, newdata = test_scaled_df, type = "prob")

# Compute AUC with pROC
auc_NN_100 <- roc(response = test_scaled_df$MCOMPLICATIONS,
              predictor = predictionsNN_100[,"YES"])  # adapt to positive class

auc_val <- auc(auc_NN_100)
print(auc_val)


## Using copula 200



# Prepare data - separate features and outcome
train_features <- train_copula_200 %>% select(-MCOMPLICATIONS)
train_outcome <- as.numeric(train_copula_200$MCOMPLICATIONS == "YES")

test_features <- test_data %>% select(-MCOMPLICATIONS)
test_outcome <- as.numeric(test_data$MCOMPLICATIONS == "YES")
# Scale features (important for neural networks)
scaler <- preProcess(train_features, method = c("center", "scale"))
train_scaled <- predict(scaler, train_features)
test_scaled <- predict(scaler, test_features)

# Create scaled dataset for caret
train_scaled_df <- as.data.frame(train_scaled)
train_scaled_df$MCOMPLICATIONS <- train_copula_200$MCOMPLICATIONS

test_scaled_df <- as.data.frame(test_scaled)
test_scaled_df$MCOMPLICATIONS <- test_data$MCOMPLICATIONS


# Calculate case weights
case_weights <- ifelse(train_copula_200$MCOMPLICATIONS == "YES",
                       class_weight_ratio,
                       1.0)

# Train neural network with caret
set.seed(123)
nnet_model_200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_scaled_df,
  method = "nnet",
  trControl = ctrl_dnn,
  tuneGrid = nnet_grid,
  weights = case_weights,
  maxit = 500,
  trace = FALSE,
  metric = "ROC"
)

cat("\nBest nnet parameters:\n")
print(nnet_model_200$bestTune)
print(nnet_model_200$results)

# Predictions
NN_200et_pred_prob <- predict(nnet_model_200, test_scaled_df, type = "prob")[, "YES"]
NN_200et_pred_class <- predict(nnet_model_200, test_scaled_df, type = "raw")

predictionsNN_200 <- predict(nnet_model_200 , newdata = test_scaled_df)

cm_NN_200 <- confusionMatrix(predictionsNN_200, test_scaled_df$MCOMPLICATIONS,positive = "YES")


F1_NN_200 <- 2 * (cm_NN_200$byClass["Pos Pred Value"] * cm_NN_200$byClass["Sensitivity"]) /
  (cm_NN_200$byClass["Pos Pred Value"] + cm_NN_200$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsNN_200 <- predict(nnet_model_200, newdata = test_scaled_df, type = "prob")

# Compute AUC with pROC
auc_NN_200 <- roc(response = test_scaled_df$MCOMPLICATIONS,
                  predictor = predictionsNN_200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_NN_200)
print(auc_val)




## Using KDE 200



# Prepare data - separate features and outcome
train_features <- train_kde_200 %>% select(-MCOMPLICATIONS)
train_outcome <- as.numeric(train_kde_200$MCOMPLICATIONS == "YES")

test_features <- test_data %>% select(-MCOMPLICATIONS)
test_outcome <- as.numeric(test_data$MCOMPLICATIONS == "YES")
# Scale features (important for neural networks)
scaler <- preProcess(train_features, method = c("center", "scale"))
train_scaled <- predict(scaler, train_features)
test_scaled <- predict(scaler, test_features)

# Create scaled dataset for caret
train_scaled_df <- as.data.frame(train_scaled)
train_scaled_df$MCOMPLICATIONS <- train_kde_200$MCOMPLICATIONS

test_scaled_df <- as.data.frame(test_scaled)
test_scaled_df$MCOMPLICATIONS <- test_data$MCOMPLICATIONS


# Calculate case weights
case_weights <- ifelse(train_kde_200$MCOMPLICATIONS == "YES",
                       class_weight_ratio,
                       1.0)

# Train neural network with caret
set.seed(123)
nnet_model_KDE200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_scaled_df,
  method = "nnet",
  trControl = ctrl_dnn,
  tuneGrid = nnet_grid,
  weights = case_weights,
  maxit = 500,
  trace = FALSE,
  metric = "ROC"
)

cat("\nBest nnet parameters:\n")
print(nnet_model_KDE200$bestTune)
print(nnet_model_KDE200$results)

# Predictions
NN_200et_pred_prob <- predict(nnet_model_KDE200, test_scaled_df, type = "prob")[, "YES"]
NN_200et_pred_class <- predict(nnet_model_KDE200, test_scaled_df, type = "raw")

predictionsNN_200 <- predict(nnet_model_KDE200 , newdata = test_scaled_df)

cm_NN_KDE200 <- confusionMatrix(predictionsNN_200, test_scaled_df$MCOMPLICATIONS,positive = "YES")


F1_NN_KDE200 <- 2 * (cm_NN_KDE200$byClass["Pos Pred Value"] * cm_NN_KDE200$byClass["Sensitivity"]) /
  (cm_NN_KDE200$byClass["Pos Pred Value"] + cm_NN_KDE200$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsNN_200 <- predict(nnet_model_KDE200, newdata = test_scaled_df, type = "prob")

# Compute AUC with pROC
auc_NN_200 <- roc(response = test_scaled_df$MCOMPLICATIONS,
                  predictor = predictionsNN_200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_NN_200)
print(auc_val)


## Using KDE 200



# Prepare data - separate features and outcome
train_features <- train_kde_200 %>% select(-MCOMPLICATIONS)
train_outcome <- as.numeric(train_kde_200$MCOMPLICATIONS == "YES")

test_features <- test_data %>% select(-MCOMPLICATIONS)
test_outcome <- as.numeric(test_data$MCOMPLICATIONS == "YES")
# Scale features (important for neural networks)
scaler <- preProcess(train_features, method = c("center", "scale"))
train_scaled <- predict(scaler, train_features)
test_scaled <- predict(scaler, test_features)

# Create scaled dataset for caret
train_scaled_df <- as.data.frame(train_scaled)
train_scaled_df$MCOMPLICATIONS <- train_kde_200$MCOMPLICATIONS

test_scaled_df <- as.data.frame(test_scaled)
test_scaled_df$MCOMPLICATIONS <- test_data$MCOMPLICATIONS


# Calculate case weights
case_weights <- ifelse(train_kde_200$MCOMPLICATIONS == "YES",
                       class_weight_ratio,
                       1.0)

# Train neural network with caret
set.seed(123)
nnet_model_KDE200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_scaled_df,
  method = "nnet",
  trControl = ctrl_dnn,
  tuneGrid = nnet_grid,
  weights = case_weights,
  maxit = 500,
  trace = FALSE,
  metric = "ROC"
)

cat("\nBest nnet parameters:\n")
print(nnet_model_KDE200$bestTune)
print(nnet_model_KDE200$results)

# Predictions
NN_200et_pred_prob <- predict(nnet_model_KDE200, test_scaled_df, type = "prob")[, "YES"]
NN_200et_pred_class <- predict(nnet_model_KDE200, test_scaled_df, type = "raw")

predictionsNN_200 <- predict(nnet_model_KDE200 , newdata = test_scaled_df)

cm_NN_KDE200 <- confusionMatrix(predictionsNN_200, test_scaled_df$MCOMPLICATIONS,positive = "YES")


F1_NN_KDE200 <- 2 * (cm_NN_KDE200$byClass["Pos Pred Value"] * cm_NN_KDE200$byClass["Sensitivity"]) /
  (cm_NN_KDE200$byClass["Pos Pred Value"] + cm_NN_KDE200$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsNN_200 <- predict(nnet_model_KDE200, newdata = test_scaled_df, type = "prob")

# Compute AUC with pROC
auc_NN_200 <- roc(response = test_scaled_df$MCOMPLICATIONS,
                  predictor = predictionsNN_200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_NN_200)
print(auc_val)


