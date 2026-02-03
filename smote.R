# ============================================================================
# COMPLETE SMOTE IMPLEMENTATION FOR IMBALANCED DATA IN R
# ============================================================================

# Load required libraries
library(smotefamily)
library(e1071)
library(caret)
library(pROC)
library(dplyr)

# ============================================================================
# STEP 1: STORE ORIGINAL FACTOR INFORMATION
# ============================================================================

cat("\n=== STEP 1: Storing Factor Information ===\n")

# Identify which columns are factors (excluding target)
factor_columns <- sapply(train_data, is.factor)
factor_info <- list()

for(col in names(train_data)[factor_columns]) {
  if(col != "MCOMPLICATIONS") {  # Don't include target variable
    factor_info[[col]] <- levels(train_data[[col]])
    cat(col, ": ", length(factor_info[[col]]), "levels\n")
  }
}

# Check initial class distribution
cat("\n=== Initial Class Distribution ===\n")
cat("Training data:\n")
print(table(train_data$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_data$MCOMPLICATIONS)))

# ============================================================================
# STEP 2: PREPARE DATA FOR SMOTE
# ============================================================================

cat("\n=== STEP 2: Preparing Data for SMOTE ===\n")

# Separate features and target
X_train <- train_data[, -which(names(train_data) == "MCOMPLICATIONS")]
y_train <- as.numeric(train_data$MCOMPLICATIONS) - 1  # Convert to 0,1

# Convert all factors to numeric for SMOTE
X_train_numeric <- as.data.frame(lapply(X_train, function(x) {
  if(is.factor(x)) as.numeric(x) else x
}))

cat("Features prepared:", ncol(X_train_numeric), "columns\n")
cat("Target distribution: 0 =", sum(y_train == 0), ", 1 =", sum(y_train == 1), "\n")

# ============================================================================
# STEP 3: SMOTE FUNCTION WITH FACTOR RESTORATION
# ============================================================================

apply_smote_with_factors <- function(X, y, dup_size, factor_info, augment_label, original_data) {
  
  cat("\n--- Applying", augment_label, "---\n")
  
  # Apply SMOTE
  set.seed(123)
  smote_result <- SMOTE(X, y, K = 5, dup_size = dup_size)
  
  # Get the data
  result_data <- smote_result$data
  
  # Convert target back to factor
  result_data$MCOMPLICATIONS <- factor(result_data$class, 
                                       levels = c(0, 1), 
                                       labels = c("NO", "YES"))
  
  # Remove the 'class' column
  result_data <- result_data[, -which(names(result_data) == "class")]
  
  # Convert numeric variables back to factors using original levels
  for(col in names(factor_info)) {
    if(col %in% names(result_data)) {
      # Round to nearest integer (SMOTE creates continuous values)
      result_data[[col]] <- round(result_data[[col]])
      
      # Ensure values are within valid range
      max_level <- length(factor_info[[col]])
      result_data[[col]] <- pmin(pmax(result_data[[col]], 1), max_level)
      
      # Convert back to factor with original levels
      result_data[[col]] <- factor(result_data[[col]], 
                                   levels = 1:length(factor_info[[col]]),
                                   labels = factor_info[[col]])
    }
  }
  
  # REORDER COLUMNS TO MATCH ORIGINAL DATA
  result_data <- result_data[, names(original_data)]
  
  cat("Dataset size:", nrow(result_data), "\n")
  cat("Class distribution:\n")
  print(table(result_data$MCOMPLICATIONS))
  cat("Proportions:\n")
  print(prop.table(table(result_data$MCOMPLICATIONS)))
  
  return(result_data)
}

# ============================================================================
# STEP 4: APPLY SMOTE WITH DIFFERENT AUGMENTATION LEVELS
# ============================================================================

cat("\n=== STEP 4: Applying SMOTE with Different Augmentation Levels ===\n")

# 25% augmentation (dup_size = 1)
train_smote_25 <- apply_smote_with_factors(X_train_numeric, y_train, 
                                           dup_size = 1, 
                                           factor_info = factor_info,
                                           augment_label = "SMOTE 25%",
                                           original_data = train_data)

# 50% augmentation (dup_size = 2)
train_smote_50 <- apply_smote_with_factors(X_train_numeric, y_train, 
                                           dup_size = 2, 
                                           factor_info = factor_info,
                                           augment_label = "SMOTE 50%",
                                           original_data = train_data)

# 75% augmentation (dup_size = 3)
train_smote_75 <- apply_smote_with_factors(X_train_numeric, y_train, 
                                           dup_size = 3, 
                                           factor_info = factor_info,
                                           augment_label = "SMOTE 75%",
                                           original_data = train_data)

# Full balance (dup_size = 5 or adjust based on your imbalance ratio)
train_smote_full <- apply_smote_with_factors(X_train_numeric, y_train, 
                                             dup_size = 5, 
                                             factor_info = factor_info,
                                             augment_label = "SMOTE Full",
                                             original_data = train_data)

# ============================================================================
# STEP 5: VERIFY DATA STRUCTURE
# ============================================================================

cat("\n=== STEP 5: Verifying Data Structure ===\n")

# Check structure
cat("\nOriginal train_data structure:\n")
str(train_data)

cat("\nSMOTE 25% data structure:\n")
str(train_smote_25)

# Verify column order matches
cat("\n=== Column Order Verification ===\n")
cat("Train SMOTE columns match test:", all(names(train_smote_25) == names(test_data)), "\n")
cat("Train SMOTE columns match original:", all(names(train_smote_25) == names(train_data)), "\n")

# ============================================================================
# STEP 6: TRAIN AND EVALUATE SVM MODELS
# ============================================================================

cat("\n=== STEP 6: Training and Evaluating SVM Models ===\n")

# Function to train and evaluate SVM
train_and_evaluate <- function(train_data, test_data, method_name) {
  
  cat("\n========================================\n")
  cat("Method:", method_name, "\n")
  cat("========================================\n")
  
  # Check data
  cat("Training data dimensions:", dim(train_data), "\n")
  cat("Training class distribution:\n")
  print(table(train_data$MCOMPLICATIONS))
  
  # Train SVM
  cat("\nTraining SVM model...\n")
  svm_model <- svm(MCOMPLICATIONS ~ .,
                   data = train_data,
                   kernel = "radial",
                   cost = 1,
                   probability = TRUE)
  
  # Make predictions
  cat("Making predictions...\n")
  predictions <- predict(svm_model, test_data)
  pred_prob <- predict(svm_model, test_data, probability = TRUE)
  
  # Confusion Matrix
  cm <- confusionMatrix(predictions, test_data$MCOMPLICATIONS, positive = "YES")
  print(cm)
  
  # Extract probabilities for ROC
  prob_yes <- attr(pred_prob, "probabilities")[, "YES"]
  
  # ROC Curve
  roc_obj <- roc(test_data$MCOMPLICATIONS, prob_yes, 
                 levels = c("NO", "YES"), direction = "<")
  
  cat("\nAUC:", round(auc(roc_obj), 4), "\n")
  
  # Return results
  return(list(
    method = method_name,
    model = svm_model,
    predictions = predictions,
    confusion_matrix = cm$table,
    accuracy = cm$overall["Accuracy"],
    sensitivity = cm$byClass["Sensitivity"],
    specificity = cm$byClass["Specificity"],
    precision = cm$byClass["Precision"],
    f1_score = cm$byClass["F1"],
    auc = auc(roc_obj),
    roc = roc_obj
  ))
}

# Evaluate all models
cat("\n=== Evaluating All Models ===\n")

results_original <- train_and_evaluate(train_data, test_data, "Original (No SMOTE)")
results_25 <- train_and_evaluate(train_smote_25, test_data, "SMOTE 25%")
results_50 <- train_and_evaluate(train_smote_50, test_data, "SMOTE 50%")
results_75 <- train_and_evaluate(train_smote_75, test_data, "SMOTE 75%")
results_full <- train_and_evaluate(train_smote_full, test_data, "SMOTE Full")

# ============================================================================
# STEP 7: COMPILE AND DISPLAY RESULTS
# ============================================================================

cat("\n=== STEP 7: Compiling Results ===\n")

# Create comparison dataframe
comparison_results <- data.frame(
  Method = c("Original", "SMOTE 25%", "SMOTE 50%", "SMOTE 75%", "SMOTE Full"),
  Train_Size = c(nrow(train_data), nrow(train_smote_25), nrow(train_smote_50), 
                 nrow(train_smote_75), nrow(train_smote_full)),
  Accuracy = c(results_original$accuracy, results_25$accuracy, 
               results_50$accuracy, results_75$accuracy, results_full$accuracy),
  Sensitivity = c(results_original$sensitivity, results_25$sensitivity, 
                  results_50$sensitivity, results_75$sensitivity, results_full$sensitivity),
  Specificity = c(results_original$specificity, results_25$specificity, 
                  results_50$specificity, results_75$specificity, results_full$specificity),
  Precision = c(results_original$precision, results_25$precision, 
                results_50$precision, results_75$precision, results_full$precision),
  F1_Score = c(results_original$f1_score, results_25$f1_score, 
               results_50$f1_score, results_75$f1_score, results_full$f1_score),
  AUC = c(results_original$auc, results_25$auc, 
          results_50$auc, results_75$auc, results_full$auc)
)

# Round numeric columns
comparison_results[, 3:8] <- round(comparison_results[, 3:8], 4)

# Display results
cat("\n\n========================================\n")
cat("FINAL COMPARISON RESULTS\n")
cat("========================================\n\n")
print(comparison_results)

# Save results to CSV
write.csv(comparison_results, "smote_comparison_results.csv", row.names = FALSE)
cat("\nResults saved to: smote_comparison_results.csv\n")

# ============================================================================
# STEP 8: VISUALIZATION
# ============================================================================

cat("\n=== STEP 8: Creating Visualizations ===\n")

# Plot ROC curves
par(mfrow = c(2, 3))
plot(results_original$roc, main = "Original (No SMOTE)", col = "red", lwd = 2)
text(0.5, 0.2, paste("AUC =", round(results_original$auc, 3)), cex = 1.2)

plot(results_25$roc, main = "SMOTE 25%", col = "blue", lwd = 2)
text(0.5, 0.2, paste("AUC =", round(results_25$auc, 3)), cex = 1.2)

plot(results_50$roc, main = "SMOTE 50%", col = "green", lwd = 2)
text(0.5, 0.2, paste("AUC =", round(results_50$auc, 3)), cex = 1.2)

plot(results_75$roc, main = "SMOTE 75%", col = "purple", lwd = 2)
text(0.5, 0.2, paste("AUC =", round(results_75$auc, 3)), cex = 1.2)

plot(results_full$roc, main = "SMOTE Full", col = "orange", lwd = 2)
text(0.5, 0.2, paste("AUC =", round(results_full$auc, 3)), cex = 1.2)

# Overlay all ROC curves
plot(results_original$roc, col = "red", lwd = 2, main = "All ROC Curves Comparison")
lines(results_25$roc, col = "blue", lwd = 2)
lines(results_50$roc, col = "green", lwd = 2)
lines(results_75$roc, col = "purple", lwd = 2)
lines(results_full$roc, col = "orange", lwd = 2)
legend("bottomright", 
       legend = c("Original", "SMOTE 25%", "SMOTE 50%", "SMOTE 75%", "SMOTE Full"),
       col = c("red", "blue", "green", "purple", "orange"),
       lwd = 2, cex = 0.8)

par(mfrow = c(1, 1))

# Bar plot comparison
library(ggplot2)
library(tidyr)

plot_data <- comparison_results %>%
  select(-Train_Size) %>%
  pivot_longer(cols = -Method, names_to = "Metric", values_to = "Value")

ggplot(plot_data, aes(x = Method, y = Value, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "SVM Performance Comparison: SMOTE Augmentation Levels",
       y = "Score", x = "Method") +
  scale_fill_brewer(palette = "Set2") +
  ylim(0, 1)

cat("\n=== Analysis Complete! ===\n")
cat("Check the comparison_results dataframe for detailed metrics.\n")
cat("Results have been saved to: smote_comparison_results.csv\n")