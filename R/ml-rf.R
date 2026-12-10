# Load required libraries
library(randomForest)
library(caret)
library(pROC)
library(ROSE)
all_results <- list()
# ==========================================
# RANDOM FOREST MODEL
# ==========================================



for(dataset_name in names(datasets)) {
  
  cat("\n", rep("-", 80), "\n", sep = "")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n\n", sep = "")
  
  train_set <- datasets[[dataset_name]]
  
  # ========================================================================
  # 1. Random Forest
  # ========================================================================
  
  cat("Training: Random Forest...\n")

# Set seed for reproducibility
set.seed(123)

# Train Random Forest with cross-validation
ctrl <- trainControl(
  method = "cv",
  number = 10,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  sampling = "smote"  # Alternative to ROSE
)

# Grid search for hyperparameters
rf_grid <- expand.grid(
  mtry = c(2, 4, 6, 8, sqrt(ncol(df)-1))
)

# Train model
rf_model <- train(
  MCOMPLICATIONS ~ .,
  data = train_set,
  method = "rf",
  trControl = ctrl,
  tuneGrid = rf_grid,ntree= 2000,
  importance = TRUE,
  metric = "ROC"
)



# Predictions
rf_pred_prob <- predict(rf_model, test_data, type = "prob")[,"YES"]
rf_pred_class <- predict(rf_model, test_data,  type = "raw")
# Evaluate
rforest_results <- evaluate_model(rf_pred_prob, rf_pred_class,
                                     test_data$MCOMPLICATIONS,
                                     "rf", dataset_name)
all_results[[paste(dataset_name, "rf", sep = "_")]] <- rforest_results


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



# ###################################### Augmented copulation
# 
# 
# 
# # Train model
# rf_model_copula100 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_copula_100,
#   method = "rf",
#   trControl = ctrl,
#   tuneGrid = rf_grid,
#   ntree = 2000,
#   importance = TRUE,
#   metric = "ROC"
# )
# 
# # Predictions
# rf_pred_prob_copula100 <- predict(rf_model_copula100, test_data, type = "prob")[,2]
# rf_pred_class_copula100 <- predict(rf_model_copula100, test_data)
# cm_rf_copula100 <- confusionMatrix(rf_pred_class_copula100, test_data$MCOMPLICATIONS,positive = "YES")
# 
# F1_rf_copula100 <- 2 * (cm_rf_copula100$byClass["Pos Pred Value"] * cm_rf_copula100$byClass["Sensitivity"]) /
#   (cm_rf_copula100$byClass["Pos Pred Value"] + cm_rf_copula100$byClass["Sensitivity"])
# 
# 
# 
# # Predict probabilities on test set
# rf_pred_prob_copula100 <- predict(rf_model_copula100, test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_rf_copula100 <- roc(response = test_data$MCOMPLICATIONS,
#               predictor = rf_pred_prob_copula100[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_rf_copula100)
# print(auc_val)
# 
# ######################### Copula 200
# 
# 
# # Train model
# rf_model_copula200 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_copula_200,
#   method = "rf",
#   trControl = ctrl,
#   tuneGrid = rf_grid,
#   ntree = 2000,
#   importance = TRUE,
#   metric = "ROC"
# )
# 
# # Predictions
# rf_pred_prob_copula200 <- predict(rf_model_copula200, test_data, type = "prob")[,2]
# rf_pred_class_copula200 <- predict(rf_model_copula200, test_data)
# cm_rf_copula200 <- confusionMatrix(rf_pred_class_copula200, test_data$MCOMPLICATIONS,positive = "YES")
# 
# F1_rf_copula200 <- 2 * (cm_rf_copula200$byClass["Pos Pred Value"] * cm_rf_copula200$byClass["Sensitivity"]) /
#   (cm_rf_copula200$byClass["Pos Pred Value"] + cm_rf_copula200$byClass["Sensitivity"])
# 
# # Predict probabilities on test set
# rf_pred_prob_copula200 <- predict(rf_model_copula200, test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_rf <- roc(response = test_data$MCOMPLICATIONS,
#               predictor = rf_pred_prob_copula200[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_rf)
# print(auc_val)
# 
# 
# 
# ######################### KDE 100
# 
# 
# # Train model
# rf_model_kde100 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_kde_100,
#   method = "rf",
#   trControl = ctrl,
#   tuneGrid = rf_grid,
#   ntree = 2000,
#   importance = TRUE,
#   metric = "ROC"
# )
# 
# # Predictions
# rf_pred_prob_kde100 <- predict(rf_model_kde100, test_data, type = "prob")[,2]
# rf_pred_class_kde100 <- predict(rf_model_kde100, test_data)
# cm_rf_kde100 <- confusionMatrix(rf_pred_class_kde100, test_data$MCOMPLICATIONS,positive = "YES")
# 
# F1_rf_kde100 <- 2 * (cm_rf_kde100$byClass["Pos Pred Value"] * cm_rf_kde100$byClass["Sensitivity"]) /
#   (cm_rf_kde100$byClass["Pos Pred Value"] + cm_rf_kde100$byClass["Sensitivity"])
# 
# # Predict probabilities on test set
# rf_pred_prob_kde100 <- predict(rf_model_kde100, test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_rf <- roc(response = test_data$MCOMPLICATIONS,
#               predictor = rf_pred_prob_kde100[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_rf)
# print(auc_val)
# 
# 
# ######################### KDE 200
# 
# 
# # Train model
# rf_model_kde200 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_kde_200,
#   method = "rf",
#   trControl = ctrl,
#   tuneGrid = rf_grid,
#   ntree = 2000,
#   importance = TRUE,
#   metric = "ROC"
# )
# 
# # Predictions
# rf_pred_prob_kde200 <- predict(rf_model_kde200, test_data, type = "prob")[,2]
# rf_pred_class_kde200 <- predict(rf_model_kde200, test_data)
# cm_rf_kde200 <- confusionMatrix(rf_pred_class_kde200, test_data$MCOMPLICATIONS,positive = "YES")
# 
# F1_rf_kde200 <- 2 * (cm_rf_kde200$byClass["Pos Pred Value"] * cm_rf_kde200$byClass["Sensitivity"]) /
#   (cm_rf_kde200$byClass["Pos Pred Value"] + cm_rf_kde200$byClass["Sensitivity"])
# 
# # Predict probabilities on test set
# rf_pred_prob_kde200 <- predict(rf_model_kde200, test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_rf <- roc(response = test_data$MCOMPLICATIONS,
#               predictor = rf_pred_prob_kde200[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_rf)
# print(auc_val)
