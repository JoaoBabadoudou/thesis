# ==========================================
# STOCHASTIC GRADIENT BOOSTING
# ==========================================

library(gbm)




for(dataset_name in names(datasets)) {
  
  cat("\n", rep("-", 80), "\n", sep = "")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n\n", sep = "")
  
  train_set <- datasets[[dataset_name]]
  
  # ========================================================================
  # 1. XGBOOOST
  # ========================================================================
  
  cat("Training:  STOCHASTIC GRADIENT BOOSTING...\n")
  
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
  
  # Alternative: Using caret for GBM
  gbm_grid <- expand.grid(
    n.trees = c(500, 1000, 2000),
    interaction.depth = c(1:10),
    shrinkage = c(0.01, 0.1),
    n.minobsinnode = c(5, 10, 20)
  )
  set.seed(123)
  gbm_model <- caret::train(
    MCOMPLICATIONS ~ .,
    data = train_set ,
    method = "gbm",
    trControl = ctrl,
    tuneGrid = gbm_grid,
    metric = "ROC",
    verbose = FALSE
  )
  
  
  # Predictions
  gbm_pred_prob <- predict(gbm_model, test_data, type = "prob")[,"YES"]
  gbm_pred_class <- predict(gbm_model, test_data,  type = "raw")
  # Evaluate
  gbm_results <- evaluate_model(gbm_pred_prob, gbm_pred_class,
                                test_data$MCOMPLICATIONS,
                                "gbm", dataset_name)
  all_results[[paste(dataset_name, "gbm", sep = "_")]] <- gbm_results
  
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






## Best model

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

# Alternative: Using caret for GBM
gbm_grid <- expand.grid(
  n.trees = c(500, 1000, 2000),
  interaction.depth = c(1:10),
  shrinkage = c(0.01, 0.1),
  n.minobsinnode = c(5, 10, 20)
)
set.seed(123)
best_ml_model <- caret::train(
  MCOMPLICATIONS ~ .,
  data = train_kde_100 ,
  method = "gbm",
  trControl = ctrl,
  tuneGrid = gbm_grid,
  metric = "ROC",
  verbose = FALSE
)





















# 
# 
# 
# 
#  predictionsgbm <- predict(gbm_caret , newdata = test_data)
# 
# cm_gbm <- confusionMatrix(predictionsgbm, test_data$MCOMPLICATIONS,positive = "YES")
# 
# 
# F1_gbm <- 2 * (cm_gbm$byClass["Pos Pred Value"] * cm_gbm$byClass["Sensitivity"]) /
#   (cm_gbm$byClass["Pos Pred Value"] + cm_gbm$byClass["Sensitivity"])
# 
# # Predict probabilities on test set
# predictionsgbm <- predict(gbm_caret , newdata = test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_gbm <- roc(response = test_data$MCOMPLICATIONS,
#               predictor = predictionsgbm[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_gbm)
# print(auc_val)
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# ## Augmentation copula 100
# 
# gbm_caret_copula100 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_copula_100,
#   method = "gbm",
#   trControl = ctrl,
#   tuneGrid = gbm_grid,
#   metric = "ROC",
#   verbose = FALSE
# )
# predictionsgbm_copula100<- predict(gbm_caret_copula100 , newdata = test_data)
# 
# cm_gbm_copula100 <- confusionMatrix(predictionsgbm_copula100, test_data$MCOMPLICATIONS,positive = "YES")
# F1_gbm_copula100 <- 2 * (cm_gbm_copula100$byClass["Pos Pred Value"] * cm_gbm_copula100$byClass["Sensitivity"]) /
#   (cm_gbm_copula100$byClass["Pos Pred Value"] + cm_gbm_copula100$byClass["Sensitivity"])
# 
# # Predict probabilities on test set
# predictionsgbm_copula100 <- predict(gbm_caret_copula100 , newdata = test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_gbm_copula100 <- roc(response = test_data$MCOMPLICATIONS,
#                predictor = predictionsgbm_copula100[,"YES"])  # adapt to positive class
# 
# 
# auc_val <- auc(auc_gbm_copula100)
# print(auc_val)
# 
# ## Augmentation copula 200
# 
# 
# gbm_caret_copula200 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_copula_200,
#   method = "gbm",
#   trControl = ctrl,
#   tuneGrid = gbm_grid,
#   metric = "ROC",
#   verbose = FALSE
# )
# predictionsgbm_copula200<- predict(gbm_caret_copula200 , newdata = test_data)
# 
# cm_gbm_copula200 <- confusionMatrix(predictionsgbm_copula200, test_data$MCOMPLICATIONS,positive = "YES")
# F1_gbm_copula200 <- 2 * (cm_gbm_copula200$byClass["Pos Pred Value"] * cm_gbm_copula200$byClass["Sensitivity"]) /
#   (cm_gbm_copula200$byClass["Pos Pred Value"] + cm_gbm_copula200$byClass["Sensitivity"])
# 
# # Predict probabilities on test set
# predictionsgbm_copula200 <- predict(gbm_caret_copula200 , newdata = test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_gbm_copula200 <- roc(response = test_data$MCOMPLICATIONS,
#                          predictor = predictionsgbm_copula200[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_gbm_copula200)
# print(auc_val)
