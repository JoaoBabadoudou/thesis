# ==========================================
# XGBOOST MODEL
# ==========================================

library(xgboost)
library(Matrix)




# Alternative: Using caret for XGBoost



for(dataset_name in names(datasets)) {
  
  cat("\n", rep("-", 80), "\n", sep = "")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n\n", sep = "")
  
  train_set <- datasets[[dataset_name]]
  
  # ========================================================================
  # 1. XGBOOOST
  # ========================================================================
  
  cat("Training: XGBOOOST...\n")
  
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
  
  xgb_grid <- expand.grid(
    nrounds = c( 200, 500, 1000),
    max_depth = c(1:10),
    eta = c(0.01, 0.1, 0.3, 0.4),
    gamma = 0,
    colsample_bytree = 0.8,
    min_child_weight = 1,
    subsample = 0.8
  )
  

  
  xgb_model <- caret::train(
    MCOMPLICATIONS ~ .,
    data = train_set,
    method = "xgbTree",
    trControl = ctrl,
    tuneGrid = xgb_grid,
    metric = "ROC"
  )
  
  
  # Predictions
  xgb_pred_prob <- predict(xgb_model, test_data, type = "prob")[,"YES"]
  xgb_pred_class <- predict(xgb_model, test_data,  type = "raw")
  # Evaluate
  xgb_results <- evaluate_model(xgb_pred_prob, xgb_pred_class,
                                    test_data$MCOMPLICATIONS,
                                    "xgb", dataset_name)
  all_results[[paste(dataset_name, "xgb", sep = "_")]] <- xgb_results
  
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













# 
# 
# predictionsxgb <- predict(xgb_caret , newdata = test_data)
# 
# cm_xgb_caret <- confusionMatrix(predictionsxgb , test_data$MCOMPLICATIONS,positive = "YES")
# F1_xgb_caret <- 2 * (cm_xgb_caret$byClass["Pos Pred Value"] * cm_xgb_caret$byClass["Sensitivity"]) /
#   (cm_xgb_caret$byClass["Pos Pred Value"] + cm_xgb_caret$byClass["Sensitivity"])
# 
# 
# # Predict probabilities on test set
# predictionsxgb <- predict(xgb_caret, newdata = test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_xgb_caret <- roc(response = test_data$MCOMPLICATIONS,
#                predictor = predictionsxgb[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_xgb_caret)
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
# 
# 
# 
# 
# 
# 
# 
# # copula 100
# 
# 
# xgb_caret_copula_100 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_copula_100,
#   method = "xgbTree",
#   trControl = ctrl,
#   tuneGrid = xgb_grid,
#   metric = "ROC"
# )
# 
# 
# 
# predictionsxgb_copula_100 <- predict(xgb_caret_copula_100 , newdata = test_data)
# 
# cm_xgb_caret_copula_100 <- confusionMatrix(predictionsxgb_copula_100 , test_data$MCOMPLICATIONS,positive = "YES")
# F1_xgb_caret_copula_100 <- 2 * (cm_xgb_caret_copula_100$byClass["Pos Pred Value"] * cm_xgb_caret_copula_100$byClass["Sensitivity"]) /
#   (cm_xgb_caret_copula_100$byClass["Pos Pred Value"] + cm_xgb_caret_copula_100$byClass["Sensitivity"])
# 
# 
# # Predict probabilities on test set
# predictionsxgb_copula_100 <- predict(xgb_caret_copula_100, newdata = test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_xgb_caret_copula_100 <- roc(response = test_data$MCOMPLICATIONS,
#                      predictor = predictionsxgb_copula_100[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_xgb_caret_copula_100)
# print(auc_val)
# 
# 
# # copula 200
# 
# 
# xgb_caret_copula_200 <- train(
#   MCOMPLICATIONS ~ .,
#   data = train_copula_200,
#   method = "xgbTree",
#   trControl = ctrl,
#   tuneGrid = xgb_grid,
#   metric = "ROC"
# )
# 
# 
# 
# predictionsxgb_copula_200 <- predict(xgb_caret_copula_200 , newdata = test_data)
# 
# cm_xgb_caret_copula_200 <- confusionMatrix(predictionsxgb_copula_200 , test_data$MCOMPLICATIONS,positive = "YES")
# F1_xgb_caret_copula_200 <- 2 * (cm_xgb_caret_copula_200$byClass["Pos Pred Value"] * cm_xgb_caret_copula_200$byClass["Sensitivity"]) /
#   (cm_xgb_caret_copula_200$byClass["Pos Pred Value"] + cm_xgb_caret_copula_200$byClass["Sensitivity"])
# 
# 
# # Predict probabilities on test set
# predictionsxgb_copula_200 <- predict(xgb_caret_copula_200, newdata = test_data, type = "prob")
# 
# # Compute AUC with pROC
# auc_xgb_caret_copula_200 <- roc(response = test_data$MCOMPLICATIONS,
#                                 predictor = predictionsxgb_copula_200[,"YES"])  # adapt to positive class
# 
# auc_val <- auc(auc_xgb_caret_copula_200)
# print(auc_val)



























# # Prepare data for XGBoost (needs matrix format)
# # Convert factors to numeric if necessary
# 
# 
# train_matrix <- model.matrix(MCOMPLICATIONS ~ . - 1, data = train_data)
# test_matrix <- model.matrix(MCOMPLICATIONS ~ . - 1, data = test_data)
# 
# # Convert outcome to numeric (0 and 1)
# train_label <- as.numeric(train_data$MCOMPLICATIONS) - 1
# test_label <- as.numeric(test_data$MCOMPLICATIONS) - 1
# 
# # Create DMatrix objects
# dtrain <- xgb.DMatrix(data = train_matrix, label = train_label)
# dtest <- xgb.DMatrix(data = test_matrix, label = test_label)
# 
# # Calculate scale_pos_weight for imbalanced data
# scale_pos_weight <- sum(train_label == 0) / sum(train_label == 1)
# 
# # Set parameters
# xgb_params <- list(
#   objective = "binary:logistic",
#   eval_metric = "auc",
#   max_depth = 9,
#   eta = 0.02,              # Learning rate
#   subsample = 0.8,
#   colsample_bytree = 0.8,
#   min_child_weight = 1,
#   scale_pos_weight = scale_pos_weight,  # Handle imbalance
#   gamma = 0
# )
# 
# # Cross-validation to find optimal nrounds
# xgb_cv <- xgb.cv(
#   params = xgb_params,
#   data = dtrain,
#   nrounds = 100000,
#   nfold = 15,
#   early_stopping_rounds = 50,
#   verbose = 1,
#   print_every_n = 50
# )
# 
# # Best iteration
# best_nrounds <- xgb_cv$best_iteration
# 
# # Train final model
# xgb_model <- xgb.train(
#   params = xgb_params,
#   data = dtrain,
#   nrounds = best_nrounds,
#   watchlist = list(train = dtrain, test = dtest),
#   verbose = 1,
#   print_every_n = 50
# )
# 
# # Predictions
# xgb_pred_prob <- predict(xgb_model, dtest)
# xgb_pred_class <- as.factor(ifelse(xgb_pred_prob > 0.5, 1, 0))
# 
# dtest_data <- as.factor(ifelse(test_data$MCOMPLICATIONS=="YES", 1, 0))
# 
# cm_xgb <- confusionMatrix(xgb_pred_class, dtest_data, positive = "1")
# 
# F1_xgb <- 2 * (cm_xgb$byClass["Pos Pred Value"] * cm_xgb$byClass["Sensitivity"]) /
#   (cm_xgb$byClass["Pos Pred Value"] + cm_xgb$byClass["Sensitivity"])
# 
# # Feature importance
# importance_matrix <- xgb.importance(
#   feature_names = colnames(train_matrix),
#   model = xgb_model
# )
# print(importance_matrix)
# xgb.plot.importance(importance_matrix, top_n = 20)
# 
# 

