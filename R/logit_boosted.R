library(caret)

# Define custom tuning grid
# nIter = number of boosting iterations
logitboost_grid <- expand.grid(
  nIter = c(11, 21, 31, 41, 51, 71, 101,201, 301)
)
ctrl_basic <- trainControl(
  method = "cv",
  number = 10,
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final",
  verboseIter = TRUE
)

cat("Tuning grid:\n")
print(logitboost_grid)

# Train with custom grid
set.seed(123)
logitboost_100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_100,
  method = "LogitBoost",
  trControl = ctrl_basic,
  tuneGrid = logitboost_grid,
  metric = "ROC"
)

# Results
cat("\n100 LogitBoost Results:\n")
print(logitboost_100)
print(logitboost_100$bestTune)

# Plot tuning results
plot(logitboost_100, 
     main = "LogitBoost Performance vs Number of Iterations",
     xlab = "Number of Iterations (nIter)",
     ylab = "ROC AUC")




# Predictions
logitboost_pred_prob <- predict(logitboost_100, test_data, type = "prob")[, "YES"]
logitboost_pred_class_kde100 <- predict(logitboost_100, test_data, type = "raw")

cm_logitboost_kde100 <- confusionMatrix(logitboost_pred_class_kde100, test_data$MCOMPLICATIONS,positive = "YES")

F1_logitboost_kde100 <- 2 * (cm_logitboost_kde100$byClass["Pos Pred Value"] * cm_logitboost_kde100$byClass["Sensitivity"]) /
  (cm_logitboost_kde100$byClass["Pos Pred Value"] + cm_logitboost_kde100$byClass["Sensitivity"])

# Predict probabilities on test set
logitboost_pred_class_kde100 <- predict(logitboost_100, test_data, type = "prob")
library(pROC)
# Compute AUC with pROC
auc_rf <- roc(response = test_data$MCOMPLICATIONS,
              predictor = logitboost_pred_class_kde100[,"YES"])  # adapt to positive class

auc_val <- auc(auc_rf)
print(auc_val)

#######################





# Train with custom grid
set.seed(123)
logitboost_200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_200,
  method = "LogitBoost",
  trControl = ctrl_basic,
  tuneGrid = logitboost_grid,
  metric = "ROC"
)

# Results
cat("\n200 LogitBoost Results:\n")
print(logitboost_200)
print(logitboost_200$bestTune)

# Plot tuning results
plot(logitboost_200, 
     main = "LogitBoost Performance vs Number of Iterations",
     xlab = "Number of Iterations (nIter)",
     ylab = "ROC AUC")




# Predictions
logitboost_pred_prob <- predict(logitboost_200, test_data, type = "prob")[, "YES"]
logitboost_pred_class_kde200 <- predict(logitboost_200, test_data, type = "raw")

cm_logitboost_kde200 <- confusionMatrix(logitboost_pred_class_kde200, test_data$MCOMPLICATIONS,positive = "YES")

F1_logitboost_kde200 <- 2 * (cm_logitboost_kde200$byClass["Pos Pred Value"] * cm_logitboost_kde200$byClass["Sensitivity"]) /
  (cm_logitboost_kde200$byClass["Pos Pred Value"] + cm_logitboost_kde200$byClass["Sensitivity"])

# Predict probabilities on test set
logitboost_pred_class_kde200 <- predict(logitboost_200, test_data, type = "prob")
library(pROC)
# Compute AUC with pROC
auc_rf <- roc(response = test_data$MCOMPLICATIONS,
              predictor = logitboost_pred_class_kde200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_rf)
print(auc_val)

