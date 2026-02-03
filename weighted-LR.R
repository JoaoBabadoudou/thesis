# ==========================================
# 3. WEIGHTED LOGISTIC REGRESSION
# ==========================================




colnames(df)


# Diviser les données en entraînement et test
set.seed(123)
train_index <- createDataPartition(df$MCOMPLICATIONS, p = 0.80, list = FALSE)

train_datalr <- df[train_index, ]
test_datalr <- data1lr[-train_index, ]

train_label <- as.numeric(as.character(train_datalr$MCOMPLICATIONS))
test_label <- as.numeric(as.character(test_datalr$MCOMPLICATIONS))

# ==========================================
# 1. SIMPLE LOGISTIC REGRESSION
# ==========================================





train_ctrl <- trainControl(
  method = "cv",      # cross-validation
  number = 10         # 5 folds
)

log_model <- train(
  MCOMPLICATIONS ~ ., 
  data = train_data,
  method = "glm",     # logistic regression
  family = "binomial",
  trControl = train_ctrl,
  metric = "Accuracy"
)

train




# Predictions
log_model_pred_prob <- predict(log_model, test_data, type = "prob")[,2]
log_model_pred_class <- predict(log_model, test_data)
cm_log_model <- confusionMatrix(log_model_pred_class, test_data$MCOMPLICATIONS,positive = "YES")

F1_log_model <- 2 * (cm_log_model$byClass["Pos Pred Value"] * cm_log_model$byClass["Sensitivity"]) /
  (cm_log_model$byClass["Pos Pred Value"] + cm_log_model$byClass["Sensitivity"])

# Predict probabilities on test set
log_model_pred_prob <- predict(log_model, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
              predictor = log_model_pred_prob[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)


############ Copula 100

log_model_100 <- train(
  MCOMPLICATIONS ~ ., 
  data = train_copula_100,
  method = "glm",     # logistic regression
  family = "binomial",
  trControl = train_ctrl,
  metric = "Accuracy"
)




# Predictions
log_model_100_pred_prob <- predict(log_model_100, test_data, type = "prob")[,2]
log_model_100_pred_class <- predict(log_model_100, test_data)
cm_log_model_100 <- confusionMatrix(log_model_100_pred_class, test_data$MCOMPLICATIONS,positive = "YES")

F1_log_model_100 <- 2 * (cm_log_model_100$byClass["Pos Pred Value"] * cm_log_model_100$byClass["Sensitivity"]) /
  (cm_log_model_100$byClass["Pos Pred Value"] + cm_log_model_100$byClass["Sensitivity"])

# Predict probabilities on test set
log_model_100_pred_prob <- predict(log_model_100, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = log_model_100_pred_prob[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)



############ Copula 200

log_model_200 <- train(
  MCOMPLICATIONS ~ ., 
  data = train_copula_200,
  method = "glm",     # logistic regression
  family = "binomial",
  trControl = train_ctrl,
  metric = "Accuracy"
)


# Predictions
log_model_200_pred_prob <- predict(log_model_200, test_data, type = "prob")[,2]
log_model_200_pred_class <- predict(log_model_200, test_data)
cm_log_model_200 <- confusionMatrix(log_model_200_pred_class, test_data$MCOMPLICATIONS,positive = "YES")

F1_log_model_200 <- 2 * (cm_log_model_200$byClass["Pos Pred Value"] * cm_log_model_200$byClass["Sensitivity"]) /
  (cm_log_model_200$byClass["Pos Pred Value"] + cm_log_model_200$byClass["Sensitivity"])

# Predict probabilities on test set
log_model_200_pred_prob <- predict(log_model_200, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = log_model_200_pred_prob[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)




############ kde 100

log_model_100 <- train(
  MCOMPLICATIONS ~ ., 
  data = train_kde_100,
  method = "glm",     # logistic regression
  family = "binomial",
  trControl = train_ctrl,
  metric = "Accuracy"
)




# Predictions
log_model_100_pred_prob <- predict(log_model_100, test_data, type = "prob")[,2]
log_model_100_pred_class <- predict(log_model_100, test_data)
cm_log_model_100 <- confusionMatrix(log_model_100_pred_class, test_data$MCOMPLICATIONS,positive = "YES")

F1_log_model_100 <- 2 * (cm_log_model_100$byClass["Pos Pred Value"] * cm_log_model_100$byClass["Sensitivity"]) /
  (cm_log_model_100$byClass["Pos Pred Value"] + cm_log_model_100$byClass["Sensitivity"])

# Predict probabilities on test set
log_model_100_pred_prob <- predict(log_model_100, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = log_model_100_pred_prob[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)





############ kde 200

log_model_200 <- train(
  MCOMPLICATIONS ~ ., 
  data = train_kde_200,
  method = "glm",     # logistic regression
  family = "binomial",
  trControl = train_ctrl,
  metric = "Accuracy"
)




# Predictions
log_model_200_pred_prob <- predict(log_model_200, test_data, type = "prob")[,2]
log_model_200_pred_class <- predict(log_model_200, test_data)
cm_log_model_200 <- confusionMatrix(log_model_200_pred_class, test_data$MCOMPLICATIONS,positive = "YES")

F1_log_model_200 <- 2 * (cm_log_model_200$byClass["Pos Pred Value"] * cm_log_model_200$byClass["Sensitivity"]) /
  (cm_log_model_200$byClass["Pos Pred Value"] + cm_log_model_200$byClass["Sensitivity"])

# Predict probabilities on test set
log_model_200_pred_prob <- predict(log_model_200, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = log_model_200_pred_prob[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)














# Check for significant predictors (p < 0.05)
coef_summary <- summary(lr)$coefficients
significant_vars <- rownames(coef_summary)[coef_summary[, 4] < 0.05]
cat("\nSignificant predictors (p < 0.05):\n")
print(significant_vars)




# ==========================================
# 3. WEIGHTED LOGISTIC REGRESSION
# ==========================================



cat("\n=== Training Weighted Logistic Regression ===\n")

# Calculate case weights
# Higher weight for minority class (adverse MCOMPLICATIONSs)
case_weights <- ifelse(train_label == 1, 
                       n_nonadverse/n_adverse,  # Weight for adverse
                       1)                        # Weight for non-adverse

# Method 1: Standard Weighted GLM
weighted_lr <- glm(
  MCOMPLICATIONS ~ .,
  data = train_data,
  family = binomial(link = "logit"),
  weights = case_weights
)

# Summary
cat("\nWeighted Logistic Regression Summary:\n")
print(summary(weighted_lr))

# Predictions
wlr_pred_prob <- predict(weighted_lr, test_data, type = "response")
wlr_pred_class <- as.numeric(wlr_pred_prob > 0.5)

# Check for significant predictors (p < 0.05)
coef_summary <- summary(weighted_lr)$coefficients
significant_vars <- rownames(coef_summary)[coef_summary[, 4] < 0.05]
cat("\nSignificant predictors (p < 0.05):\n")
print(significant_vars)

