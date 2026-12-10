source("dStatistics.R")

######### One hot encoded for variable with more than 2 categories

one_hot_encoded1 <- model.matrix(~ df$DIAGNOSIS- 1, df)
one_hot_encoded2 <- model.matrix(~ df$BLOOD - 1, df)


colnames(one_hot_encoded1) <-c("D0", "D1", 
                               "D2")
colnames(one_hot_encoded2) <-c("B0", "B1", 
                               "B2", "B3")

data1 <- cbind(df, one_hot_encoded1, one_hot_encoded2)
sum(is.na(data1))

colnames(data1)

data1 <-data1[,-5]
data1 <-data1[,-4]
# Diviser les données en entraînement et test
set.seed(123)
train_index <- createDataPartition(data1$MCOMPLICATIONS, p = 0.80, list = FALSE)

train_data <- data1[train_index, ]
test_data <- data1[-train_index, ]

test_data$MCOMPLICATIONS
train_data$MCOMPLICATIONS

#Remove near-zero variance predictors
nzv <- nearZeroVar(train_data)
train_data <- train_data[, -nzv]







colnames(train_data)






# library(doParallel)
# cl <- makeCluster(parallel::detectCores() - 1)
# registerDoParallel(cl)



# Configurer trainControl
train_control <- trainControl(
  method = "cv",  # Validation croisée répétée
  number = 10,             # 10 plis
  search = "grid"  ,       # Recherche systématique
  savePredictions = "final",
  classProbs = TRUE,
  summaryFunction = twoClassSummary
)



#--------------------- Radial SVM -------------------------------#

# Defining search grid 
tune_grid <- expand.grid(
  sigma = c(0.001, 0.01, 0.1, 1),  # Grille pour sigma
  C = c(0.001, 0.01, 0.1, 1,10,20 ) )              # Grille pour C


# Entraîner le modèle SVM radial
svm_radial <- train(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "ROC",
  preProcess = c("center", "scale")
)


plot(svm_radial)


predictions2 <- predict(svm_radial, newdata = test_data)
cm2 <- confusionMatrix(predictions2, test_data$MCOMPLICATIONS,positive = "YES")
F1 <- 2 * (cm2$byClass["Pos Pred Value"] * cm2$byClass["Sensitivity"]) /
  (cm2$byClass["Pos Pred Value"] + cm2$byClass["Sensitivity"])
# Predict probabilities on test set
predictions2  <- predict(svm_radial, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions2[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)



#--------------------- Radial SVM copula 100 -------------------------------#


# Entraîner le modèle SVM radial
svm_radial_100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_copula_100,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "ROC",
  preProcess = c("center", "scale")
)


plot(svm_radial_100)


predictions2_100 <- predict(svm_radial_100, newdata = test_data)
cm2_100 <- confusionMatrix(predictions2_100, test_data$MCOMPLICATIONS,positive = "YES")
F1_100 <- 2 * (cm2_100$byClass["Pos Pred Value"] * cm2_100$byClass["Sensitivity"]) /
  (cm2_100$byClass["Pos Pred Value"] + cm2_100$byClass["Sensitivity"])
# Predict probabilities on test set
predictions2_100  <- predict(svm_radial_100, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions2_100[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)


#--------------------- Radial SVM copula 200 -------------------------------#


# Entraîner le modèle SVM radial
svm_radial_200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_copula_200,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "ROC",
  preProcess = c("center", "scale")
)


plot(svm_radial_200)


predictions2_200 <- predict(svm_radial_200, newdata = test_data)
cm2_200 <- confusionMatrix(predictions2_200, test_data$MCOMPLICATIONS,positive = "YES")
F1_200 <- 2 * (cm2_200$byClass["Pos Pred Value"] * cm2_200$byClass["Sensitivity"]) /
  (cm2_200$byClass["Pos Pred Value"] + cm2_200$byClass["Sensitivity"])
# Predict probabilities on test set
predictions2_200  <- predict(svm_radial_200, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions2_200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)













#--------------------- Polynomial SVM -------------------------------#

# Define training control: 5-fold CV
train_ctrl <- trainControl(
  method = "cv",          # cross-validation
  number = 10,             # 5 folds
  classProbs = TRUE,      # if classification
  summaryFunction = twoClassSummary, # for ROC/AUC
  search = "grid"         # Recherche systématique
)


poly_grid <- expand.grid(
  degree = c( 2, 3, 4),             # Keep degrees small
  scale = c(0,0.001, 0.01, 0.1, 1),  # Reasonable scaling factors
  C = c(0.001, 0.01, 0.1, 1,10,20 )   # Cost values (broad but not huge)
)

# Train polynomial SVM
svm_poly <- train(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "svmPoly",
  trControl = train_ctrl,
  tuneGrid = poly_grid,
  metric = "ROC"  ,# Can use "ROC" for AUC
  prob.model = TRUE
)


# View best parameters
print(svm_poly$bestTune)

plot(svm_poly)  # Visualize performance

predictions_poly <- predict(svm_poly, newdata = test_data)
cm_poly <- confusionMatrix(predictions_poly, test_data$MCOMPLICATIONS,positive = "YES")
F1_poly <- 2 * (cm_poly$byClass["Pos Pred Value"] * cm_poly$byClass["Sensitivity"]) /
  (cm_poly$byClass["Pos Pred Value"] + cm_poly$byClass["Sensitivity"])
# Predict probabilities on test set
predictions_poly  <- predict(svm_poly, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions_poly[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)



#--------------------- Polynomial SVM Copula 100 -------------------------------#



# Train polynomial SVM
svm_poly_100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_copula_100,
  method = "svmPoly",
  trControl = train_ctrl,
  tuneGrid = poly_grid,
  metric = "ROC"  ,# Can use "ROC" for AUC
  prob.model = TRUE
)


plot(svm_poly_100)  # Visualize performance

predictions_poly_100 <- predict(svm_poly_100, newdata = test_data)
cm_poly_100 <- confusionMatrix(predictions_poly_100, test_data$MCOMPLICATIONS,positive = "YES")
F1_poly <- 2 * (cm_poly_100$byClass["Pos Pred Value"] * cm_poly_100$byClass["Sensitivity"]) /
  (cm_poly_100$byClass["Pos Pred Value"] + cm_poly_100$byClass["Sensitivity"])
# Predict probabilities on test set
predictions_poly_100  <- predict(svm_poly_100, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions_poly_100[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)



#--------------------- Polynomial SVM Copula 200 -------------------------------#



# Train polynomial SVM
svm_poly_200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_copula_200,
  method = "svmPoly",
  trControl = train_ctrl,
  tuneGrid = poly_grid,
  metric = "ROC"  ,# Can use "ROC" for AUC
  prob.model = TRUE
)


plot(svm_poly_200)  # Visualize performance

predictions_poly_200 <- predict(svm_poly_200, newdata = test_data)
cm_poly_200 <- confusionMatrix(predictions_poly_200, test_data$MCOMPLICATIONS,positive = "YES")
F1_poly <- 2 * (cm_poly_200$byClass["Pos Pred Value"] * cm_poly_200$byClass["Sensitivity"]) /
  (cm_poly_200$byClass["Pos Pred Value"] + cm_poly_200$byClass["Sensitivity"])
# Predict probabilities on test set
predictions_poly_200  <- predict(svm_poly_200, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions_poly_200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)



#--------------------- Polynomial SVM Synthpop 100 -------------------------------#



# Train polynomial SVM
svm_poly_kde100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_100,
  method = "svmPoly",
  trControl = train_ctrl,
  tuneGrid = poly_grid,
  metric = "ROC"  ,# Can use "ROC" for AUC
  prob.model = TRUE
)


plot(svm_poly_kde100)  # Visualize performance

predictions_poly_kde100 <- predict(svm_poly_kde100, newdata = test_data)
cm_poly_kde100 <- confusionMatrix(predictions_poly_kde100, test_data$MCOMPLICATIONS,positive = "YES")
F1_poly <- 2 * (cm_poly_kde100$byClass["Pos Pred Value"] * cm_poly_kde100$byClass["Sensitivity"]) /
  (cm_poly_kde100$byClass["Pos Pred Value"] + cm_poly_kde100$byClass["Sensitivity"])
# Predict probabilities on test set
predictions_poly_kde100  <- predict(svm_poly_kde100, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions_poly_kde100[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)


#--------------------- Polynomial SVM Synthpop 200 -------------------------------#



# Train polynomial SVM
svm_poly_kde200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_200,
  method = "svmPoly",
  trControl = train_ctrl,
  tuneGrid = poly_grid,
  metric = "ROC"  ,# Can use "ROC" for AUC
  prob.model = TRUE
)


plot(svm_poly_kde200)  # Visualize performance

predictions_poly_kde200 <- predict(svm_poly_kde200, newdata = test_data)
cm_poly_kde200 <- confusionMatrix(predictions_poly_kde200, test_data$MCOMPLICATIONS,positive = "YES")
F1_poly <- 2 * (cm_poly_kde200$byClass["Pos Pred Value"] * cm_poly_kde200$byClass["Sensitivity"]) /
  (cm_poly_kde200$byClass["Pos Pred Value"] + cm_poly_kde200$byClass["Sensitivity"])
# Predict probabilities on test set
predictions_poly_kde200  <- predict(svm_poly_kde200, test_data, type = "prob")

# Compute AUC with pROC
auc_log <- roc(response = test_data$MCOMPLICATIONS,
               predictor = predictions_poly_kde200[,"YES"])  # adapt to positive class

auc_val <- auc(auc_log)
print(auc_val)











predictions3 <- predict(svm_poly, newdata = test_data)


cm1 <- confusionMatrix(predictions1, test_data$MCOMPLICATIONS,positive = "YES")

cm2 <- confusionMatrix(predictions3, test_data$MCOMPLICATIONS,positive = "YES")
cm2 <- confusionMatrix(predictions4, test_data$MCOMPLICATIONS,positive = "YES")




imp1 <- varImp(svm_radial)
imp2 <- varImp(svm_poly)


# Plot
plot(imp, main="SVM Feature Importance")
plot(imp1, main="SVM Feature Importance")
plot(imp2, main="SVM Feature Importance")
plot(imp3, main="LR Importance")



library(pROC)

# Get predicted probabilities (for ROC)
prob1 <- predict(svm_linear, newdata = test_data, type = "prob")[,2]
prob2 <- predict(svm_radial, newdata = test_data, type = "prob")[,2]
prob3 <- predict(svm_poly, newdata = test_data, type = "prob")[,2]
prob4 <- predict(log_model, newdata = test_data, type = "prob")[,2]

# True class (must be factor with positive class first)
true_class <- test_data$MCOMPLICATIONS

# ROC curves
roc1 <- roc(true_class, prob1, levels = rev(levels(true_class)))
roc2 <- roc(true_class, prob2, levels = rev(levels(true_class)))
roc3 <- roc(true_class, prob3, levels = rev(levels(true_class)))
roc4 <- roc(true_class, prob4, levels = rev(levels(true_class)))




# Convert to data frame for ggplot
roc_df <- bind_rows(
  data.frame(
    fpr = 1 - roc1$specificities,
    tpr = roc1$sensitivities,
    Model = paste0("SVM Linear (AUC=", round(auc(roc1), 3), ")")
  ),
  data.frame(
    fpr = 1 - roc2$specificities,
    tpr = roc2$sensitivities,
    Model = paste0("SVM Radial (AUC=", round(auc(roc2), 3), ")")
  ),
  data.frame(
    fpr = 1 - roc3$specificities,
    tpr = roc3$sensitivities,
    Model = paste0("SVM Poly (AUC=", round(auc(roc3), 3), ")")
  ),
  data.frame(
    fpr = 1 - roc4$specificities,
    tpr = roc4$sensitivities,
    Model = paste0("Logistic Regression (AUC=", round(auc(roc4), 3), ")")
  )
)

# Plot with ggplot2
ggplot(roc_df, aes(x = fpr, y = tpr, color = Model)) +
  geom_line(size = 1.2) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray") +
  labs(
    title = "ROC Curves with AUC (SVMs vs Logistic Regression)",
    x = "False Positive Rate (1 - Specificity)",
    y = "True Positive Rate (Sensitivity)",
    color = "Model"
  ) 














# Predict probabilities on test set
svm_probs <- predict(svm_poly, newdata = test_data, type = "prob")

# Compute AUC with pROC
roc_obj <- roc(response = test_data$MCOMPLICATIONS,
               predictor = svm_probs[, "0"])  # adapt to positive class

auc_val <- auc(roc_obj)
print(auc_val)

# Plot ROC curve
plot(roc_obj, col = "blue", main = paste("SVM ROC Curve - AUC =", round(auc_val, 3)))


#################################



# Fit logistic regression model
logistic <- train(
  MCOMPLICATIONS ~ ., 
  data = train_data,
  method = "glm",
  family = "binomial",
  metric = "Accuracy",               # use ROC (AUC) as metric
  trControl = train_control, prob
)



roc_obj <- roc(
  response = logistic$pred$obs,
  predictor = logistic$pred,  # Probability of positive class
  levels = rev(levels(logistic$pred$obs))
)
logistic$pred
plot(roc_obj, main = "ROC Curve with AUC")
auc(roc_obj)

hist(df$PLATELET)

data2 <- df[,-c(14,15,16)]

colnames(df)

# Logistic regression
model <- glm(MCOMPLICATIONS ~ ., 
             data = data2, 
             family = binomial)

summary(model)


colnames(data1)


# Predicted probabilities
pred_probs <- predict(model,  type = "response")

confusionMatrix(pred_probs, test_data$MCOMPLICATIONS)


# ROC & AUC
roc_obj <- roc(data1$MCOMPLICATIONS, pred_probs)
auc_val <- auc(roc_obj)

# Extract ROC curve data for ggplot
roc_df <- data.frame(
  tpr = rev(roc_obj$sensitivities),   # True Positive Rate
  fpr = rev(1 - roc_obj$specificities) # False Positive Rate
)

# Plot with ggplot
ggplot(roc_df, aes(x = fpr, y = tpr)) +
  geom_line(color = "blue", size = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(title = paste("ROC Curve (AUC =", round(auc_val, 3), ")"),
       x = "False Positive Rate (1 - Specificity)",
       y = "True Positive Rate (Sensitivity)") +
  theme_minimal(base_size = 14)




#####################

# ------------------------------------------------------------------
# 3. Train Logistic Regression with caret
# ------------------------------------------------------------------
ctrl <- trainControl(method = "cv", number = 10, 
                     classProbs = TRUE,      # important for ROC
                     summaryFunction = twoClassSummary)

set.seed(123)
logit_model <- train(Class ~ ., data = trainData,
                     method = "glm",         # logistic regression
                     family = "binomial",
                     trControl = ctrl,
                     metric = "ROC")         # optimize for AUC

print(logit_model)

# ------------------------------------------------------------------
# 4. Predictions
# ------------------------------------------------------------------
pred_class <- predict(logit_model, newdata = testData)            # predicted classes
pred_prob  <- predict(logit_model, newdata = testData, type="prob") # predicted probabilities

# ------------------------------------------------------------------
# 5. Confusion Matrix
# ------------------------------------------------------------------
cm <- confusionMatrix(pred_class, testData$Class, positive = "Good")
print(cm)

# Extract Accuracy
accuracy <- cm$overall["Accuracy"]
print(paste("Accuracy:", round(accuracy, 3)))

# ------------------------------------------------------------------
# 6. ROC Curve and AUC
# ------------------------------------------------------------------
roc_obj <- roc(response = testData$Class,
               predictor = pred_prob$Good,   # probability of positive class
               levels = rev(levels(testData$Class)))

plot(roc_obj, col="blue", main="ROC Curve - Logistic Regression")
auc_value <- auc(roc_obj)
print(paste("AUC:", round(auc_value, 3)))
