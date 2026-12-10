source("dStatistics.R")



# Remove near-zero variance predictors
# nzv <- nearZeroVar(train_data)
# train_data <- train_data[, -nzv]
# 
# 
# 
# 
# 
# 
# 
# colnames(train_data)






# library(doParallel)
# cl <- makeCluster(parallel::detectCores() - 1)
# registerDoParallel(cl)








one_hot_encoded1 <- model.matrix(~ df$DIAGNOSIS- 1, df)


colnames(one_hot_encoded1) <-c("D0", "D1", "D2")

data2 <- cbind(df, one_hot_encoded2, one_hot_encoded1)
sum(is.na(data2))

colnames(data2)

data2 <-data2[,c(-5,-4)]
#data1 <-data1[,-4]
# Diviser les données en entraînement et test
set.seed(123)
train_index <- createDataPartition(data2$MCOMPLICATIONS, p = 0.80, list = FALSE)

train_data <- data2[train_index, ]
test_data <- data2[-train_index, ]

test_data$MCOMPLICATIONS








library(future)
plan(multisession)



  
  for(dataset_name in names(datasets)) {
    
    cat("\n", rep("-", 80), "\n", sep = "")
    cat("DATASET:", dataset_name, "\n")
    cat(rep("-", 80), "\n\n", sep = "")
    
    train_set <- datasets[[dataset_name]]
    
    # ========================================================================
    # 1. SVM RADIAL
    # ========================================================================
    
    cat("Training: SVM RADIAL...\n")
    
    # Set seed for reproducibility
    set.seed(123)
    
    # Configurer trainControl
    train_control <- trainControl(
      method = "cv",  # Validation croisée répétée
      number = 10,             # 10 plis
      search = "grid"  ,       # Recherche systématique
      savePredictions = "final",
      classProbs = TRUE,
      summaryFunction = twoClassSummary
    )
    
    # Defining search grid 
    tune_grid <- expand.grid(
      sigma = c(0.001, 0.01, 0.1, 1),  # Grille pour sigma
      C = 10^runif(15, -1, 2) )              # Grille pour C
    
    
    # Entraîner le modèle SVM radial
    svm_rad_model <- caret::train(
      MCOMPLICATIONS ~ .,
      data = train_set,
      method = "svmRadial" ,
      trControl = train_control,
      tuneGrid = tune_grid,
      metric = "ROC"
    )
    
    
    
    # Predictions
    svm_rad_pred_prob <- predict(svm_rad_model, test_data, type = "prob")[,"YES"]
    svm_rad_pred_class <- predict(svm_rad_model, test_data,  type = "raw")
    # Evaluate
    svm_rad_results <- evaluate_model(svm_rad_pred_prob, svm_rad_pred_class,
                                      test_data$MCOMPLICATIONS,
                                      "svm_rad", dataset_name)
    all_results[[paste(dataset_name, "svm_rad", sep = "_")]] <- svm_rad_results
    
    
  }  
  
  
  
  
  
  for(dataset_name in names(datasets)) {
    
    cat("\n", rep("-", 80), "\n", sep = "")
    cat("DATASET:", dataset_name, "\n")
    cat(rep("-", 80), "\n\n", sep = "")
    
    train_set <- datasets[[dataset_name]]
    
    # ========================================================================
    # 1. SVM POLYNOMIAL
    # ========================================================================
    
    cat("Training: SVM POLYNOMIAL...\n")
    
    # Set seed for reproducibility
    set.seed(123)
    
    # Define training control: 10-fold CV
    train_ctrl <- trainControl(
      method = "cv",          # cross-validation
      number = 10,             # 5 folds
      savePredictions = "final", # store predictions
      classProbs = TRUE,      # if classification
      summaryFunction = twoClassSummary, # for ROC/AUC
      search = "grid"         # Recherche systématique
    )
    
    
    set.seed(123)
    poly_grid <- expand.grid(
      degree = c(2, 3),                    
      scale = c(0.01, 0.1),                
      C = c(0.1, 1, 10)                    
    )
    
    
    # Train polynomial SVM
    svm_poly_model <- caret::train(
      MCOMPLICATIONS ~ .,
      data = train_set,
      method = "svmPoly",
      trControl = train_ctrl,
      tuneGrid = poly_grid,
      metric = "ROC"  ,# Can use "ROC" for AUC
      prob.model = TRUE
    )
    
    
    # Predictions
    svm_poly_pred_prob <- predict(svm_poly_model, test_data, type = "prob")[,"YES"]
    svm_poly_pred_class <- predict(svm_poly_model, test_data,  type = "raw")
    # Evaluate
    svm_poly_results <- evaluate_model(svm_poly_pred_prob, svm_poly_pred_class,
                                           test_data$MCOMPLICATIONS,
                                           "svm_poly", dataset_name)
    all_results[[paste(dataset_name, "svm_poly", sep = "_")]] <- svm_poly_results
    
    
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
  metric = "ROC"
)

print(svm_radial$bestTune)

plot(svm_radial)


predictionsSVMrad <- predict(svm_radial, newdata = test_data)
cm_SVMrad <- confusionMatrix(predictionsSVMrad, test_data$MCOMPLICATIONS,positive = "YES")


F1_SVMrad <- 2 * (cm_SVMrad$byClass["Pos Pred Value"] * cm_SVMrad$byClass["Sensitivity"]) /
  (cm_SVMrad$byClass["Pos Pred Value"] + cm_SVMrad$byClass["Sensitivity"])









##### cOPULA 100



# Entraîner le modèle SVM radial
svm_radial_100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_copula_100,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "F1"
)

print(svm_radial_100$bestTune)

plot(svm_radial_100)


predictionsSVMrad <- predict(svm_radial_100, newdata = test_data)
cm_SVMrad_100 <- confusionMatrix(predictionsSVMrad, test_data$MCOMPLICATIONS,positive = "YES")


F1_SVMrad_100 <- 2 * (cm_SVMrad_100$byClass["Pos Pred Value"] * cm_SVMrad_100$byClass["Sensitivity"]) /
  (cm_SVMrad_100$byClass["Pos Pred Value"] + cm_SVMrad_100$byClass["Sensitivity"])


















##### kde 100

# Entraîner le modèle SVM radial
svm_radial_100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_100,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "F1"
)

print(svm_radial_100$bestTune)

plot(svm_radial_100)


predictionsSVMrad <- predict(svm_radial_100, newdata = test_data)
cm_SVMrad_100 <- confusionMatrix(predictionsSVMrad, test_data$MCOMPLICATIONS,positive = "YES")


F1_SVMrad_100 <- 2 * (cm_SVMrad_100$byClass["Pos Pred Value"] * cm_SVMrad_100$byClass["Sensitivity"]) /
  (cm_SVMrad_100$byClass["Pos Pred Value"] + cm_SVMrad_100$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsSVMrad <- predict(svm_radial_100, test_data, type = "prob")
library(pROC)
# Compute AUC with pROC
auc_rf <- roc(response = test_data$MCOMPLICATIONS,
              predictor = predictionsSVMrad[,"YES"])  # adapt to positive class

auc_val <- auc(auc_rf)
print(auc_val)


##### kde 200

# Entraîner le modèle SVM radial
svm_radial_200 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_200,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid,
  metric = "F1"
)

print(svm_radial_200$bestTune)

plot(svm_radial_200)


predictionsSVMrad <- predict(svm_radial_200, newdata = test_data)
cm_SVMrad_200 <- confusionMatrix(predictionsSVMrad, test_data$MCOMPLICATIONS,positive = "YES")


F1_SVMrad_200 <- 2 * (cm_SVMrad_200$byClass["Pos Pred Value"] * cm_SVMrad_200$byClass["Sensitivity"]) /
  (cm_SVMrad_200$byClass["Pos Pred Value"] + cm_SVMrad_200$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsSVMrad <- predict(svm_radial_200, test_data, type = "prob")
library(pROC)
# Compute AUC with pROC
auc_rf <- roc(response = test_data$MCOMPLICATIONS,
              predictor = predictionsSVMrad[,"YES"])  # adapt to positive class

auc_val <- auc(auc_rf)
print(auc_val)






#--------------------- Polynomial SVM -------------------------------#

# Define training control: 10-fold CV
train_ctrl <- trainControl(
  method = "cv",          # cross-validation
  number = 10,             # 5 folds
  savePredictions = "final", # store predictions
  classProbs = TRUE,      # if classification
  summaryFunction = twoClassSummary, # for ROC/AUC
  search = "grid"         # Recherche systématique
)


poly_grid <- expand.grid(
  degree = c( 2, 3, 4),             # Keep degrees small
  scale = c(0, 0.001, 0.01, 0.1),  # Reasonable scaling factors
  C = c(0.001, 0.01 )   # Cost values (broad but not huge)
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

predictionsSVMpoly <- predict(svm_poly, newdata = test_data)
cm_SVMpoly<- confusionMatrix(predictionsSVMpoly, test_data$MCOMPLICATIONS,positive = "YES")


F1_SVMpoly <- 2 * (cm_SVMpoly$byClass["Pos Pred Value"] * cm_SVMpoly$byClass["Sensitivity"]) /
  (cm_SVMpoly$byClass["Pos Pred Value"] + cm_SVMpoly$byClass["Sensitivity"])






#### KDE 100

# Train polynomial SVM
svm_poly100 <- train(
  MCOMPLICATIONS ~ .,
  data = train_kde_100,
  method = "svmPoly",
  trControl = train_ctrl,
  tuneGrid = poly_grid,
  metric = "ROC"  ,# Can use "ROC" for AUC
  prob.model = TRUE
)


# View best parameters
print(svm_poly100$bestTune)

plot(svm_poly100)  # Visualize performance

predictionsSVMpoly <- predict(svm_poly100, newdata = test_data)
cm_SVMpoly<- confusionMatrix(predictionsSVMpoly, test_data$MCOMPLICATIONS,positive = "YES")


F1_SVMpoly <- 2 * (cm_SVMpoly$byClass["Pos Pred Value"] * cm_SVMpoly$byClass["Sensitivity"]) /
  (cm_SVMpoly$byClass["Pos Pred Value"] + cm_SVMpoly$byClass["Sensitivity"])

# Predict probabilities on test set
predictionsSVMpoly  <- predict(svm_poly100, test_data, type = "prob")

# Compute AUC with pROC
auc_rf <- roc(response = test_data$MCOMPLICATIONS,
              predictor = predictionsSVMpoly [,"YES"])  # adapt to positive class

auc_val <- auc(auc_rf)
print(auc_val)












imp <- varImp(svm_linear)
imp1 <- varImp(svm_radial)
imp2 <- varImp(svm_poly)
imp3 <- varImp(log_model)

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
