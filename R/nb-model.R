#-----------------------------------------
# 2. Set up cross-validation
#-----------------------------------------
ctrl <- trainControl(
  method = "cv",         # k-fold cross-validation
  number = 10,           # 10 folds
  classProbs = TRUE,     # needed for ROC AUC
  summaryFunction = twoClassSummary # use if binary outcome
)

#-----------------------------------------
# 3. Train Naive Bayes model
#-----------------------------------------
set.seed(123)

nb_model <- train(
  MCOMPLICATIONS ~ .,     # formula: predict MCOMPLICATIONS using all predictors
  data = train_kde_100,
  method = "naive_bayes", # caret Naive Bayes (from klaR or naivesbayes package)
  trControl = ctrl,
  metric = "ROC"          # optimize for ROC
)


predictionsNB<- predict(nb_model, newdata = test_data)

cm_nb<- confusionMatrix(predictionsNB, test_data$MCOMPLICATIONS,positive = "YES")


F1_nb <- 2 * (cm_nb$byClass["Pos Pred Value"] * cm_nb$byClass["Sensitivity"]) /
  (cm_nb$byClass["Pos Pred Value"] + cm_nb$byClass["Sensitivity"])

