# Load required libraries
library(randomForest)
library(caret)
library(pROC)
library(ROSE)

# ==========================================
# RANDOM FOREST MODEL
# ==========================================

# Set seed for reproducibility
set.seed(123)

# Split data (80-20)
train_index <- createDataPartition(df$outcome, p = 0.8, list = FALSE)
train_data <- df[train_index, ]
test_data <- df[-train_index, ]

# Handle imbalanced data with ROSE (if needed)
train_balanced <- ROSE(outcome ~ ., data = train_data, seed = 123)$data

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
  outcome ~ .,
  data = train_data,
  method = "rf",
  trControl = ctrl,
  tuneGrid = rf_grid,
  ntree = 500,
  importance = TRUE,
  metric = "ROC"
)

# Predictions
rf_pred_prob <- predict(rf_model, test_data, type = "prob")
rf_pred_class <- predict(rf_model, test_data)

# Alternatively, use randomForest directly for more control
rf_direct <- randomForest(
  outcome ~ .,
  data = train_balanced,
  ntree = 500,
  mtry = best_mtry,
  importance = TRUE,
  proximity = FALSE
)

# Feature importance
importance(rf_direct)
varImpPlot(rf_direct)

# Predictions from direct model
rf_pred_prob_direct <- predict(rf_direct, test_data, type = "prob")