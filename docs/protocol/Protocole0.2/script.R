library(keras)
library(forecast)
library(tidyverse)
library(readxl)
library(e1071)


# Load your dataset (assuming your dataset is in a .csv file)
data <- read_excel("monthly_data.xlsx", 
                           sheet = "ts")


data <- data[, c(1,6)]
attach(data)
View(data)

sum(na.omit( data$Severe_preeclampsia_ECLAMPSIA )   )
# Convert the data to time series format (monthly)
data$periodname <- as.Date(data$periodname)

data_ts <- ts(data$Severe_preeclampsia_ECLAMPSIA,
              start=c(2018,6), frequency=12) # Example for monthly data

# Plotting the time series data
ggplot(data, aes(x=periodname, y=Severe_preeclampsia_ECLAMPSIA)) +
  geom_line() +
  labs(title="Preeclampsia Prevalence Over Time", 
       x="Time", y="Prevalence")

plot(data_ts)


# Check for missing data and impute if necessary
data_ts <- na.interp(data_ts) # Uses linear interpolation to fill missing values



# Normalize data
scaler <- function(x) {(x - min(x)) / (max(x) - min(x))}
ts_data_scaled <- scaler(data_ts)

# Create sequences for supervised learning
create_sequences <- function(data, n_steps) {
  X <- y <- numeric()
  for (i in 1:(length(data)-n_steps)) {
    X <- rbind(X, data[i:(i+n_steps-1)])
    y <- c(y, data[i+n_steps])
  }
  return(list(X = array(X, dim = c(nrow(X), n_steps, 1)), 
              y = y))
}

n_steps <- 12  # Number of time steps to look back
sequences <- create_sequences(ts_data_scaled, n_steps)
X <- sequences$X
y <- sequences$y

# Split into train/test
train_size <- floor(0.8 * length(y))
X_train <- X[1:train_size,,]
y_train <- y[1:train_size]
X_test <- X[(train_size+1):length(y),,]
y_test <- y[(train_size+1):length(y)]







library(reticulate)
py_config()

model <- keras_model_sequential() %>%
  layer_gru(units = 50, 
            input_shape = c(n_steps, 1), 
            return_sequences = TRUE) %>%
  layer_dropout(rate = 0.2) %>%
  layer_gru(units = 50) %>%
  layer_dropout(rate = 0.2) %>%
  layer_dense(units = 1)


model %>% compile(
  optimizer = optimizer_adam(learning_rate = 0.001),
  loss = "mse",
  metrics = c("mae")
)

summary(model)

### Model training

history <- model %>% fit(
  X_train, y_train,
  epochs = 50,
  batch_size = 32,
  validation_split = 0.2,
  verbose = 1,
  callbacks = list(
    callback_early_stopping(patience = 5),
    callback_reduce_lr_on_plateau(factor = 0.1, patience = 3)
  )
)

plot(history)




# Evaluate on test set
test_perf <- model %>% evaluate(X_test, y_test)
cat("Test MSE:", test_perf["loss"], "Test MAE:", test_perf["mae"])

# Make predictions
predictions <- model %>% predict(X_test)

# Inverse scaling function
inverse_scaler <- function(x, min_val, max_val) {
  x * (max_val - min_val) + min_val
}

# Convert back to original scale
min_val <- min(data_ts)
max_val <- max(data_ts)
predictions_orig <- inverse_scaler(predictions, min_val, max_val)
y_test_orig <- inverse_scaler(y_test, min_val, max_val)



results <- data.frame(
  Time = time[(length(time)-length(y_test)+1):length(time)],
  Actual = y_test_orig,
  Predicted = predictions_orig
)

ggplot(results, aes(x = Time)) +
  geom_line(aes(y = Actual, color = "Actual")) +
  geom_line(aes(y = Predicted, color = "Predicted"), linetype = "dashed") +
  labs(title = "GRU Time Series Forecasting",
       x = "Time",
       y = "Value") +
  scale_color_manual(values = c("Actual" = "black", "Predicted" = "red")) +
  theme_minimal()









# Create lagged features (lags for the last 3 months)
data_lagged <- data %>%
  tk_augment_lags(Severe_preeclampsia_ECLAMPSIA, .lags = 1:3)  # Lags for 1, 2, 3 months

# Check the first few rows to ensure lag features were created
head(data_lagged)


# Remove rows with missing values due to lagging
data_lagged_clean <- na.omit(data_lagged)

# Split the data into training and testing (80% for training, 20% for testing)
train_size <- floor(0.8 * nrow(data_lagged_clean))
train_data <- data_lagged_clean[1:train_size, ]
test_data <- data_lagged_clean[(train_size + 1):nrow(data_lagged_clean), ]

# Define target and features
target <- "Severe_preeclampsia_ECLAMPSIA"
features <- c("Severe_preeclampsia_ECLAMPSIA_lag1", 
              "Severe_preeclampsia_ECLAMPSIA_lag2", 
              "Severe_preeclampsia_ECLAMPSIA_lag3")

# Prepare training and test data for the model
train_x <- train_data[features]  # Input features for training
train_y <- train_data[[target]]  # Target variable for training
test_x <- test_data[features]  # Input features for testing
test_y <- test_data[[target]]  # Target variable for testing



# Define the grid for hyperparameters (C and sigma)
svm_grid <- expand.grid(
  C = c(0.1, 1, 10),          # Regularization parameter
  sigma = c(0.01, 0.1, 0.5)  # RBF kernel parameter (sigma)
)
library(caret)
# Set up cross-validation method
train_control <- trainControl(
  method = "cv",              # Cross-validation method
  number = 10,                 # Number of folds
  search = "grid"             # Grid search
)

# Train the model using caret's train() function for grid search
svm_tune <- train(
  x = train_x, 
  y = train_y, 
  method = "svmRadial",  # SVM with RBF kernel
  trControl = train_control,  # Cross-validation settings
  tuneGrid = svm_grid,        # Hyperparameter grid
  metric = "RMSE"             # Use RMSE for optimization
)

# View the results of grid search
print(svm_tune)



# Get the best model based on grid search
best_model <- svm_tune$finalModel

# Make predictions on the test set
predictions <- predict(best_model, test_x)

# Combine predictions with actual values for comparison
results <- data.frame(
  Date = test_data$periodname,
  Actual = test_y,
  Predicted = predictions
)

# Print results
print(results)

# Plot Actual vs Predicted values
ggplot(results, aes(x = Date)) +
  geom_line(aes(y = Actual, color = "Actual")) +
  geom_line(aes(y = Predicted, color = "Predicted")) +
  labs(title = "Actual vs Predicted Pre-eclampsia Prevalence",
       x = "Date", y = "Preeclampsia Prevalence") +
  scale_color_manual(values = c("Actual" = "blue", "Predicted" = "red"))

###########################################################################################


# lET'S IMPORT THE DATA
library(forcats)
library(caret)
library(dplyr)
library(metrica)
library(rpart.plot)         #    for    plotting    decision    trees
library(vip)                                           #    for    feature    importance
library(pdp)
library(parallel)
library(doParallel)
library(caret)

library(readxl)
df <- read_excel("C:/Users/User/Downloads/Preeclampsia_Eclampsia_Data_Collection_Form_-_all_versions_-_labels_-_2025-07-09-18-19-12.xlsx", 
                 sheet = "Feuil2")



df$REFFERED <- df$REFFERED %>%
  fct_recode(
    "NO" = "No",
    "YES" = "Yes",
  )



df$CESAREAN <- df$CESAREAN  %>%
  fct_recode(
    "NO" = "No",
    "YES" = "Yes",
    
  )

df$RHESUS <- df$RHESUS %>%
  fct_recode(
    "Negative" = "Minus",
    "Positive" = "Plus"
  )

















df <- df %>%
  mutate(OUTCOME = case_when(
    MCOMPLICATIONS == "YES" | IDEATH == "YES" ~ 1,
    TRUE ~ 0
  ))

# Calcul des proportions de chaque classe
class_proportions <- prop.table(table(df$OUTCOME))



## Recoding df$MPREGNANCY into df$MPREGNANCY
df$MPREGNANCY <- df$MPREGNANCY %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

## Recoding df$MPREGNANCY into df$MPREGNANCY_rec
df$PARITY <- df$PARITY %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$REFFERED <- df$REFFERED %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES",
    "0" = "No",
    "1" = "Yes",
  )

df$LOXEN <- df$LOXEN %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$ALDOMET <- df$ALDOMET %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$MgSO4 <- df$MgSO4  %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES"
  )

df$CESAREAN <- df$CESAREAN  %>%
  fct_recode(
    "0" = "NO",
    "1" = "YES",
    "0" = "No",
    "1" = "Yes",
    
  )

df$RHESUS <- df$RHESUS %>%
  fct_recode(
    "0" = "Minus",
    "1" = "Plus",
    "0" = "Negative",
    "1" = "Positive",
    
  )



######### One hot encoded pour les variables quali

one_hot_encoded1 <- model.matrix(~ df$DIAGNOSTIC- 1, df)
one_hot_encoded2 <- model.matrix(~ df$BLOOD - 1, df)


colnames(one_hot_encoded1) <- c("D0", "D1", 
                                "D2")

colnames(one_hot_encoded2) <-c("B0", "B1", 
                               "B2", "B3")

# name <- unique(df$Loan_ID)
# colnames(one_hot_encoded3) <- sort(name)

data <- cbind(df[,c(-6,-7,-20, -21, -22)],one_hot_encoded1, one_hot_encoded2)


#################
# Calcul des proportions de chaque classe
class_proportions <- prop.table(table(mcomp$MCOMPLICATIONS))
# 
# # Calcul des poids inverses des proportions pour donner plus de poids à la classe minoritaire
# # On inverse les proportions pour que la classe minoritaire ait un poids plus élevé
# weights <- 1 / class_proportions
# weights <- weights / sum(weights)  # Normalisation pour que la somme des poids soit égale à 1
# 
# # Afficher les poids
# print(weights)
# 

data <- na.omit(data)
sum(is.na(data))



data$OUTCOME <- as.factor(data$OUTCOME)

########

# Diviser les données en entraînement et test
set.seed(123)
train_index <- createDataPartition(data$OUTCOME, p = 0.8, list = FALSE)

train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# Configurer le cluster pour utiliser 3 cœurs
cluster <- makeCluster(3)  # Utiliser 3 cœurs
registerDoParallel(cluster)



# Configurer trainControl
train_control <- trainControl(
  method = "repeatedcv",  # Validation croisée répétée
  number = 10,             # 5 plis
  repeats = 3,           # 3 répétitions

  search = "grid"         # Recherche systématique
)

# Définir une grille de recherche optimale
tune_grid <- expand.grid(
  sigma = c(0.000005, 10),  # Grille pour sigma
  C = c(0.0005,50) )              # Grille pour C


# Entraîner le modèle SVM radial
svm_model2 <- train(
  OUTCOME ~ .,
  data = train_data,
  method = "svmRadial" ,
  trControl = train_control,
  tuneGrid = tune_grid
)






# Define tuning grid for polynomial kernel
poly_grid <- expand.grid(
  degree = c(2, 3, 4),       # Polynomial degree
  scale = c(0.1, 1, 10),     # Kernel scaling
  C = 2^seq(-5, 5, length=5) # Cost parameter
)

# Train polynomial SVM
svm_poly <- train(
  OUTCOME ~ .,
  data = data,
  method = "svmPoly",
  trControl = train_control,
  tuneGrid = poly_grid,
  metric = "Accuracy"  # Can use "ROC" for AUC
)


# View best parameters
print(svm_poly$bestTune)

plot(svm_poly)  # Visualize performance







# Define tuning grid for linear kernel
linear_grid <- expand.grid(
  C = 2^seq(-5, 5, length=10)  # Cost parameter only for linear
)

# Train linear SVM
svm_linear <- train(
  OUTCOME ~ .,
  data = data,
  method = "svmLinear",
  trControl =  train_control,
  tuneGrid = linear_grid,
  metric = "Accuracy"
)

# View best parameters
print(svm_linear$bestTune)
plot(svm_linear)



names(getModelInfo())



predictions <- predict(svm_model2, newdata = test_data)
predictions <- predict(svm_poly, newdata = test_data)
predictions <- predict(svm_linear, newdata = test_data)
confusionMatrix(predictions, test_data$OUTCOME)





imp <- varImp(svm_model2)
imp1 <- varImp(svm_poly)
imp2 <- varImp(svm_poly)

# Plot
plot(imp, main="SVM Feature Importance")
plot(imp1, main="SVM Feature Importance")
plot(imp2, main="SVM Feature Importance")

##############  Prediction  ##########################

df1 <- read_csv("bluechip-summit-credit-worthiness-prediction/Test.csv")

df1$Dependents <- df1$Dependents %>%
  fct_recode(
    "3" = "3+")

df1$Gender <- factor(df1$Gender)  
df1$Married <- factor(df1$Married)
df1$Education <- factor(df1$Education)
df1$Self_Employed <- factor(df1$Self_Employed)
df1$Credit_History <- factor(df1$Credit_History)
df1$Property_Area <- factor(df1$Property_Area)
df1$Dependents <- factor(df1$Dependents)

######### One hot encoded pour les variables quali

one_hot_encoded11 <- model.matrix(~ df1$Property_Area- 1, df1)
one_hot_encoded21 <- model.matrix(~ df1$Dependents - 1, df1)


colnames(one_hot_encoded21) <- c("Dependents0", "Dependents1", 
                                 "Dependents2",
                                 "Dependents3")

colnames(one_hot_encoded11) <-c("Property_Area0", "Property_Area1", 
                                "Property_Area2")


data1 <- cbind(df1[,c(-2,-5,-13)],one_hot_encoded11, one_hot_encoded21)

data1 <- data1[,-1]


predictions_test <- predict(svm_model2, newdata = data1 )

submission <- data.frame(ID = df1$ID, Loan_Status = predictions_test)
colnames(submission) <- c("ID", "Loan_Status")  # Adapter aux exigences

write.csv(submission, "submission2.csv", row.names = FALSE)

