# ============================================================================
# STATISTICAL MODELS: COMPARISON ACROSS AUGMENTATION METHODS
# ============================================================================

library(caret)
library(pROC)
library(arm)           # Bayesian GLM
library(glmnet)        # Penalized regression
library(caTools)       # LogitBoost
library(dplyr)

# ============================================================================
# PREPARE DATA
# ============================================================================

# Ensure outcome is factor
datasets <- list(
  "Initial" = train_data,
  "Copula_100" = train_copula_100,
  "KDE_100" = train_kde_100,
  "Copula_200" = train_copula_200,
  "KDE_200" = train_kde_200
  
)

# Prepare all datasets
for(name in names(datasets)) {
  datasets[[name]]$MCOMPLICATIONS <- factor(datasets[[name]]$MCOMPLICATIONS,
                                            levels = c("NO", "YES"))
}

test_data$MCOMPLICATIONS <- factor(test_data$MCOMPLICATIONS,
                                   levels = c("NO", "YES"))

cat("Datasets prepared:\n")
for(name in names(datasets)) {
  cat(sprintf("  %s: %d samples\n", name, nrow(datasets[[name]])))
}

# ============================================================================
# EVALUATION FUNCTION
# ============================================================================

evaluate_model <- function(pred_prob, pred_class, true_class, model_name, dataset_name) {
  
  # Ensure factors
  true_class <- factor(true_class, levels = c("NO", "YES"))
  pred_class <- factor(pred_class, levels = c("NO", "YES"))
  
  # Confusion Matrix
  cm <- confusionMatrix(pred_class, true_class, positive = "YES")
  
  # ROC and AUC
  roc_obj <- roc(as.numeric(true_class == "YES"), pred_prob, quiet = TRUE)
  auc_val <- auc(roc_obj)
  
  # Metrics
  results <- list(
    Model = model_name,
    Dataset = dataset_name,
    AUC = as.numeric(auc_val),
    Accuracy = as.numeric(cm$overall["Accuracy"]),
    Sensitivity = as.numeric(cm$byClass["Sensitivity"]),
    Specificity = as.numeric(cm$byClass["Specificity"]),
    F1_Score = as.numeric(cm$byClass["F1"]),
    PPV = as.numeric(cm$byClass["Pos Pred Value"]),
    NPV = as.numeric(cm$byClass["Neg Pred Value"])
  )
  
  return(results)
}

# ============================================================================
# FUNCTION TO EXTRACT SIGNIFICANT VARIABLES
# ============================================================================

extract_significant_vars <- function(model_obj, model_type) {
  
  if(model_type == "glm" || model_type == "bayesglm") {
    # Standard or Bayesian GLM
    coef_summary <- summary(model_obj)$coefficients
    sig_vars <- rownames(coef_summary)[coef_summary[, 4] < 0.05]
    sig_vars <- sig_vars[sig_vars != "(Intercept)"]
    
    # Get coefficients and p-values
    sig_df <- data.frame(
      Variable = sig_vars,
      Coefficient = coef_summary[sig_vars, "Estimate"],
      P_Value = coef_summary[sig_vars, "Pr(>|z|)"],
      OR = exp(coef_summary[sig_vars, "Estimate"])
    )
    
  } else if(model_type == "glmnet") {
    # Ridge regression
    coefs <- coef(model_obj$finalModel, s = model_obj$bestTune$lambda)
    nonzero <- coefs[coefs[,1] != 0, , drop = FALSE]
    nonzero <- nonzero[rownames(nonzero) != "(Intercept)", , drop = FALSE]
    
    sig_df <- data.frame(
      Variable = rownames(nonzero),
      Coefficient = nonzero[,1],
      OR = exp(nonzero[,1])
    )
    sig_df <- sig_df[order(-abs(sig_df$Coefficient)), ]
    
  } else if(model_type == "logitboost") {
    # LogitBoost - use variable importance
    var_imp <- varImp(model_obj, scale = FALSE)
    top_vars <- head(var_imp$importance, 10)
    
    sig_df <- data.frame(
      Variable = rownames(top_vars),
      Importance = top_vars[,1]
    )
    sig_df <- sig_df[order(-sig_df$Importance), ]
  }
  
  return(sig_df)
}

# ============================================================================
# STORAGE FOR RESULTS
# ============================================================================

all_results <- list()
all_significant_vars <- list()

# ============================================================================
# TRAIN AND EVALUATE ALL MODELS
# ============================================================================

cat("\n", rep("=", 80), "\n", sep = "")
cat("TRAINING STATISTICAL MODELS ACROSS DATASETS\n")
cat(rep("=", 80), "\n\n", sep = "")

models_to_train <- c("Logistic_Regression", "LogitBoost", "Ridge_Regression", "Bayesian_LR")

for(dataset_name in names(datasets)) {
  
  cat("\n", rep("-", 80), "\n", sep = "")
  cat("DATASET:", dataset_name, "\n")
  cat(rep("-", 80), "\n\n", sep = "")
  
  train_set <- datasets[[dataset_name]]
  
  # ========================================================================
  # 1. STANDARD LOGISTIC REGRESSION
  # ========================================================================
  
  cat("Training: Standard Logistic Regression...\n")
  
  set.seed(123)
  lr_model <- glm(MCOMPLICATIONS ~ ., 
                  data = train_set, 
                  family = binomial(link = "logit"))
  
  # Predictions
  lr_pred_prob <- predict(lr_model, test_data, type = "response")
  lr_pred_class <- factor(ifelse(lr_pred_prob > 0.5, "YES", "NO"), 
                          levels = c("NO", "YES"))
  
  # Evaluate
  lr_results <- evaluate_model(lr_pred_prob, lr_pred_class, 
                               test_data$MCOMPLICATIONS,
                               "Logistic Regression", dataset_name)
  all_results[[paste(dataset_name, "LR", sep = "_")]] <- lr_results
  
  # Significant variables
  lr_sig <- extract_significant_vars(lr_model, "glm")
  all_significant_vars[[paste(dataset_name, "LR", sep = "_")]] <- lr_sig
  
  cat(sprintf("  AUC: %.4f | Accuracy: %.4f | F1: %.4f\n", 
              lr_results$AUC, lr_results$Accuracy, lr_results$F1_Score))
  cat(sprintf("  Significant variables: %d\n", nrow(lr_sig)))
  
  # ========================================================================
  # 2. LOGITBOOST
  # ========================================================================
  
  cat("\nTraining: LogitBoost...\n")
  
  ctrl <- trainControl(
    method = "cv",
    number = 5,
    classProbs = TRUE,
    summaryFunction = twoClassSummary,
    verboseIter = FALSE
  )
  
  logitboost_grid <- expand.grid(nIter = c(11, 21, 31, 41, 51, 61, 71))
  
  set.seed(123)
  logitboost_model <- train(
    MCOMPLICATIONS ~ .,
    data = train_set,
    method = "LogitBoost",
    trControl = ctrl,
    tuneGrid = logitboost_grid,
    metric = "ROC"
  )
  
  # Predictions
  logitboost_pred_prob <- predict(logitboost_model, test_data, type = "prob")[, "YES"]
  logitboost_pred_class <- predict(logitboost_model, test_data, type = "raw")
  
  # Evaluate
  logitboost_results <- evaluate_model(logitboost_pred_prob, logitboost_pred_class,
                                       test_data$MCOMPLICATIONS,
                                       "LogitBoost", dataset_name)
  all_results[[paste(dataset_name, "LogitBoost", sep = "_")]] <- logitboost_results
  
  # Important variables
  logitboost_sig <- extract_significant_vars(logitboost_model, "logitboost")
  all_significant_vars[[paste(dataset_name, "LogitBoost", sep = "_")]] <- logitboost_sig
  
  cat(sprintf("  AUC: %.4f | Accuracy: %.4f | F1: %.4f\n", 
              logitboost_results$AUC, logitboost_results$Accuracy, 
              logitboost_results$F1_Score))
  cat(sprintf("  Best nIter: %d\n", logitboost_model$bestTune$nIter))
  
  # ========================================================================
  # 3. RIDGE REGRESSION (PENALIZED)
  # ========================================================================
  
  cat("\nTraining: Ridge Regression...\n")
  
  ridge_grid <- expand.grid(
    alpha = 0,  # Ridge
    lambda = 10^seq(-6, 10, length = 60)
  )
  
  set.seed(123)
  ridge_model <- train(
    MCOMPLICATIONS ~ .,
    data = train_set,
    method = "glmnet",
    trControl = ctrl,
    tuneGrid = ridge_grid,
    metric = "ROC"
  )
  
  # Predictions
  ridge_pred_prob <- predict(ridge_model, test_data, type = "prob")[, "YES"]
  ridge_pred_class <- predict(ridge_model, test_data, type = "raw")
  
  # Evaluate
  ridge_results <- evaluate_model(ridge_pred_prob, ridge_pred_class,
                                  test_data$MCOMPLICATIONS,
                                  "Ridge Regression", dataset_name)
  all_results[[paste(dataset_name, "Ridge", sep = "_")]] <- ridge_results
  
  # Important variables
  ridge_sig <- extract_significant_vars(ridge_model, "glmnet")
  all_significant_vars[[paste(dataset_name, "Ridge", sep = "_")]] <- ridge_sig
  
  cat(sprintf("  AUC: %.4f | Accuracy: %.4f | F1: %.4f\n", 
              ridge_results$AUC, ridge_results$Accuracy, ridge_results$F1_Score))
  cat(sprintf("  Best lambda: %.6f\n", ridge_model$bestTune$lambda))
  
  # ========================================================================
  # 4. BAYESIAN LOGISTIC REGRESSION
  # ========================================================================
  
  cat("\nTraining: Bayesian Logistic Regression...\n")
  
  set.seed(123)
  bayesian_model <- train(
    MCOMPLICATIONS ~ .,
    data = train_set,
    method = "bayesglm",
    trControl = ctrl,
    metric = "ROC"
  )
  
  # Predictions
  bayesian_pred_prob <- predict(bayesian_model, test_data, type = "prob")[, "YES"]
  bayesian_pred_class <- predict(bayesian_model, test_data, type = "raw")
  
  # Evaluate
  bayesian_results <- evaluate_model(bayesian_pred_prob, bayesian_pred_class,
                                     test_data$MCOMPLICATIONS,
                                     "Bayesian LR", dataset_name)
  all_results[[paste(dataset_name, "Bayesian", sep = "_")]] <- bayesian_results
  
  # Significant variables
  bayesian_sig <- extract_significant_vars(bayesian_model$finalModel, "bayesglm")
  all_significant_vars[[paste(dataset_name, "Bayesian", sep = "_")]] <- bayesian_sig
  
  cat(sprintf("  AUC: %.4f | Accuracy: %.4f | F1: %.4f\n", 
              bayesian_results$AUC, bayesian_results$Accuracy, 
              bayesian_results$F1_Score))
  cat(sprintf("  Significant variables: %d\n", nrow(bayesian_sig)))
}

# ============================================================================
# COMPILE RESULTS
# ============================================================================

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

# Save results
write.csv(results_df, "statistical_models_results.csv", row.names = FALSE)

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

# ============================================================================
# SIGNIFICANT VARIABLES SUMMARY
# ============================================================================

cat("\n\n", rep("=", 80), "\n", sep = "")
cat("SIGNIFICANT VARIABLES BY MODEL AND DATASET\n")
cat(rep("=", 80), "\n\n", sep = "")

for(key in names(all_significant_vars)) {
  cat(rep("-", 80), "\n")
  cat(key, "\n")
  cat(rep("-", 80), "\n")
  
  sig_vars <- all_significant_vars[[key]]
  
  if(nrow(sig_vars) > 0) {
    if("P_Value" %in% names(sig_vars)) {
      # For GLM models (with p-values)
      print(head(sig_vars[order(sig_vars$P_Value), ], 10))
    } else if("Importance" %in% names(sig_vars)) {
      # For LogitBoost
      print(head(sig_vars, 10))
    } else {
      # For Ridge
      print(head(sig_vars, 10))
    }
  } else {
    cat("No significant variables\n")
  }
  cat("\n")
}

# Save significant variables
for(key in names(all_significant_vars)) {
  filename <- paste0("significant_vars_", key, ".csv")
  write.csv(all_significant_vars[[key]], filename, row.names = FALSE)
}

# ============================================================================
# VISUALIZATIONS
# ============================================================================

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
# ggsave("auc_comparison.png", p1, width = 10, height = 6)

# 2. F1-Score Comparison
p2 <- ggplot(results_df, aes(x = Model, y = F1_Score, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "F1-Score Comparison: Statistical Models Across Datasets",
       x = "Model", y = "F1-Score") +
  scale_fill_brewer(palette = "Set2")

print(p2)
# ggsave("f1_comparison.png", p2, width = 10, height = 6)

# 3. Accuracy Comparison
p3 <- ggplot(results_df, aes(x = Model, y = Accuracy, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Accuracy Comparison: Statistical Models Across Datasets",
       x = "Model", y = "Accuracy") +
  scale_fill_brewer(palette = "Set2")

print(p3)
# ggsave("accuracy_comparison.png", p3, width = 10, height = 6)

# 4. Sensitivity vs Specificity
p4 <- ggplot(results_df, aes(x = Specificity, y = Sensitivity, 
                             color = Model, shape = Dataset)) +
  geom_point(size = 4) +
  theme_minimal() +
  labs(title = "Sensitivity vs Specificity Trade-off",
       x = "Specificity", y = "Sensitivity") +
  xlim(0, 1) + ylim(0, 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", alpha = 0.3)

print(p4)
# ggsave("sensitivity_specificity.png", p4, width = 10, height = 6)

# ============================================================================
# BEST MODEL OVERALL
# ============================================================================

cat("\n\n", rep("=", 80), "\n", sep = "")
cat("OVERALL BEST PERFORMING MODEL\n")
cat(rep("=", 80), "\n\n", sep = "")

best_overall <- results_df[order(-results_df$AUC, -results_df$F1_Score), ][1, ]

cat("Best Model:", best_overall$Model, "\n")
cat("Dataset:", best_overall$Dataset, "\n")
cat(sprintf("AUC: %.4f\n", best_overall$AUC))
cat(sprintf("Accuracy: %.4f\n", best_overall$Accuracy))
cat(sprintf("F1-Score: %.4f\n", best_overall$F1_Score))
cat(sprintf("Sensitivity: %.4f\n", best_overall$Sensitivity))
cat(sprintf("Specificity: %.4f\n", best_overall$Specificity))

cat("\n", rep("=", 80), "\n", sep = "")
cat("ANALYSIS COMPLETE - All results saved\n")
cat(rep("=", 80), "\n", sep = "")







library(ggplot2)
library(dplyr)
library(readxl)
results_clean <- read_excel("D:/DiskD/Master_program/Thesis2025/codes/performance-summary.xlsx")
# Prepare data
results_clean <- results_clean %>%
  mutate(
    F1_Score = as.numeric(F1_Score),
    AUC = as.numeric(AUC),
    Accuracy = as.numeric(Accuracy)
  )
plot_data <- results_clean %>%
  mutate(
    Augmentation = case_when(
      grepl("Initial", Dataset) ~ "Original",
      grepl("KDE", Dataset) ~ "KDE",
      grepl("Copula", Dataset) ~ "Copula"
    ),
    Level = case_when(
      grepl("100", Dataset) ~ "100%",
      grepl("200", Dataset) ~ "200%",
      TRUE ~ "0%"
    )
  )

# Create plot
a <- ggplot(plot_data, aes(x = Level, y = Sensitivity , fill = Augmentation)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.7) +
  facet_wrap(~ Model_Type) +
  labs(
     x = "Augmentation Level",
    y = "Sensitivity ",
    fill = "Method"
  ) +
  scale_fill_manual(values = c("Original" = "#999999", 
                               "KDE" = "#E69F00", 
                               "Copula" = "#56B4E9")) +
  theme_bw() 




if (plot_data$Augmentation == "Copula" ) {mean(plot_data$Sensitivity) }


b <- ggplot(plot_data, aes(x = Level, y = AUC , fill = Augmentation)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.7) +
  facet_wrap(~ Model_Type) +
  labs(
    x = "Augmentation Level",
    y = "AUC",
    fill = "Method"
  ) +
  scale_fill_manual(values = c("Original" = "#999999", 
                               "KDE" = "#E69F00", 
                               "Copula" = "#56B4E9")) +
  theme_bw() 


p <- grid.arrange(a,b)

library(gridExtra)





# Prepare data - match models across datasets
baseline <- results_clean %>% 
  filter(Dataset == "Initial") %>%
  select(Model, F1_Score_Initial = AUC)

augmented_kde <- results_clean1 %>%
  filter(grepl("KDE", Dataset)) %>%
  group_by(Model) %>%
  summarise(F1_Score_KDE = mean(AUC, na.rm = TRUE))

augmented_copula <- results_clean1 %>%
  filter(grepl("Copula", Dataset)) %>%
  group_by(Model) %>%
  summarise(F1_Score_Copula = mean(AUC, na.rm = TRUE))

# Merge
comparison <- baseline %>%
  left_join(augmented_kde, by = "Model") %>%
  left_join(augmented_copula, by = "Model") %>%
  filter(!is.na(F1_Score_Initial) & 
           !is.na(F1_Score_KDE) & 
           !is.na(F1_Score_Copula))

mean(comparison$F1_Score_Initial)
mean(comparison$F1_Score_Copula)

# Test KDE vs Initial
wilcox_kde <- wilcox.test(comparison$F1_Score_KDE, 
                          comparison$F1_Score_Initial,
                          paired = TRUE,
                          alternative = "greater")

# Test Copula vs Initial  
wilcox_copula <- wilcox.test(comparison$F1_Score_Copula,
                             comparison$F1_Score_Initial,
                             paired = TRUE,
                             alternative = "greater", na.rm = T)

# Test KDE vs Copula
wilcox_methods <- wilcox.test(comparison$F1_Score_KDE,
                              comparison$F1_Score_Copula,
                              paired = TRUE)



res <- tibble(Comparaison= c("KDE vs Initial", "Copula vs Initial"), `P-value`= 
                c(wilcox_kde$p.value,wilcox_copula$p.value ), Conclusion = c(
                  ifelse(wilcox_kde$p.value < 0.05, "Significant", "Not significant"),
                  ifelse(wilcox_copula$p.value < 0.05, "Significant", "Not significant")
                ))




library(usethis)

# 1. Check if git is initialized
use_git()

# 2. Add a README
use_readme_md()

# 3. Add a .gitignore for R
use_git_ignore(c("*.Rproj.user", "*.Rhistory", "*.RData", "*.Ruserdata"))

# 4. Create and push to GitHub
use_github(
  organisation = NULL,  # Leave NULL for personal account
  private = TRUE,      # Set TRUE for private repo
  protocol = "https"
)
usethis::use_git_remote("origin", url = NULL, overwrite = TRUE)
system("git remote add origin https://github.com/JoaoBabadoudou/thesis.git")



# Push existing commits
system("git push -u origin main")

# If you get an error about divergent branches:
system("git pull origin main --rebase")
system("git push -u origin main")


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

# Install gitcreds if not already installed
install.packages("gitcreds")

# Set your credentials
gitcreds::gitcreds_set()

