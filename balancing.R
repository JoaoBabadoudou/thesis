# Charger les bibliothèques nécessaires
library(caret)
library(randomForest)
library(xgboost)
library(pROC)
library(ggplot2)

# Préparer la variable cible (convertir en facteur)
train_data$MCOMPLICATIONS <- as.factor(train_data$MCOMPLICATIONS)
test_data$MCOMPLICATIONS <- as.factor(test_data$MCOMPLICATIONS)

# Définir le contrôle de l'entraînement
train_control <- trainControl(
  method = "cv",                    # Validation croisée
  number = 10,                       # 10 folds
  classProbs = TRUE,                 # Probabilités de classe
  summaryFunction = twoClassSummary, # Pour obtenir ROC, Sens, Spec
  savePredictions = "final"
)

# ==================== RANDOM FOREST ====================
cat("Entraînement du modèle Random Forest...\n")
set.seed(123)
rf_model <- train(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "rf",
  trControl = train_control,
  metric = "ROC",
  tuneLength = 5,
  ntree = 500
)

# Prédictions sur les données de test
rf_pred_prob <- predict(rf_model, test_data, type = "prob")
rf_pred_class <- predict(rf_model, test_data)

# Calculer l'AUC pour Random Forest
rf_roc <- roc(test_data$MCOMPLICATIONS, rf_pred_prob[, "YES"])
rf_auc <- auc(rf_roc)

cat("\n=== Random Forest ===\n")
cat("AUC:", round(rf_auc, 4), "\n")
print(confusionMatrix(rf_pred_class, test_data$MCOMPLICATIONS))

# ==================== XGBOOST ====================
cat("\nEntraînement du modèle XGBoost...\n")
set.seed(123)
xgb_model <- train(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "xgbTree",
  trControl = train_control,
  metric = "ROC",
  tuneLength = 3,
  verbosity = 0
)

# Prédictions sur les données de test
xgb_pred_prob <- predict(xgb_model, test_data, type = "prob")
xgb_pred_class <- predict(xgb_model, test_data)

# Calculer l'AUC pour XGBoost
xgb_roc <- roc(test_data$MCOMPLICATIONS, xgb_pred_prob[, "YES"])
xgb_auc <- auc(xgb_roc)

cat("\n=== XGBoost ===\n")
cat("AUC:", round(xgb_auc, 4), "\n")
print(confusionMatrix(xgb_pred_class, test_data$MCOMPLICATIONS))

# ==================== COURBES ROC AVEC GGPLOT ====================

# Créer un dataframe pour Random Forest
rf_roc_df <- data.frame(
  Specificity = rev(rf_roc$specificities),
  Sensitivity = rev(rf_roc$sensitivities),
  Model = "Random Forest"
)

# Créer un dataframe pour XGBoost
xgb_roc_df <- data.frame(
  Specificity = rev(xgb_roc$specificities),
  Sensitivity = rev(xgb_roc$sensitivities),
  Model = "XGBoost"
)

# Combiner les deux dataframes
roc_combined <- rbind(rf_roc_df, xgb_roc_df)

# Créer le graphique
roc_plot <- ggplot(roc_combined, aes(x = 1 - Specificity, y = Sensitivity, color = Model)) +
  geom_line(size = 1.2) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray50") +
  annotate("text", x = 0.7, y = 0.3, 
           label = paste0("RF AUC = ", round(rf_auc, 3)), 
           color = "#F8766D", size = 4) +
  annotate("text", x = 0.7, y = 0.2, 
           label = paste0("XGB AUC = ", round(xgb_auc, 3)), 
           color = "#00BFC4", size = 4) +
  labs(
    title = "Courbes ROC - Comparaison des Modèles",
    subtitle = "Prédiction de MCOMPLICATIONS",
    x = "1 - Spécificité (Taux de Faux Positifs)",
    y = "Sensibilité (Taux de Vrais Positifs)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = c(0.8, 0.2),
    legend.background = element_rect(fill = "white", color = "gray80")
  ) +
  scale_color_manual(values = c("Random Forest" = "#F8766D", "XGBoost" = "#00BFC4"))

# Afficher le graphique
print(roc_plot)

# Sauvegarder le graphique (optionnel)
# ggsave("courbes_roc.png", roc_plot, width = 10, height = 7, dpi = 300)

# ==================== RÉSUMÉ FINAL ====================
cat("\n=== RÉSUMÉ DES PERFORMANCES ===\n")
cat("Random Forest AUC:", round(rf_auc, 4), "\n")
cat("XGBoost AUC:      ", round(xgb_auc, 4), "\n")
cat("\nMeilleur modèle:  ", ifelse(rf_auc > xgb_auc, "Random Forest", "XGBoost"), "\n")





# Charger les bibliothèques nécessaires
library(caret)
library(ROSE)
library(smotefamily)  # Pour SMOTE
library(dplyr)

# ==================== VÉRIFIER LE DÉSÉQUILIBRE INITIAL ====================
cat("=== Distribution AVANT rééquilibrage ===\n")
print(table(train_data$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_data$MCOMPLICATIONS)))

# ==================== MÉTHODE 1: SMOTE (Recommandé) ====================
# SMOTE crée des exemples synthétiques de la classe minoritaire

cat("\n\n=== Méthode 1: SMOTE ===\n")

# Préparer les données pour SMOTE
train_smote <- train_data
train_smote$MCOMPLICATIONS <- as.factor(train_smote$MCOMPLICATIONS)

# Identifier les colonnes non-numériques (sauf la variable cible)
non_numeric_cols <- sapply(train_smote, function(x) !is.numeric(x))
non_numeric_cols["MCOMPLICATIONS"] <- FALSE  # Exclure la variable cible

cat("Variables catégorielles détectées:\n")
print(names(train_smote)[non_numeric_cols])

# Convertir les variables catégorielles en numériques
train_smote_numeric <- train_smote
for (col in names(train_smote)[non_numeric_cols]) {
  if (is.factor(train_smote[[col]]) || is.character(train_smote[[col]])) {
    train_smote_numeric[[col]] <- as.numeric(as.factor(train_smote[[col]]))
  }
}

# Séparer les features et la cible
X_train <- train_smote_numeric[, -which(names(train_smote_numeric) == "MCOMPLICATIONS")]
y_train <- train_smote_numeric$MCOMPLICATIONS

# Vérifier que tout est numérique
if (!all(sapply(X_train, is.numeric))) {
  stop("Erreur: Toutes les variables doivent être numériques pour SMOTE")
}

# Appliquer SMOTE
# K = nombre de voisins, dup_size = multiplicateur pour la classe minoritaire
set.seed(123)
smote_result <- SMOTE(
  X_train,
  y_train,
  K = 5,
  dup_size = 0  # 0 = équilibrage automatique
)

# Créer le nouveau dataset
train_smote_balanced <- smote_result$data
names(train_smote_balanced)[names(train_smote_balanced) == "class"] <- "MCOMPLICATIONS"

# Reconvertir les variables catégorielles si nécessaire
# (Garder les valeurs numériques pour la modélisation)

cat("Distribution APRÈS SMOTE:\n")
print(table(train_smote_balanced$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_smote_balanced$MCOMPLICATIONS)))
# ==================== MÉTHODE 2: ROSE (Over-sampling et Under-sampling) ====================
cat("\n\n=== Méthode 2: ROSE ===\n")

set.seed(123)
train_rose <- ROSE(
  MCOMPLICATIONS ~ .,
  data = train_data,
  seed = 123
)$data

cat("Distribution APRÈS ROSE:\n")
print(table(train_rose$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_rose$MCOMPLICATIONS)))

# ==================== MÉTHODE 3: Over-sampling Simple ====================
cat("\n\n=== Méthode 3: Over-sampling ===\n")

set.seed(123)
train_over <- ovun.sample(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "over",
  seed = 123
)$data

cat("Distribution APRÈS Over-sampling:\n")
print(table(train_over$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_over$MCOMPLICATIONS)))

# ==================== MÉTHODE 4: Under-sampling Simple ====================
cat("\n\n=== Méthode 4: Under-sampling ===\n")

set.seed(123)
train_under <- ovun.sample(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "under",
  seed = 123
)$data

cat("Distribution APRÈS Under-sampling:\n")
print(table(train_under$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_under$MCOMPLICATIONS)))

# ==================== MÉTHODE 5: Combinaison (Both) ====================
cat("\n\n=== Méthode 5: Combinaison (Both) ===\n")

set.seed(123)
train_both <- ovun.sample(
  MCOMPLICATIONS ~ .,
  data = train_data,
  method = "both",
  p = 0.5,  # Proportion souhaitée pour la classe positive
  seed = 123
)$data

cat("Distribution APRÈS Both:\n")
print(table(train_both$MCOMPLICATIONS))
cat("\nProportions:\n")
print(prop.table(table(train_both$MCOMPLICATIONS)))

# ==================== RECOMMANDATION ====================
cat("\n\n=== RECOMMANDATIONS ===\n")
cat("1. SMOTE (train_smote_balanced): Meilleur pour créer des exemples synthétiques\n")
cat("2. ROSE (train_rose): Bon équilibre entre over/under sampling\n")
cat("3. Both (train_both): Combine over et under-sampling\n")
cat("\nPour votre modèle, utilisez l'un de ces datasets:\n")
cat("- train_smote_balanced (RECOMMANDÉ)\n")
cat("- train_rose\n")
cat("- train_both\n")

# ==================== VISUALISATION ====================
library(ggplot2)

# Créer un dataframe pour la visualisation
balance_summary <- data.frame(
  Method = c("Original", "ROSE"),
  NO = c(
    sum(train_data$MCOMPLICATIONS == "NO"),
    sum(train_rose$MCOMPLICATIONS == "NO")
  ),
  YES = c(
    sum(train_data$MCOMPLICATIONS == "YES"),
    sum(train_rose$MCOMPLICATIONS == "YES")
  )
)

# Convertir en format long pour ggplot
balance_long <- tidyr::pivot_longer(
  balance_summary,
  cols = c(NO, YES),
  names_to = "Class",
  values_to = "Count"
)

# Créer le graphique
balance_plot <- ggplot(balance_long, aes(x = Method, y = Count, fill = Class)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = Count), position = position_dodge(width = 0.9), vjust = -0.5) +
  labs(
    title = "Comparaison des Méthodes de Rééquilibrage",
    subtitle = "Distribution des classes MCOMPLICATIONS",
    x = "Méthode",
    y = "Nombre d'observations"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_fill_manual(values = c("NO" = "#F8766D", "YES" = "#00BFC4"))

print(balance_plot)

# Sauvegarder le graphique (optionnel)
# ggsave("comparaison_balancing.png", balance_plot, width = 10, height = 7, dpi = 300)













