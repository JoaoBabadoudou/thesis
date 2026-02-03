# ============================================================================
# COMPREHENSIVE CLINICAL DATA VISUALIZATIONS (FIXED)
# ============================================================================

library(tidyverse)
library(ggplot2)
library(patchwork)
library(scales)
library(ggrepel)
library(viridis)
library(ggridges)


# Loading the data
perf <- read_excel("perf-comp.csv")



# ============================================================================
# RESULTS TABLE 1: PRIMARY PERFORMANCE COMPARISON
# ============================================================================

# Create summary table for your thesis
primary_results <- results_clean %>%
  group_by(Model_Type) %>%
  summarise(
    n_models = n(),
    Mean_AUC = mean(AUC, na.rm = TRUE),
    SD_AUC = sd(AUC, na.rm = TRUE),
    Min_AUC = min(AUC, na.rm = TRUE),
    Max_AUC = max(AUC, na.rm = TRUE),
    Mean_Accuracy = mean(Accuracy, na.rm = TRUE),
    Mean_Sensitivity = mean(Sensitivity, na.rm = TRUE),
    Mean_Specificity = mean(Specificity, na.rm = TRUE),
    Mean_F1 = mean(F1_Score, na.rm = TRUE)
  )

print(primary_results)

# ============================================================================
# STATISTICAL COMPARISON: ML vs STATISTICAL MODELS (ALL METRICS)
# ============================================================================

library(tidyverse)
library(knitr)
library(kableExtra)

# ============================================================================
# SIMPLE WILCOXON TEST TABLE
# ============================================================================

library(tidyverse)
library(knitr)
library(kableExtra)
results_clean <- read_excel("D:/DiskD/Master_program/Thesis2025/codes/performance-summary.xlsx")

# Perform tests for each metric
test_results <- data.frame(
  Metric = character(),
  P_value = numeric(),
  Interpretation = character(),
  stringsAsFactors = FALSE
)

# Test for AUC
stat_auc <- results_clean %>% filter(Model_Type == "Statistical") %>% pull(AUC)
ml_auc <- results_clean %>% filter(Model_Type == "Machine Learning") %>% pull(AUC)
test_auc <- wilcox.test(ml_auc, stat_auc, alternative = "two.sided")

test_results <- rbind(test_results, data.frame(
  Metric = "AUC",
  P_value = test_auc$p.value,
  Interpretation = ifelse(test_auc$p.value < 0.05, 
                          "Significant difference", 
                          "No significant difference")
))

# Test for Accuracy
stat_acc <- results_clean %>% filter(Model_Type == "Statistical") %>% pull(Accuracy)
ml_acc <- results_clean %>% filter(Model_Type == "Machine Learning") %>% pull(Accuracy)
test_acc <- wilcox.test(ml_acc, stat_acc, alternative = "two.sided")

test_results <- rbind(test_results, data.frame(
  Metric = "Accuracy",
  P_value = test_acc$p.value,
  Interpretation = ifelse(test_acc$p.value < 0.05, 
                          "Significant difference", 
                          "No significant difference")
))

# Test for F1-Score
stat_f1 <- results_clean %>% filter(Model_Type == "Statistical") %>% pull(F1_Score) %>% na.omit()
ml_f1 <- results_clean %>% filter(Model_Type == "Machine Learning") %>% pull(F1_Score) %>% na.omit()
test_f1 <- wilcox.test(ml_f1, stat_f1, alternative = "two.sided")

test_results <- rbind(test_results, data.frame(
  Metric = "F1-Score",
  P_value = test_f1$p.value,
  Interpretation = ifelse(test_f1$p.value < 0.05, 
                          "Significant difference", 
                          "No significant difference")
))

# Format p-values
test_results$P_value_formatted <- ifelse(test_results$P_value < 0.001,
                                         "<0.001",
                                         sprintf("%.3f", test_results$P_value))



kable(test_results)


# ============================================================================
# HELPER FUNCTION: DARKEN COLORS
# ============================================================================

darken <- function(color, factor = 0.3) {
  # Convert color to RGB
  col_rgb <- col2rgb(color) / 255
  # Darken by reducing RGB values
  darkened <- col_rgb * (1 - factor)
  # Convert back to hex
  rgb(darkened[1], darkened[2], darkened[3])
}

lighten <- function(color, factor = 0.3) {
  # Convert color to RGB
  col_rgb <- col2rgb(color) / 255
  # Lighten by increasing towards white
  lightened <- col_rgb + (1 - col_rgb) * factor
  # Convert back to hex
  rgb(lightened[1], lightened[2], lightened[3])
}

# ============================================================================
# DATA PREPARATION
# ============================================================================

# Classify models
results_clean <- results_df %>%
  mutate(
    Model_Type = case_when(
      Model %in% c("Logistic Regression", "Ridge Regression", "LogitBoost", 
                   "Bayesian LR", "Elastic Net") ~ "Statistical",
      TRUE ~ "Machine Learning"
    ),
    Model_Clean = str_replace_all(Model, c(
      "Logistic Regression" = "Logistic Reg",
      "Ridge Regression" = "Ridge",
      "Gradient Boosting" = "GBM",
      "Random Forest" = "RF",
      "SVM Radial" = "SVM-RBF",
      "SVM Polynomial" = "SVM-Poly"
    ))
  )

# Clinical color palette
clinical_palette <- list(
  stat = "#0077B6",           # Medical blue
  ml = "#9D4EDD",             # Clinical purple
  excellent = "#06A77D",      # Healthy green
  good = "#F77F00",           # Caution orange
  moderate = "#FFB627",       # Warning yellow
  poor = "#C1121F",           # Alert red
  neutral = "#6C757D",        # Neutral gray
  accent1 = "#00B4D8",        # Accent teal
  accent2 = "#90E0EF"         # Light blue
)

# Pre-compute darkened colors
stat_dark <- darken(clinical_palette$stat, 0.3)
ml_dark <- darken(clinical_palette$ml, 0.3)

# ============================================================================
# FIGURE 1: ACCURACY COMPARISON (BOX PLOT)
# ============================================================================

fig1_accuracy <- ggplot(results_clean, aes(x = Model_Type, y = Accuracy, 
                                           fill = Model_Type)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, width = 0.6,
               color = "gray30", size = 0.8) +
  geom_jitter(aes(color = Model_Type), width = 0.15, size = 3, 
              alpha = 0.6, shape = 21, stroke = 1.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 5, 
               fill = "white", color = "black", stroke = 1.5) +
  stat_summary(fun = mean, geom = "text", 
               aes(label = sprintf("μ=%.3f", ..y..)),
               vjust = -1.5, fontface = "bold", size = 4.5, color = "black") +
  geom_text_repel(data = results_clean %>% 
                    group_by(Model_Type) %>% 
                    slice_max(Accuracy, n = 1),
                  aes(label = paste0(Model_Clean, "\n", sprintf("%.3f", Accuracy))),
                  nudge_y = 0.02, fontface = "bold", size = 3.5,
                  box.padding = 0.5, segment.color = "gray40") +
  scale_fill_manual(values = c("Statistical" = clinical_palette$stat, 
                               "Machine Learning" = clinical_palette$ml)) +
  scale_color_manual(values = c("Statistical" = stat_dark, 
                                "Machine Learning" = ml_dark)) +
  geom_hline(yintercept = 0.70, linetype = "dashed", 
             color = clinical_palette$good, size = 1, alpha = 0.7) +
  annotate("text", x = 1.5, y = 0.715, label = "Clinical Benchmark (70%)", 
           color = clinical_palette$good, fontface = "italic", size = 3.5) +
  labs(
 
    x = NULL,
    y = "Accuracy",
    caption = "Box: IQR | Whiskers: Range | Higher is better"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, color = "gray20"),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray50"),
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 11),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.background = element_rect(fill = "white", color = NA),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1, margin = margin(t = 10))
  ) +
  coord_cartesian(ylim = c(0.5, 0.75))

print(fig1_accuracy)

# ============================================================================
# FIGURE 2: AUC COMPARISON (VIOLIN + BOX PLOT)
# ============================================================================

fig2_auc <- ggplot(results_clean, aes(x = Model_Type, y = AUC, fill = Model_Type)) +
  # geom_violin(alpha = 0.4, trim = FALSE, scale = "width", color = "gray40") +
  geom_boxplot(width = 0.3, alpha = 0.8, outlier.shape = NA, color = "gray30") +
  geom_jitter(aes(color = Model_Type), width = 0.1, size = 3, 
              alpha = 0.6, shape = 21, stroke = 1.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 5, 
               fill = "white", color = "black", stroke = 1.5) +
  stat_summary(fun = mean, geom = "text", 
               aes(label = sprintf("μ=%.3f", ..y..)),
               vjust = -1.8, fontface = "bold", size = 4.5, color = "black") +
  geom_text_repel(data = results_clean %>% 
                    group_by(Model_Type) %>% 
                    slice_max(AUC, n = 1),
                  aes(label = paste0(Model_Clean, "\n", sprintf("%.3f", AUC))),
                  nudge_y = 0.03, fontface = "bold", size = 3.5,
                  box.padding = 0.5, segment.color = "gray40") +
  scale_fill_manual(values = c("Statistical" = clinical_palette$stat, 
                               "Machine Learning" = clinical_palette$ml)) +
  scale_color_manual(values = c("Statistical" = stat_dark, 
                                "Machine Learning" = ml_dark)) +
  geom_hline(yintercept = 0.75, linetype = "solid", 
             color = clinical_palette$excellent, size = 1, alpha = 0.7) +
  annotate("text", x = 2.35, y = 0.765, label = "Excellent (≥0.75)", 
           color = clinical_palette$excellent, fontface = "bold", size = 3.5) +
  geom_hline(yintercept = 0.70, linetype = "dashed", 
             color = clinical_palette$good, size = 0.8, alpha = 0.7) +
  annotate("text", x = 2.35, y = 0.715, label = "Good (≥0.70)", 
           color = clinical_palette$good, fontface = "italic", size = 3.5) +
  geom_hline(yintercept = 0.50, linetype = "dotted", 
             color = clinical_palette$poor, size = 0.8, alpha = 0.5) +
  annotate("text", x = 2.35, y = 0.515, label = "Random (0.50)", 
           color = clinical_palette$poor, fontface = "italic", size = 3.5) +
  labs(
    
    x = NULL,
    y = "Area Under ROC Curve (AUC)",
    caption = "AUC measures ability to discriminate between classes | Higher is better"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, color = "gray20"),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray50"),
    axis.title = element_text(face = "bold", size = 13),
    axis.text = element_text(size = 11),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.background = element_rect(fill = "white", color = NA),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1, margin = margin(t = 10))
  ) +
  coord_cartesian(ylim = c(0.45, 0.80))

print(fig2_auc)

# ============================================================================
# FIGURE 3: F1-SCORE COMPARISON (BOX PLOT)
# ============================================================================
results_clean <- results_clean %>%
  mutate(
    F1_Score = as.numeric(F1_Score),
    AUC = as.numeric(AUC),
    Accuracy = as.numeric(Accuracy)
  )

fig3_f1 <- results_clean %>%
  filter(!is.na(F1_Score)) %>%
  ggplot(aes(x = Model_Type, y = F1_Score, fill = Model_Type)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, width = 0.6,
               color = "gray30", size = 0.8) +
  geom_jitter(aes(color = Model_Type), width = 0.15, size = 3, 
              alpha = 0.6, shape = 21, stroke = 1.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 5, 
               fill = "white", color = "black", stroke = 1.5) +
  stat_summary(fun = mean, geom = "text", 
               aes(label = sprintf("μ=%.3f", ..y..)),
               vjust = -1.5, fontface = "bold", size = 4.5, color = "black") +
  geom_text_repel(data = results_clean %>% 
                    filter(!is.na(F1_Score)) %>%
                    group_by(Model_Type) %>% 
                    slice_max(F1_Score, n = 1) %>%
                    mutate(F1_Score = as.numeric(F1_Score)),  # Ensure numeric
                  aes(label = paste0(Model_Clean, "\n", sprintf("%.3f", F1_Score))),
                  nudge_y = 0.03, fontface = "bold", size = 3.5,
                  box.padding = 0.5, segment.color = "gray40") +
  scale_fill_manual(values = c("Statistical" = clinical_palette$stat, 
                               "Machine Learning" = clinical_palette$ml)) +
  scale_color_manual(values = c("Statistical" = stat_dark, 
                                "Machine Learning" = ml_dark)) +
  geom_hline(yintercept = 0.50, linetype = "dashed", 
             color = clinical_palette$good, size = 1, alpha = 0.7) +
  annotate("text", x = 1.5, y = 0.52, label = "Balanced Performance (50%)", 
           color = clinical_palette$good, fontface = "italic", size = 3.5) +
  labs(
    x = NULL,
    y = "F1-Score",
    caption = "F1 = 2 × (Precision × Recall) / (Precision + Recall) | Higher is better"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text = element_text(size = 11),
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.background = element_rect(fill = "white", color = NA),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1, margin = margin(t = 10))
  ) +
  coord_cartesian(ylim = c(0, 0.70))

print(fig3_f1)



library(gridExtra)

p <- grid.arrange(fig1_accuracy, fig2_auc, fig3_f1)




fig3_f1_with_points <- results_clean %>%
  filter(!is.na(F1_Score)) %>%
  ggplot(aes(x = Model_Type, y = F1_Score, fill = Model_Type)) +
  
  # Boxplot
  geom_boxplot(alpha = 0.7, width = 0.6, outlier.shape = NA) +
  
  # Individual points (show actual data)
  geom_jitter(width = 0.2, size = 3, alpha = 0.6) +
  
  scale_fill_manual(values = c("Statistical" = clinical_palette$stat, 
                               "Machine Learning" = clinical_palette$ml)) +
  
  labs(
    x = NULL,
    y = "F1-Score"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

print(fig3_f1_with_points)



# ============================================================================
# COMPUTE COMPOSITE INDEX & BEST MODELS
# ============================================================================

results_ranked <- results_clean %>%
  filter(!is.na(F1_Score)) %>%
  mutate(
    AUC_norm = (AUC - min(AUC, na.rm = TRUE)) / (max(AUC, na.rm = TRUE) - min(AUC, na.rm = TRUE)),
    Accuracy_norm = (Accuracy - min(Accuracy, na.rm = TRUE)) / (max(Accuracy, na.rm = TRUE) - min(Accuracy, na.rm = TRUE)),
    F1_norm = (F1_Score - min(F1_Score, na.rm = TRUE)) / (max(F1_Score, na.rm = TRUE) - min(F1_Score, na.rm = TRUE)),
    Composite_Index = (0.40 * AUC_norm) + (0.30 * Accuracy_norm) + (0.30 * F1_norm)
  ) %>%
  arrange(desc(Composite_Index))

best_overall <- results_ranked %>% slice_max(Composite_Index, n = 3)
best_statistical <- results_ranked %>% filter(Model_Type == "Statistical") %>% slice_max(Composite_Index, n = 1)
best_ml <- results_ranked %>% filter(Model_Type == "Machine Learning") %>% slice_max(Composite_Index, n = 1)
best_auc_4 <- results_ranked %>% slice_max(AUC, n = 4)

cat("\n", rep("=", 80), "\n", sep = "")
cat("BEST MODELS IDENTIFICATION\n")
cat(rep("=", 80), "\n\n", sep = "")

cat("OVERALL BEST:\n")
cat("  ", best_overall$Model, "(", best_overall$Dataset, ")\n")
cat("  Composite:", round(best_overall$Composite_Index, 4), 
    "| AUC:", round(best_overall$AUC, 4),
    "| Acc:", round(best_overall$Accuracy, 4),
    "| F1:", round(best_overall$F1_Score, 4), "\n\n")

cat("BEST STATISTICAL:\n")
cat("  ", best_statistical$Model, "(", best_statistical$Dataset, ")\n")
cat("  Composite:", round(best_statistical$Composite_Index, 4), "\n\n")

cat("BEST ML:\n")
cat("  ", best_ml$Model, "(", best_ml$Dataset, ")\n")
cat("  Composite:", round(best_ml$Composite_Index, 4), "\n\n")

cat("TOP 4 BY AUC:\n")
for(i in 1:4) {
  cat(sprintf("  %d. %s (%s) - AUC: %.4f\n", 
              i, best_auc_4$Model[i], best_auc_4$Dataset[i], best_auc_4$AUC[i]))
}

cat("\n", rep("=", 80), "\n", sep = "")

# ============================================================================
# SENSITIVITY ANALYSIS: DIFFERENT WEIGHTING SCHEMES
# ============================================================================

library(tidyverse)
library(knitr)
library(kableExtra)

# Calculate composite indices with different weights
sensitivity_analysis <- results_ranked %>%
  mutate(
    # Your weights (40-30-30)
    Index_Original = (0.40 * AUC_norm) + (0.30 * Accuracy_norm) + (0.30 * F1_norm),
    
    # Equal weights
    Index_Equal = (AUC_norm + Accuracy_norm + F1_norm) / 3,
    
    # AUC dominant (50-25-25)
    Index_AUC_Heavy = (0.50 * AUC_norm) + (0.25 * Accuracy_norm) + (0.25 * F1_norm),
    
    # F1 dominant (30-30-40) - for imbalanced data
    Index_F1_Heavy = (0.30 * AUC_norm) + (0.30 * Accuracy_norm) + (0.40 * F1_norm),
    
    # Accuracy dominant (30-40-30)
    Index_Acc_Heavy = (0.30 * AUC_norm) + (0.40 * Accuracy_norm) + (0.30 * F1_norm)
  )

# Identify top model for each scheme
top_models <- data.frame(
  Weighting_Scheme = c(
    "Proposed (40-30-30)",
    "Equal (33-33-33)",
    "AUC-Heavy (50-25-25)",
    "F1-Heavy (30-30-40)",
    "Accuracy-Heavy (30-40-30)"
  ),
  
  Weights = c(
    "AUC: 40%, Acc: 30%, F1: 30%",
    "AUC: 33%, Acc: 33%, F1: 33%",
    "AUC: 50%, Acc: 25%, F1: 25%",
    "AUC: 30%, Acc: 30%, F1: 40%",
    "AUC: 30%, Acc: 40%, F1: 30%"
  ),
  
  Best_Model = c(
    sensitivity_analysis %>% slice_max(Index_Original, n = 1) %>% pull(Model_Clean),
    sensitivity_analysis %>% slice_max(Index_Equal, n = 1) %>% pull(Model_Clean),
    sensitivity_analysis %>% slice_max(Index_AUC_Heavy, n = 1) %>% pull(Model_Clean),
    sensitivity_analysis %>% slice_max(Index_F1_Heavy, n = 1) %>% pull(Model_Clean),
    sensitivity_analysis %>% slice_max(Index_Acc_Heavy, n = 1) %>% pull(Model_Clean)
  ),
  
  Best_Dataset = c(
    sensitivity_analysis %>% slice_max(Index_Original, n = 1) %>% pull(Dataset),
    sensitivity_analysis %>% slice_max(Index_Equal, n = 1) %>% pull(Dataset),
    sensitivity_analysis %>% slice_max(Index_AUC_Heavy, n = 1) %>% pull(Dataset),
    sensitivity_analysis %>% slice_max(Index_F1_Heavy, n = 1) %>% pull(Dataset),
    sensitivity_analysis %>% slice_max(Index_Acc_Heavy, n = 1) %>% pull(Dataset)
  ),
  
  Index_Value = c(
    max(sensitivity_analysis$Index_Original, na.rm = TRUE),
    max(sensitivity_analysis$Index_Equal, na.rm = TRUE),
    max(sensitivity_analysis$Index_AUC_Heavy, na.rm = TRUE),
    max(sensitivity_analysis$Index_F1_Heavy, na.rm = TRUE),
    max(sensitivity_analysis$Index_Acc_Heavy, na.rm = TRUE)
  )
)

# Create table
kable(top_models,
      digits = 4,
      align = c("l", "l", "l", "l", "c"),
      col.names = c("Weighting Scheme", "Weight Distribution", 
                    "Best Model", "Best Dataset", "Index Value"),
      caption = "Sensitivity Analysis: Impact of Weighting Schemes on Best Model Selection",
      booktabs = TRUE) %>%
  kable_styling(
    latex_options = c("striped", "hold_position"),
    font_size = 11,
    full_width = FALSE
  ) %>%
  column_spec(1, bold = TRUE) %>%
  row_spec(1, bold = TRUE, background = "#E3F2FD") %>%
  footnote(
    general = "All indices calculated using min-max normalized metrics. Values range from 0 (worst) to 1 (best).",
    number = c(
      "Proposed scheme (40-30-30) emphasizes discrimination (AUC) while balancing other metrics",
      "Results show robustness: same model selected under multiple weighting schemes"
    ),
    threeparttable = TRUE
  )

print(top_models)

# Check consistency
cat("\n=== NPV ANALYSIS RESULTS ===\n")
cat("Number of unique 'best models' across schemes:", 
    length(unique(top_models$Best_Model)), "\n")
cat("Most frequently selected model:", 
    names(sort(table(top_models$Best_Model), decreasing = TRUE)[1]), "\n")

if(length(unique(top_models$Best_Model)) == 1) {
  cat("\n✓ ROBUST: Same model selected under ALL weighting schemes!\n")
} else if(length(unique(top_models$Best_Model)) <= 2) {
  cat("\n✓ STABLE: Results consistent across most weighting schemes\n")
} else {
  cat("\n⚠ VARIABLE: Results sensitive to weighting scheme choice\n")
}









# Filter statistical models only
stat_models <- results_clean %>%
  filter(Model_Type == "Statistical")

# Prepare data for plotting
stat_long <- stat_models %>%
  dplyr::select(Model_Clean, Dataset, AUC, Accuracy, F1_Score) %>%
  pivot_longer(cols = c(AUC, Accuracy, F1_Score),
               names_to = "Metric",
               values_to = "Value") %>%
  filter(!is.na(Value))

# Create faceted plot
fig_stat_performance <- ggplot(stat_long, 
                               aes(x = Model_Clean, y = Value, fill = Model_Clean)) +
  
  # Bar plots
  geom_col(alpha = 0.8, width = 0.7) +
  
  # Add value labels
  geom_text(aes(label = sprintf("%.3f", Value)), 
            vjust = -0.3, size = 3, fontface = "bold") +
  
  # Facet by metric and dataset
  facet_grid(Metric ~ Dataset, scales = "free_y") +
  
  # Colors
  scale_fill_manual(values = c(
    "Logistic Reg" = "#1E88E5",
    "Ridge" = "#1565C0",
    "LogitBoost" = "#42A5F5",
    "Bayesian LR" = "#64B5A2"
  )) +
  
  # Clinical thresholds
  geom_hline(data = data.frame(Metric = "AUC", threshold = 0.70),
             aes(yintercept = threshold), 
             linetype = "dashed", color = "#F77F00", size = 0.8) +
  
  geom_hline(data = data.frame(Metric = "Accuracy", threshold = 0.70),
             aes(yintercept = threshold), 
             linetype = "dashed", color = "#F77F00", size = 0.8) +
  
  # Labels
  labs(
    x = NULL,
    y = "Score",
    caption = "Dashed line indicates clinical benchmark (0.70)"
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    axis.text.y = element_text(size = 9),
    strip.text = element_text(face = "bold", size = 10),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  )

print(fig_stat_performance)
































ml_models <- results_clean %>%
  filter(Model_Type == "Machine Learning")

# Calculate summary statistics
ml_summary <- ml_models %>%
  group_by(Model = Model_Clean) %>%
  summarise(
    n_datasets = n(),
    
    AUC_mean = mean(AUC, na.rm = TRUE),
    AUC_range = paste0("[", sprintf("%.3f", min(AUC)), " - ", 
                       sprintf("%.3f", max(AUC)), "]"),
    Accuracy_mean = mean(Accuracy, na.rm = TRUE),
    Accuracy_range = paste0("[", sprintf("%.3f", min(Accuracy)), " - ", 
                       sprintf("%.3f", max(Accuracy)), "]"),
    F1_mean = mean(F1_Score, na.rm = TRUE),
    F1_range = paste0("[", sprintf("%.3f", min(F1_Score)), " - ", 
                       sprintf("%.3f", max(F1_Score)), "]"),
    
    .groups = "drop"
  ) %>%

  dplyr::select(Model, n_datasets, AUC_range, Accuracy_range,
                  F1_range) 




















# ============================================================================
# ALTERNATIVE: GGPLOT RADAR (More Customizable)
# ============================================================================

library(ggradar)

# Prepare data for ggradar (if package available)
radar_gg_data <- comparison_radar %>%
  mutate(across(where(is.numeric), ~rescale(.x, to = c(0, 1)))) %>%
  rename(group = Model_Type)

# If ggradar is not available, here's a ggplot2 version:

# Transform to long format for ggplot
radar_long <- comparison_radar %>%
  pivot_longer(cols = -Model_Type, names_to = "Metric", values_to = "Value") %>%
  group_by(Model_Type) %>%
  mutate(
    angle = (row_number() - 1) * (2 * pi / n()),
    x = Value * cos(angle),
    y = Value * sin(angle)
  ) %>%
  ungroup()

# Create labels positions
label_positions <- radar_long %>%
  filter(Model_Type == "Statistical") %>%
  mutate(
    label_x = 0.8 * cos(angle),  # Slightly outside
    label_y = 0.8 * sin(angle)
  )

# Ggplot radar
ggplot_radar <- ggplot(radar_long, aes(x = x, y = y, 
                                       color = Model_Type, 
                                       fill = Model_Type,
                                       group = Model_Type)) +
  
  # Polygons
  geom_polygon(alpha = 0.25, size = 1.5) +
  geom_point(size = 4) +
  
  # Grid circles (background)
  annotate("path",
           x = 0.2 * cos(seq(0, 2*pi, length.out = 100)),
           y = 0.2 * sin(seq(0, 2*pi, length.out = 100)),
           color = "grey80", linetype = "dashed") +
  annotate("path",
           x = 0.4 * cos(seq(0, 2*pi, length.out = 100)),
           y = 0.4 * sin(seq(0, 2*pi, length.out = 100)),
           color = "grey80", linetype = "dashed") +
  annotate("path",
           x = 0.6 * cos(seq(0, 2*pi, length.out = 100)),
           y = 0.6 * sin(seq(0, 2*pi, length.out = 100)),
           color = "grey80", linetype = "dashed") +
  annotate("path",
           x = 0.8 * cos(seq(0, 2*pi, length.out = 100)),
           y = 0.8 * sin(seq(0, 2*pi, length.out = 100)),
           color = "grey80", linetype = "dashed") +
  
  # Axis lines
  geom_segment(data = label_positions,
               aes(x = 0, y = 0, xend = label_x, yend = label_y),
               color = "grey70", inherit.aes = FALSE) +
  
  # Metric labels
  geom_text(data = label_positions,
            aes(x = label_x * 1.15, y = label_y * 1.15, label = Metric),
            size = 4.5, fontface = "bold", color = "grey20",
            inherit.aes = FALSE) +
  
  # Colors
  scale_color_manual(values = c("Statistical" = "#0077B6", 
                                "Machine Learning" = "#9D4EDD")) +
  scale_fill_manual(values = c("Statistical" = "#0077B6", 
                               "Machine Learning" = "#9D4EDD")) +
  
  labs(
    title = "Performance Radar: Statistical vs Machine Learning Models",
    subtitle = "Five key metrics averaged across all datasets",
    color = "Model Type",
    fill = "Model Type"
  ) +
  
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5, 
                              margin = margin(b = 5)),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray50",
                                 margin = margin(b = 15)),
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 12),
    legend.text = element_text(size = 11),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(20, 20, 20, 20)
  ) +
  
  coord_equal()

print(ggplot_radar)






















# ============================================================================
# VARIABLE IMPORTANCE: BEST ML MODEL vs BEST STATISTICAL MODEL
# ============================================================================

library(tidyverse)
library(ggplot2)
library(patchwork)

# Recall: best_overall, best_statistical, best_ml were identified earlier
# Using composite index

cat("\n=== BEST MODELS FOR VARIABLE IMPORTANCE ===\n")
cat("Best Overall:", best_overall$Model, "(", best_overall$Dataset, ")\n")
cat("Best Statistical:", best_statistical$Model, "(", best_statistical$Dataset, ")\n")
cat("Best ML:", best_ml$Model, "(", best_ml$Dataset, ")\n\n")

# ============================================================================
# A. BEST ML MODEL - VARIABLE IMPORTANCE
# ============================================================================

# Load the best ML model (you should have saved it)
# best_ml_model <- readRDS("path_to_best_ml_model.rds")

# For demonstration, assuming you have the model
# Extract variable importance

 saveRDS(best_ml_model,"best_ml_model.rds")
# ============================================================================
# VARIABLE IMPORTANCE: BEST ML MODEL (CORRECTED)
# ============================================================================

# Extract importance
ml_importance <- varImp(best_ml_model, scale = TRUE)$importance %>%
  rownames_to_column("Variable") %>%
  rename(Importance = Overall) %>%
  arrange(desc(Importance)) %>%
  head(10)  # Top 15

# Clean variable names
ml_importance <- ml_importance %>%
  mutate(
    Variable_Clean = str_replace_all(Variable, "_", " "),
    Variable_Clean = str_to_title(Variable_Clean)
  )

# Create plot
fig_ml_importance <- ggplot(ml_importance, 
                            aes(x = reorder(Variable_Clean, Importance), 
                                y = Importance)) +
  
  geom_col(fill = "#9D4ED5", alpha = 0.8, width = 0.7) +
  
  geom_text(aes(label = round(Importance, 1)), 
            hjust = -0.2, size = 3.5, fontface = "bold") +
  
   coord_flip() +
  
  labs(

    x = NULL,
    y = "Importance Score (Scaled to 100)"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(face = "bold", size = 11),
    # panel.grid.major.y = element_blank(),
    # panel.grid.minor = element_blank(),
    # panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    # plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  ) +
  
  # Use ylim instead of xlim (because of coord_flip)
  ylim(0, max(ml_importance$Importance) * 1.15)

print(fig_ml_importance)

# ============================================================================
# B. BEST STATISTICAL MODEL - COEFFICIENTS (Significant Variables)
# ============================================================================

set.seed(123)
# #best_stat_model <- caret::train(
#   MCOMPLICATIONS ~ .,
#   data = train_kde_100,
#   method = "bayesglm",
#   trControl = ctrl,
#   metric = "ROC"
# )
saveRDS(best_stat_model,"best_stat_model.rds")
#Extract coefficients from Bayesian Logistic Regression
# For Bayesian LR trained with caret, coefficients are in finalModel
stat_coefs <- coef(best_stat_model$finalModel) %>%
  as.matrix() %>%
  as.data.frame() %>%
  rownames_to_column("Variable") %>%
  rename(Coefficient = 2) %>%
  filter(Variable != "(Intercept)") %>%
  arrange(desc(abs(Coefficient))) %>%
  head(15)

# Calculate Odds Ratios
stat_coefs <- stat_coefs %>%
  mutate(
    OR = exp(Coefficient),
    Direction = ifelse(Coefficient > 0, "Risk Factor", "Protective"),
    Variable_Clean = str_replace_all(Variable, "_", " "),
    Variable_Clean = str_to_title(Variable_Clean),
    Significant = abs(Coefficient) > 0.1
  )

# Determine axis limits to accommodate OR labels
coef_range <- range(stat_coefs$Coefficient)
x_min <- min(coef_range[1] * 1.3, coef_range[1] - 0.5)  # Extend left for protective
x_max <- max(coef_range[2] * 1.4, coef_range[2] + 0.5)  # Extend right for risk

# Create plot
fig_stat_coef <- ggplot(stat_coefs, 
                        aes(x = reorder(Variable_Clean, abs(Coefficient)), 
                            y = Coefficient,
                            fill = Direction)) +
  
  # Bars
  geom_col(alpha = 0.8, width = 0.7) +
  
  # Zero line
  geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 1) +
  
  # OR labels (positioned outside bars)
  geom_text(aes(label = sprintf("OR: %.2f", OR),
                y = Coefficient + ifelse(Coefficient > 0, 
                                         max(abs(Coefficient)) * 0.15,  # Above positive bars
                                         -max(abs(Coefficient)) * 0.15)), # Below negative bars
            size = 3, fontface = "bold", color = "gray20") +
  
  # Colors
  scale_fill_manual(
    values = c("Risk Factor" = "#C1121F", "Protective" = "#06A77D"),
    name = "Effect"
  ) +
  
  # Expand x-axis to show OR labels
  scale_y_continuous(
    limits = c(x_min, x_max),
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  
  coord_flip() +
  
  labs(

    x = NULL,
    y = "Coefficient (Log Odds Ratio)",
    caption = "OR = Odds Ratio | Positive = increased risk | Negative = decreased risk"
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(face = "bold", size = 11),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    # panel.grid.major.y = element_blank(),
    # panel.grid.minor = element_blank(),
    # panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    # plot.caption = element_text(size = 9, color = "gray50", hjust = 0, 
    #                             lineheight = 1.2)
  )

print(fig_stat_coef)
# ============================================================================
# C. COMBINED COMPARISON PLOT
# ============================================================================

# Combine both importance plots side by side
combined_importance <- fig_ml_importance + fig_stat_coef +
  plot_annotation(
    title = "Variable Importance Comparison: Best Models",
    subtitle = "Machine Learning (Importance) vs Statistical (Coefficients)",
    theme = theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray50")
    )
  )

  
  pp <- grid.arrange(fig_stat_coef, fig_ml_importance,nrow= 1)
print(combined_importance)

# ============================================================================
# D. SHARED VARIABLES TABLE
# ============================================================================

# Identify variables important in BOTH models
shared_vars <- intersect(
  ml_importance$Variable[1:10],  # Top 10 from ML
  stat_coefs$Variable[1:10]      # Top 10 from Statistical
)

cat("\n=== VARIABLES IMPORTANT IN BOTH MODELS ===\n")
if(length(shared_vars) > 0) {
  cat("Shared important variables:\n")
  for(var in shared_vars) {
    ml_imp <- ml_importance$Importance[ml_importance$Variable == var]
    stat_coef <- stat_coefs$Coefficient[stat_coefs$Variable == var]
    stat_or <- stat_coefs$OR[stat_coefs$Variable == var]
    
    cat(sprintf("  • %s\n", str_to_title(str_replace_all(var, "_", " "))))
    cat(sprintf("    ML Importance: %.1f | Coefficient: %.3f (OR: %.2f)\n", 
                ml_imp, stat_coef, stat_or))
  }
} else {
  cat("No overlapping variables in top 10 of both models\n")
}

# Create comparison table
if(length(shared_vars) > 0) {
  shared_comparison <- data.frame(
    Variable = str_to_title(str_replace_all(shared_vars, "_", " ")),
    ML_Importance = sapply(shared_vars, function(v) {
      ml_importance$Importance[ml_importance$Variable == v]
    }),
    Stat_Coefficient = sapply(shared_vars, function(v) {
      stat_coefs$Coefficient[stat_coefs$Variable == v]
    }),
    Odds_Ratio = sapply(shared_vars, function(v) {
      stat_coefs$OR[stat_coefs$Variable == v]
    }),
    Effect = sapply(shared_vars, function(v) {
      stat_coefs$Direction[stat_coefs$Variable == v]
    })
  )
  
  kable(shared_comparison,
        digits = 3,
        align = c("l", "c", "c", "c", "l"),
        col.names = c("Variable", "ML Importance", "Coefficient", 
                      "Odds Ratio", "Direction"),
        caption = "Shared Important Variables: Best ML vs Best Statistical Model",
        booktabs = TRUE) %>%
    kable_styling(
      latex_options = c("striped", "hold_position"),
      full_width = FALSE
    ) %>%
    column_spec(1, bold = TRUE) %>%
    column_spec(5, color = ifelse(shared_comparison$Effect == "Risk Factor", 
                                  "#C1121F", "#06A77D"))
}






colnames(results_clean)





results_clean <- results_clean %>%
  mutate(
    F1_Score = as.numeric(F1_Score),
    AUC = as.numeric(AUC),
    Accuracy = as.numeric(Accuracy)
  )
# Filter ML models only
ml_models <- results_clean %>%
  filter(Model_Type == "Machine Learning")

# Prepare data
ml_long <- ml_models %>%
  dplyr::select(Model_Clean, Dataset, AUC, Accuracy, F1_Score) %>%
  pivot_longer(cols = c(AUC, Accuracy, F1_Score),
               names_to = "Metric",
               values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  mutate(Metric = factor(Metric, levels = c("AUC", "Accuracy", "F1_Score"),
                         labels = c("AUC", "Accuracy", "F1-Score")))

# Create plot
fig_ml_performance <- ggplot(ml_long, 
                             aes(x = Dataset, y = Value, 
                                 color = Model_Clean, group = Model_Clean)) +
  
  # Lines connecting points
  geom_line(size = 1.2, alpha = 0.7) +
  
  # Points
  geom_point(size = 3, alpha = 0.8) +
  
  # Facet by metric
  facet_wrap(~Metric, ncol = 1, scales = "free_y") +
  
  # Colors for each ML model
  scale_color_manual(
    values = c(
      "gbm" = "#458B74",
      "rf" = "#EEDC82",
      "xgb" = "#76EEC6",
      "svm_rad" = "#1E90FF",
      "svm_poly" = "#104E8B",
      "nnet" = "#EEEEE0"
    ),
    name = "Model"
  ) +
  
  # Reference line
  geom_hline(data = data.frame(Metric = c("AUC", "Accuracy"), y = 0.70),
             aes(yintercept = y),
             linetype = "dashed", color = "red", size = 0.8) +
  
  labs(
    title = "Machine Learning Models: Performance Trends Across Datasets",
    subtitle = "6 ML models evaluated on 5 datasets (30 configurations)",
    x = "Dataset",
    y = "Score",
    caption = "Dashed line indicates clinical benchmark (0.70) for AUC and Accuracy"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray50"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "gray80", fill = NA, size = 1),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  ) +
  
  guides(color = guide_legend(nrow = 2))

print(fig_ml_performance)



c("#104E8B", "#1E90FF", "#458B74", "#76EEC6", "#EEDC82", "#EEEEE0")


# Extract significant variables from Bayesian LR
library(arm)

# Get model summary
bayesian_summary <- summary(best_stat_model$finalModel)

# Extract coefficients with p-values
stat_coefs <- as.data.frame(bayesian_summary$coefficients) %>%
  rownames_to_column("Variable") %>%
  rename(
    Coefficient = Estimate,
    SE = `Std. Error`,
    z_value = `z value`,
    p_value = `Pr(>|z|)`
  ) %>%
  filter(Variable != "(Intercept)") %>%
  # FILTER SIGNIFICANT VARIABLES (p < 0.05)
  filter(p_value < 0.05) %>%
  arrange(desc(abs(Coefficient)))

# If you have MORE than 15 significant variables, take top 15
if (nrow(stat_coefs) > 15) {
  stat_coefs <- stat_coefs %>% head(15)
}

# Calculate Odds Ratios
stat_coefs <- stat_coefs %>%
  mutate(
    OR = exp(Coefficient),
    CI_lower = exp(Coefficient - 1.96 * SE),
    CI_upper = exp(Coefficient + 1.96 * SE),
    Direction = ifelse(Coefficient > 0, "Risk Factor", "Protective"),
    Variable_Clean = str_replace_all(Variable, "_", " "),
    Variable_Clean = str_to_title(Variable_Clean)
  )


# Determine axis limits
coef_range <- range(stat_coefs$Coefficient)
x_min <- min(coef_range[1] * 1.3, coef_range[1] - 0.5)
x_max <- max(coef_range[2] * 1.4, coef_range[2] + 0.5)

# Create plot
fig_stat_coef <- ggplot(stat_coefs, 
                        aes(x = reorder(Variable_Clean, abs(Coefficient)), 
                            y = Coefficient,
                            fill = Direction)) +
  
  # Bars
  geom_col(alpha = 0.8, width = 0.7) +
  
  # Zero line
  geom_hline(yintercept = 0, linetype = "solid", color = "black", linewidth = 1) +
  
  # OR labels with confidence intervals
  geom_text(aes(label = sprintf("OR: %.2f\n(%.2f-%.2f)", OR, CI_lower, CI_upper),
                y = Coefficient + ifelse(Coefficient > 0, 
                                         max(abs(Coefficient)) * 0.20,
                                         -max(abs(Coefficient)) * 0.20)),
            size = 2.8, fontface = "bold", color = "gray20", lineheight = 0.9) +
  
  # Colors
  scale_fill_manual(
    values = c("Risk Factor" = "#C1121B", "Protective" = "#458B74"),
    name = "Effect"
  ) +
  
  # Expand y-axis
  scale_y_continuous(
    limits = c(x_min, x_max),
    expand = expansion(mult = c(0.05, 0.05))
  ) +
  
  coord_flip() +
  
  labs(
    x = NULL,
    y = "Coefficient (Log Odds Ratio)",
    caption = "Only variables with p < 0.05 shown. Error bars represent 95% CI."
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(face = "bold", size = 9),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0)
  )

# Combine with ML importance plot
pp <- grid.arrange(fig_stat_coef, fig_ml_importance, nrow = 1)
print(pp)




library(DiagrammeR)

grViz("
digraph workflow {
  # Graph attributes
  graph [rankdir=TB, bgcolor='white', fontname='Arial', splines=ortho, nodesep=0.5, ranksep=0.6]
  
  # Node styling
  node [shape=box, style='rounded,filled', fontname='Arial', fontsize=11]
  edge [fontname='Arial', fontsize=9, color='#424242']
  
  # ========== DATA PREPARATION ==========
  raw [label='Raw Data\n(1040 cases)', fillcolor='#E3F2FD', shape=cylinder, width=1.5]
  clean [label='Data Cleaning & Encoding', fillcolor='#FFF9C4', width=2]
  usable [label='Usable Dataset\n(748 cases, 21 variables)', fillcolor='#C8E6C9', penwidth=2, width=2]
  
  # ========== SPLIT ==========
  train [label='Training Set (80%)\n598 cases', fillcolor='#BBDEFB', penwidth=2, width=2]
  test [label='Test Set (20%)\n150 cases\n[FIXED]', fillcolor='#FFCCBC', penwidth=2, width=2]
  
  # ========== AUGMENTATION ==========
  no_aug [label='No Augmentation', fillcolor='#F5F5F5', width=1.8]
  kde100 [label='KDE 100%', fillcolor='#C8E6C9', width=1.8]
  cop100 [label='Copula 100%', fillcolor='#C8E6C9', width=1.8]
  kde200 [label='KDE 200%', fillcolor='#B2DFDB', width=1.8]
  cop200 [label='Copula 200%', fillcolor='#B2DFDB', width=1.8]
  
  # ========== MODELS ==========
  models [label='10 Predictive Models\n\nStatistical (4):\n• Logistic Regression\n• Ridge • LogitBoost • Bayesian LR\n\nMachine Learning (6):\n• XGBoost • GBM • Random Forest\n• SVM (Radial & Polynomial) • ANN', 
          fillcolor='#E1BEE7', penwidth=2, width=3.5, height=1.5]
  
  # ========== EVALUATION ==========
  eval [label='Performance Evaluation\nAUC • Accuracy • Sensitivity\nPPV • NPV • F1-Score', 
        fillcolor='#FFECB3', shape=parallelogram, width=3, penwidth=2]
  
  # ========== ANALYSIS ==========
  compare [label='Comparative Analysis\n(5 datasets × 10 models = 50 configurations)\n\n• Statistical vs ML performance\n• Augmentation methods comparison\n• Mann-Whitney U tests', 
           fillcolor='#B2DFDB', width=3.5, penwidth=2]
  
  final [label='Best Model & Recommendations', fillcolor='#A5D6A7', penwidth=3, shape=box, width=3]
  
  # ========== CONNECTIONS ==========
  raw -> clean -> usable
  usable -> train
  usable -> test
  
  train -> no_aug
  train -> kde100
  train -> cop100
  train -> kde200
  train -> cop200
  
  no_aug -> models
  kde100 -> models
  cop100 -> models
  kde200 -> models
  cop200 -> models
  
  models -> eval
  test -> eval [label='  Evaluate on\n  fixed test set', fontsize=9]
  
  eval -> compare
  compare -> final
  
  # Invisible edges for layout
  {rank=same; no_aug; kde100; cop100; kde200; cop200}
}
")

summary(datades)

table1 <- datades %>%
  dplyr::select(
    PULSE, AGE_GROUP, MPREGNANCY, PARITY, TEMPERATURE, 
    RHESUS, SYSTOLIC, DIASTOLIC, PLATELET,
    LOXEN, CESAREAN, GA, DIAGNOSIS, MCOMPLICATIONS
  ) %>%
  tbl_summary(
    by = MCOMPLICATIONS,
    type = list(
      MPREGNANCY ~ "categorical",
      PARITY ~ "categorical",
      LOXEN ~ "categorical",
      CESAREAN ~ "categorical"
    ),
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      PULSE ~ "Pulse Rate (bpm)",
      AGE_GROUP ~ "Age Group",
      MPREGNANCY ~ "Multiple Pregnancy",
      PARITY ~ "Parity",
      TEMPERATURE ~ "Temperature (°C)",
      RHESUS ~ "Rhesus",
      SYSTOLIC ~ "Systolic BP (mmHg)",
      DIASTOLIC ~ "Diastolic BP (mmHg)",
      PLATELET ~ "Platelet Count ($\\times 10^3/\\mu$L)",
      LOXEN ~ "LOXEN Treatment",
      DIAGNOSIS ~ "Diagnosis",
      GA ~ "Gestational Age (days)",
      CESAREAN ~ "Cesarean Section"
    )
  ) %>%
  add_p(test = all_continuous() ~ "t.test") %>%
  add_overall() %>%
  bold_labels() %>%
  add_significance_stars()

print(table1)
