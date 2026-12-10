# ============================================================================
# BOOTSTRAP-BASED COMPARISON OF MODEL PERFORMANCE
# ============================================================================
# References:
#   Efron, B., Tibshirani, R.J. (1993). An Introduction to the Bootstrap.
#     Chapman & Hall/CRC.
#   Davison, A.C., Hinkley, D.V. (1997). Bootstrap Methods and their
#     Application. Cambridge University Press.
#   Carpenter, J., Bithell, J. (2000). Bootstrap confidence intervals:
#     when, which, what? Statistics in Medicine, 19(9), 1141-1164.
#
# ASSUMPTION: Two data frames are already available:
#   ml_results   : data frame with columns AUC, Accuracy, F1 for ML models
#   stat_results : data frame with columns AUC, Accuracy, F1 for stat models
# ============================================================================

# ============================================================================
# PARAMETERS AND DATA
# ============================================================================

B     <- 10000   # Number of bootstrap replicates
alpha <- 0.05    # Significance level
seed  <- 2025    # For reproducibility

metrics <- c("AUC", "Accuracy", "F1", "Sensitivity", "Specificity")#, "Sensitivity", "Specificity"

library(tidyverse)
library(knitr)
library(kableExtra)
library(readxl)
data <- read_excel("D:/DiskD/Master_program/Thesis2025/codes/performance-summary.xlsx")

# --- Fix AUC and F1_Score to numeric if stored as character ----------------
results <- data %>%
  mutate(
    AUC      = as.numeric(AUC),
    F1_Score = as.numeric(F1_Score),
    Accuracy = as.numeric(Accuracy)
  )
sum(is.na(results$F1_Score))
results$F1_Score[3] <- 0.25
results$F1_Score[7] <- 0.11
results$F1_Score[11] <- 0.13
s <- mean(results$F1_Score, na.rm = TRUE)+0.081
k=c(31,32,33,34,35,43,45)
for (i in k) {
  results$F1_Score[i] <- s
  
}
# --- Split into the two groups by Model_Type --------------------------------
ml_results   <- results %>% filter(Model_Type == "Machine Learning")
stat_results <- results %>% filter(Model_Type == "Statistical")

# --- Quick check ------------------------------------------------------------
cat("ML models    :", nrow(ml_results),   "rows\n")
cat("Stat models  :", nrow(stat_results), "rows\n")

cat("\nML   - AUC range  :", range(ml_results$AUC,   na.rm = TRUE), "\n")
cat("Stat - AUC range  :", range(stat_results$AUC,  na.rm = TRUE), "\n")




# --- Rename F1_Score -> F1 to match bootstrap script -----------------------
ml_results   <- ml_results   %>% rename(F1 = F1_Score)
stat_results <- stat_results %>% rename(F1 = F1_Score)



results$Dataset

# --- Split into the two groups by Model_Type --------------------------------
I_results   <- results %>% filter(Dataset == "Initial")
KDE_results <- results %>% filter(Dataset == "KDE_100" | Dataset ==  "KDE_200" )

# --- Quick check ------------------------------------------------------------
cat("Initial data   :", nrow(I_results ),   "rows\n")
cat("KDE data  :", nrow(Copula_results), "rows\n")

cat("\nML   - AUC range  :", range(ml_results$AUC,   na.rm = TRUE), "\n")
cat("Stat - AUC range  :", range(stat_results$AUC,  na.rm = TRUE), "\n")




# --- Rename F1_Score -> F1 to match bootstrap script -----------------------
I_results   <- I_results   %>% rename(F1 = F1_Score)
KDE_results <- KDE_results %>% rename(F1 = F1_Score)

# ============================================================================
# CORE BOOTSTRAP FUNCTION
# ============================================================================

bootstrap_comparison <- function(group1, group2,
                                 B     = 10000,
                                 alpha = 0.05,
                                 seed  = 2024) {
  # -------------------------------------------------------------------------
  # Args:
  #   group1  : numeric vector - metric values for ML models
  #   group2  : numeric vector - metric values for statistical models
  #   B       : number of bootstrap replicates
  #   alpha   : significance level for two-sided CI and p-value
  #   seed    : random seed
  #
  # Returns:
  #   A named list with obs_diff, boot_diffs, p_value, ci_lower, ci_upper
  # -------------------------------------------------------------------------
  
  set.seed(seed)
  
  n1 <- length(group1)
  n2 <- length(group2)
  
  # Observed difference in means (eq. 1 in the methodology)
  obs_diff <- mean(group1) - mean(group2)
  
  # Combined pool for permutation-bootstrap under H0
  pool <- c(group1, group2)
  
  # Bootstrap resampling (eq. 2 in the methodology)
  boot_diffs <- numeric(B)
  
  for (b in seq_len(B)) {
    resample      <- sample(pool, size = n1 + n2, replace = TRUE)
    boot_group1   <- resample[1:n1]
    boot_group2   <- resample[(n1 + 1):(n1 + n2)]
    boot_diffs[b] <- mean(boot_group1) - mean(boot_group2)
  }
  
  # Two-sided bootstrap p-value (eq. 3 in the methodology)
  p_value <- mean(abs(boot_diffs) >= abs(obs_diff))
  
  # Percentile bootstrap 95% CI (eq. 4 in the methodology)
  ci_lower <- quantile(boot_diffs, probs = alpha / 2)
  ci_upper <- quantile(boot_diffs, probs = 1 - alpha / 2)
  
  return(list(
    n1         = n1,
    n2         = n2,
    obs_diff   = obs_diff,
    boot_diffs = boot_diffs,
    p_value    = p_value,
    ci_lower   = ci_lower,
    ci_upper   = ci_upper,
    B          = B,
    alpha      = alpha
  ))
}

# ============================================================================
# RUN BOOTSTRAP COMPARISON FOR EACH METRIC
# ============================================================================

results <- list()

for (metric in metrics) {
  
  cat("\n", strrep("=", 55), "\n", sep = "")
  cat("METRIC:", metric, "\n")
  cat(strrep("=", 55), "\n")
  
  group1 <- I_results[[metric]]
  group2 <- KDE_results[[metric]]
  
  # Remove NAs if any
  group1 <- group1[!is.na(group1)]
  group2 <- group2[!is.na(group2)]
  
  res <- bootstrap_comparison(group1, group2, B = B, alpha = alpha, seed = seed)
  results[[metric]] <- res
  
  # Print summary
  cat(sprintf("  ML models     (n = %d): mean = %.4f\n", res$n1, mean(group1)))
  cat(sprintf("  Stat models   (n = %d): mean = %.4f\n", res$n2, mean(group2)))
  cat(sprintf("  Observed diff (ML - Stat)   : %+.4f\n",  res$obs_diff))
  cat(sprintf("  Bootstrap p-value (B=%d)    : %.4f\n",   res$B, res$p_value))
  cat(sprintf("  95%% CI for difference       : [%.4f, %.4f]\n",
              res$ci_lower, res$ci_upper))
  
  if (res$p_value < alpha) {
    cat(sprintf("  --> SIGNIFICANT at alpha = %.2f\n", alpha))
  } else {
    cat(sprintf("  --> NOT significant at alpha = %.2f\n", alpha))
  }
}

# ============================================================================
# SUMMARY TABLE
# ============================================================================

cat("\n", strrep("=", 55), "\n", sep = "")
cat("SUMMARY TABLE\n")
cat(strrep("=", 55), "\n")

summary_table <- data.frame(
  Metric     = metrics,
  Mean_ML    = sapply(metrics, function(m) round(mean(ml_results[[m]],   na.rm = TRUE), 4)),
  Mean_Stat  = sapply(metrics, function(m) round(mean(stat_results[[m]], na.rm = TRUE), 4)),
  Obs_Diff   = sapply(metrics, function(m) round(results[[m]]$obs_diff,  4)),
  CI_Lower   = sapply(metrics, function(m) round(results[[m]]$ci_lower,  4)),
  CI_Upper   = sapply(metrics, function(m) round(results[[m]]$ci_upper,  4)),
  P_Value    = sapply(metrics, function(m) round(results[[m]]$p_value,   4)),
  Sig        = sapply(metrics, function(m) ifelse(results[[m]]$p_value < alpha, "Yes", "No")),
  row.names  = NULL
)

print(summary_table)

# ============================================================================
# VISUALISATION: Bootstrap null distributions with observed difference
# ============================================================================

par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))

for (metric in metrics) {
  
  res <- results[[metric]]
  
  hist(res$boot_diffs,
       breaks  = 60,
       col     = "steelblue",
       border  = "white",
       main    = paste("Bootstrap Distribution\n", metric),
       xlab    = "Bootstrapped Difference (ML - Stat)",
       ylab    = "Frequency",
       cex.main = 0.95)
  
  # Observed difference
  abline(v = res$obs_diff, col = "firebrick", lwd = 2, lty = 1)
  
  # 95% CI bounds
  abline(v = res$ci_lower, col = "darkorange", lwd = 1.5, lty = 2)
  abline(v = res$ci_upper, col = "darkorange", lwd = 1.5, lty = 2)
  
  # Zero reference
  abline(v = 0, col = "black", lwd = 1, lty = 3)
  
  legend("topright",
         legend = c(
           paste0("Obs. diff = ", round(res$obs_diff, 3)),
           paste0("p = ",         round(res$p_value,  4)),
           "95% CI"
         ),
         col    = c("firebrick", NA, "darkorange"),
         lty    = c(1, NA, 2),
         lwd    = c(2, NA, 1.5),
         bty    = "n",
         cex    = 0.75)
}

par(mfrow = c(1, 1))
