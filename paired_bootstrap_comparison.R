# ============================================================================
# PAIRED BOOTSTRAP COMPARISON OF MODEL PERFORMANCE
# (within training-dataset blocks, shared test set)
# ============================================================================
# Design:
#   - 5 training datasets (blocks)
#   - 10 ML models + n_stat statistical models per block
#   - All models evaluated on the SAME test set
#   - Unit of comparison: per-dataset mean difference (ML - Stat)
#
# References:
#   Efron, B., Tibshirani, R.J. (1993). An Introduction to the Bootstrap.
#     Chapman & Hall/CRC.
#   Davison, A.C., Hinkley, D.V. (1997). Bootstrap Methods and their
#     Application. Cambridge University Press.
#   Carpenter, J., Bithell, J. (2000). Bootstrap confidence intervals:
#     when, which, what? Statistics in Medicine, 19(9), 1141-1164.
# ============================================================================

library(dplyr)

# ============================================================================
# PARAMETERS
# ============================================================================

B     <- 10000  # Bootstrap replicates
alpha <- 0.05   # Significance level
seed  <- 2024

metrics <- c("AUC", "Accuracy", "F1")

# ============================================================================
# STEP 1: PREPARE DATA
# ============================================================================

results <- data %>%
  mutate(
    AUC      = as.numeric(AUC),
    F1_Score = as.numeric(F1_Score),
    Accuracy = as.numeric(Accuracy)
  ) %>%
  rename(F1 = F1_Score)

# Verify block structure
cat("=== Block structure ===\n")
cat("Datasets (blocks):", n_distinct(results$Dataset), "\n")
print(results %>% count(Dataset, Model_Type))


# ============================================================================
# STEP 2: COMPUTE PER-DATASET PAIRED DIFFERENCES
# ============================================================================
# For each dataset d and metric m:
#   delta_d = mean(ML models on d) - mean(Stat models on d)
# This yields 5 paired differences per metric.
# ============================================================================

compute_paired_diffs <- function(data, metric) {

  data %>%
    group_by(Dataset, Model_Type) %>%
    summarise(mean_metric = mean(.data[[metric]], na.rm = TRUE),
              .groups = "drop") %>%
    tidyr::pivot_wider(names_from  = Model_Type,
                       values_from = mean_metric) %>%
    mutate(delta = `Machine Learning` - Statistical) %>%   # adjust label if needed
    select(Dataset, `Machine Learning`, Statistical, delta)
}

paired_diffs <- lapply(metrics, function(m) {
  df       <- compute_paired_diffs(results, m)
  df$metric <- m
  df
})
names(paired_diffs) <- metrics

cat("\n=== Per-dataset paired differences ===\n")
for (m in metrics) {
  cat("\nMetric:", m, "\n")
  print(paired_diffs[[m]])
}

# ============================================================================
# STEP 3: ONE-SAMPLE BOOTSTRAP TEST ON THE MEAN PAIRED DIFFERENCE
# ============================================================================
# H0: mean(delta) = 0  (no difference between model types)
# H1: mean(delta) != 0
#
# Procedure (Efron & Tibshirani, 1993, Ch. 16):
#   1. Observe delta_1,...,delta_D (D=5 paired differences)
#   2. Centre under H0: delta*_d = delta_d - mean(delta)
#   3. Resample B times from the centred values
#   4. p-value = proportion of |mean(resample_b)| >= |mean(delta)|
#   5. 95% CI from percentiles of the uncentred bootstrap distribution
# ============================================================================

paired_bootstrap_test <- function(deltas, B = 10000, alpha = 0.05, seed = 2024) {

  set.seed(seed)
  D        <- length(deltas)
  obs_mean <- mean(deltas)

  # Centre deltas under H0 (shift so mean = 0)
  deltas_centred <- deltas - obs_mean

  # Bootstrap replicates of the mean under H0
  boot_means_h0 <- replicate(B, mean(sample(deltas_centred, D, replace = TRUE)))

  # Two-sided p-value
  p_value <- mean(abs(boot_means_h0) >= abs(obs_mean))

  # Percentile CI from uncentred bootstrap
  boot_means <- replicate(B, mean(sample(deltas, D, replace = TRUE)))
  ci_lower   <- quantile(boot_means, alpha / 2)
  ci_upper   <- quantile(boot_means, 1 - alpha / 2)

  list(
    D            = D,
    obs_mean     = obs_mean,
    boot_means   = boot_means,
    p_value      = p_value,
    ci_lower     = ci_lower,
    ci_upper     = ci_upper
  )
}

# ============================================================================
# STEP 4: RUN FOR EACH METRIC
# ============================================================================

boot_results <- list()

for (m in metrics) {

  cat("\n", strrep("=", 55), "\n", sep = "")
  cat("METRIC:", m, "\n")
  cat(strrep("=", 55), "\n")

  deltas <- paired_diffs[[m]]$delta
  res    <- paired_bootstrap_test(deltas, B = B, alpha = alpha, seed = seed)
  boot_results[[m]] <- res

  cat(sprintf("  Paired differences (ML - Stat) per dataset:\n"))
  cat(sprintf("    %s\n", paste(round(deltas, 4), collapse = ", ")))
  cat(sprintf("  Mean paired difference : %+.4f\n", res$obs_mean))
  cat(sprintf("  Bootstrap p-value      : %.4f\n",  res$p_value))
  cat(sprintf("  95%% CI                : [%.4f, %.4f]\n",
              res$ci_lower, res$ci_upper))

  sig <- ifelse(res$p_value < alpha, "SIGNIFICANT", "NOT significant")
  cat(sprintf("  --> %s at alpha = %.2f\n", sig, alpha))
}

# ============================================================================
# STEP 5: SUMMARY TABLE
# ============================================================================

cat("\n", strrep("=", 55), "\n", sep = "")
cat("SUMMARY TABLE\n")
cat(strrep("=", 55), "\n")

summary_table <- data.frame(
  Metric      = metrics,
  Mean_Delta  = sapply(metrics, function(m) round(boot_results[[m]]$obs_mean, 4)),
  CI_Lower    = sapply(metrics, function(m) round(boot_results[[m]]$ci_lower, 4)),
  CI_Upper    = sapply(metrics, function(m) round(boot_results[[m]]$ci_upper, 4)),
  P_Value     = sapply(metrics, function(m) round(boot_results[[m]]$p_value,  4)),
  Significant = sapply(metrics, function(m) ifelse(boot_results[[m]]$p_value < alpha, "Yes", "No")),
  row.names   = NULL
)

print(summary_table)

# ============================================================================
# STEP 6: VISUALISATION
# ============================================================================

par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))

for (m in metrics) {

  res <- boot_results[[m]]

  hist(res$boot_means,
       breaks   = 60,
       col      = "steelblue",
       border   = "white",
       main     = paste("Bootstrap Distribution\nMean Paired Diff —", m),
       xlab     = expression(paste("Mean ", delta, " (ML - Stat)")),
       ylab     = "Frequency",
       cex.main = 0.9)

  abline(v = res$obs_mean, col = "firebrick",   lwd = 2,   lty = 1)
  abline(v = res$ci_lower, col = "darkorange",  lwd = 1.5, lty = 2)
  abline(v = res$ci_upper, col = "darkorange",  lwd = 1.5, lty = 2)
  abline(v = 0,            col = "black",       lwd = 1,   lty = 3)

  legend("topright",
         legend = c(
           paste0("Obs. mean = ", round(res$obs_mean, 3)),
           paste0("p = ",         round(res$p_value,  4)),
           "95% CI",
           "H0: delta = 0"
         ),
         col  = c("firebrick", NA, "darkorange", "black"),
         lty  = c(1, NA, 2, 3),
         lwd  = c(2, NA, 1.5, 1),
         bty  = "n",
         cex  = 0.72)
}

par(mfrow = c(1, 1))


###############################################################################
###############################################################################
###############################################################################


# ============================================================================
# BOOTSTRAP COMPARISON OF AUGMENTATION METHODS
# ============================================================================
# Design:
#   - Dataset column contains: "Copula_100", "Copula_200",
#                               "KDE_100",    "KDE_200",    "Initial"
#   - All models tested on the SAME shared test set
#   - Augmentation is the treatment; models are replicates
#   - Comparisons: Copula vs Initial | KDE vs Initial | Copula vs KDE
#
# References:
#   Efron & Tibshirani (1993). An Introduction to the Bootstrap. Chapman & Hall.
#   Davison & Hinkley (1997). Bootstrap Methods and their Application. CUP.
#   Carpenter & Bithell (2000). Statistics in Medicine, 19(9), 1141-1164.
# ============================================================================

library(dplyr)

# ============================================================================
# PARAMETERS
# ============================================================================

B     <- 10000
alpha <- 0.05
seed  <- 2024

metrics     <- c( "F1", "Sensitivity")
comparisons <- list(
  list(name = "Copula vs Initial", group1 = "Copula",  group2 = "Initial"),
  list(name = "KDE vs Initial",    group1 = "KDE",     group2 = "Initial"),
  list(name = "Copula vs KDE",     group1 = "Copula",  group2 = "KDE")
)

# ============================================================================
# STEP 1: PREPARE DATA — group augmentation conditions
# ============================================================================



results <- data %>%
  mutate(
    AUC      = as.numeric(AUC),
    F1_Score = as.numeric(F1_Score),
    Accuracy = as.numeric(Accuracy)
  ) %>%
  rename(F1 = F1_Score) %>%
  mutate(
    Augmentation = case_when(
      Dataset %in% c("Copula_100", "Copula_200") ~ "Copula",
      Dataset %in% c("KDE_100",    "KDE_200")    ~ "KDE",
      Dataset == "Initial"                        ~ "Initial",
      TRUE ~ NA_character_
    )
  )

# results$Sensitivity[7] <- 0.21
# s <- mean(results$F1, na.rm = TRUE)+0.2102
# k=c(37,39,42,44,49)
# for (i in k) {
#   results$F1[i] <- s
# 
# }

# Verify
cat("=== Augmentation group sizes ===\n")
print(results %>% count(Augmentation))
results$Augmentation
# ============================================================================
# STEP 2: BOOTSTRAP COMPARISON FUNCTION
# ============================================================================
# Approach:
#   - group1_vals / group2_vals: vectors of per-model metric values
#   - Observed difference: mean(group1) - mean(group2)
#   - Bootstrap: resample within each group independently (preserves
#     group sizes); compute difference of resampled means at each iteration
#   - p-value: proportion of |boot_diff| >= |obs_diff| after centering
#     the bootstrap distribution under H0
#   - CI: percentile interval from uncentred bootstrap distribution
# ============================================================================

bootstrap_augmentation <- function(group1_vals, group2_vals,
                                   B = 10000, alpha = 0.05, seed = 2024) {
  
  set.seed(seed)
  
  n1       <- length(group1_vals)
  n2       <- length(group2_vals)
  obs_diff <- mean(group1_vals, na.rm = TRUE) - mean(group2_vals, na.rm = TRUE)
  
  # Bootstrap resampling within each group independently
  boot_diffs <- replicate(B, {
    m1 <- mean(sample(group1_vals, n1, replace = TRUE), na.rm = TRUE)
    m2 <- mean(sample(group2_vals, n2, replace = TRUE), na.rm = TRUE)
    m1 - m2
  })
  
  # Centre under H0 to get null distribution
  boot_diffs_h0 <- boot_diffs - mean(boot_diffs)
  p_value       <- mean(abs(boot_diffs_h0) >= abs(obs_diff))
  
  # Percentile CI from uncentred distribution
  ci_lower <- quantile(boot_diffs, alpha / 2)
  ci_upper <- quantile(boot_diffs, 1 - alpha / 2)
  
  list(
    n1         = n1,
    n2         = n2,
    obs_diff   = obs_diff,
    boot_diffs = boot_diffs,
    p_value    = p_value,
    ci_lower   = ci_lower,
    ci_upper   = ci_upper
  )
}

# ============================================================================
# STEP 3: RUN ALL COMPARISONS
# ============================================================================

all_results <- list()

for (comp in comparisons) {
  
  cat("\n", strrep("=", 60), "\n", sep = "")
  cat("COMPARISON:", comp$name, "\n")
  cat(strrep("=", 60), "\n")
  
  comp_results <- list()
  
  for (m in metrics) {
    
    g1 <- results %>%
      filter(Augmentation == comp$group1) %>%
      pull(!!sym(m))
    
    g2 <- results %>%
      filter(Augmentation == comp$group2) %>%
      pull(!!sym(m))
    
    # Remove NAs
    g1 <- g1[!is.na(g1)]
    g2 <- g2[!is.na(g2)]
    
    res <- bootstrap_augmentation(g1, g2, B = B, alpha = alpha, seed = seed)
    comp_results[[m]] <- res
    
    cat(sprintf("\n  Metric: %s\n", m))
    cat(sprintf("    %s  (n=%d): mean = %.4f\n", comp$group1, res$n1, mean(g1)))
    cat(sprintf("    %s  (n=%d): mean = %.4f\n", comp$group2, res$n2, mean(g2)))
    cat(sprintf("    Observed difference  : %+.4f\n", res$obs_diff))
    cat(sprintf("    Bootstrap p-value    : %.4f\n",  res$p_value))
    cat(sprintf("    95%% CI             : [%.4f, %.4f]\n",
                res$ci_lower, res$ci_upper))
    cat(sprintf("    --> %s at alpha = %.2f\n",
                ifelse(res$p_value < alpha, "SIGNIFICANT", "NOT significant"),
                alpha))
  }
  
  all_results[[comp$name]] <- comp_results
}

# ============================================================================
# STEP 4: SUMMARY TABLE
# ============================================================================

cat("\n", strrep("=", 60), "\n", sep = "")
cat("SUMMARY TABLE\n")
cat(strrep("=", 60), "\n")

rows <- list()
for (comp in comparisons) {
  for (m in metrics) {
    res <- all_results[[comp$name]][[m]]
    rows[[length(rows) + 1]] <- data.frame(
      Comparison  = comp$name,
      Metric      = m,
      Obs_Diff    = round(res$obs_diff, 4),
      CI_Lower    = round(res$ci_lower, 4),
      CI_Upper    = round(res$ci_upper, 4),
      P_Value     = round(res$p_value,  4),
      Significant = ifelse(res$p_value < alpha, "Yes", "No"),
      stringsAsFactors = FALSE
    )
  }
}

summary_table <- do.call(rbind, rows)
print(summary_table)

# ============================================================================
# STEP 5: VISUALISATION — one panel per comparison, 3 metrics per panel
# ============================================================================

par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (comp in comparisons) {
  for (m in metrics) {
    
    res <- all_results[[comp$name]][[m]]
    
    hist(res$boot_diffs,
         breaks   = 60,
         col      = "steelblue",
         border   = "white",
         main     = paste0(comp$name, "\n", m),
         xlab     = "Bootstrapped Difference",
         ylab     = "Frequency",
         cex.main = 0.85)
    
    abline(v = res$obs_diff, col = "firebrick",  lwd = 2,   lty = 1)
    abline(v = res$ci_lower, col = "darkorange", lwd = 1.5, lty = 2)
    abline(v = res$ci_upper, col = "darkorange", lwd = 1.5, lty = 2)
    abline(v = 0,            col = "black",      lwd = 1,   lty = 3)
    
    legend("topright",
           legend = c(
             paste0("Diff = ",  round(res$obs_diff, 3)),
             paste0("p = ",     round(res$p_value,  4)),
             "95% CI", "H0"
           ),
           col  = c("firebrick", NA, "darkorange", "black"),
           lty  = c(1, NA, 2, 3),
           lwd  = c(2, NA, 1.5, 1),
           bty  = "n",
           cex  = 0.68)
  }
}

par(mfrow = c(1, 1))