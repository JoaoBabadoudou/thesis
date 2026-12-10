# Sample Size Determination for Pregnancy Complication Risk Prediction
# Study Period: June 2018 - April 2025
# Total Population: 2,498 cases of severe preeclampsia/eclampsia

# ==============================================================================
# 1. SAMPLE SIZE CALCULATION FOR PROPORTION ESTIMATION
# ==============================================================================

# Function to calculate sample size for single proportion with FPC
calculate_sample_size <- function(N, p = 0.5, conf_level = 0.95, margin = 0.05) {
  
  # Calculate Z-score for the given confidence level
  alpha <- 1 - conf_level
  z <- qnorm(1 - alpha/2)
  
  # Initial sample size (infinite population)
  n0 <- (z^2 * p * (1 - p)) / (margin^2)
  n0 <- ceiling(n0)
  
  # Apply finite population correction
  n_fpc <- (n0 * N) / (n0 + (N - 1))
  n_fpc <- ceiling(n_fpc)
  
  # Calculate design effect
  deff <- n_fpc / n0
  
  return(list(
    population_size = N,
    proportion = p,
    confidence_level = conf_level,
    z_score = round(z, 4),
    margin_of_error = margin,
    n_infinite = n0,
    n_finite = n_fpc,
    design_effect = round(deff, 4),
    sampling_fraction = round((n_fpc / N) * 100, 2)
  ))
}

# ==============================================================================
# 2. CALCULATE SAMPLE SIZE FOR YOUR STUDY
# ==============================================================================

# Study parameters
N <- 2498          # Total population
p <- 0.5           # Conservative proportion (maximum variability)
conf <- 0.95       # 95% confidence level
margin <- 0.05     # 5% margin of error

# Calculate required sample size
result <- calculate_sample_size(N = N, p = p, conf_level = conf, margin = margin)

# Display results
cat("================================================================================\n")
cat("                    SAMPLE SIZE CALCULATION RESULTS\n")
cat("================================================================================\n\n")

cat("STUDY PARAMETERS:\n")
cat("------------------\n")
cat(sprintf("Total Population (N):                %d cases\n", result$population_size))
cat(sprintf("Confidence Level:                    %.0f%%\n", result$confidence_level * 100))
cat(sprintf("Margin of Error (d):                 %.0f%%\n", result$margin_of_error * 100))
cat(sprintf("Estimated Proportion (p):            %.2f (conservative estimate)\n", result$proportion))
cat(sprintf("Z-score:                             %.4f\n\n", result$z_score))

cat("CALCULATIONS:\n")
cat("------------------\n")
cat(sprintf("Step 1: Initial sample size (infinite population)\n"))
cat(sprintf("        n0 = (Z² × p × (1-p)) / d²\n"))
cat(sprintf("        n0 = (%.4f² × %.2f × %.2f) / %.4f²\n", 
            result$z_score, result$proportion, 1-result$proportion, result$margin_of_error))
cat(sprintf("        n0 = %.4f / %.4f = %.2f ≈ %d\n\n", 
            result$z_score^2 * result$proportion * (1-result$proportion),
            result$margin_of_error^2,
            (result$z_score^2 * result$proportion * (1-result$proportion)) / result$margin_of_error^2,
            result$n_infinite))

cat(sprintf("Step 2: Finite population correction\n"))
cat(sprintf("        n = (n0 × N) / (n0 + (N - 1))\n"))
cat(sprintf("        n = (%d × %d) / (%d + %d)\n", 
            result$n_infinite, result$population_size, result$n_infinite, result$population_size - 1))
cat(sprintf("        n = %d / %d = %.2f ≈ %d\n\n",
            result$n_infinite * result$population_size,
            result$n_infinite + result$population_size - 1,
            (result$n_infinite * result$population_size) / (result$n_infinite + result$population_size - 1),
            result$n_finite))

cat("RESULTS:\n")
cat("------------------\n")
cat(sprintf("Minimum Required Sample Size:        %d cases\n", result$n_finite))
cat(sprintf("Sampling Fraction:                   %.2f%%\n", result$sampling_fraction))
cat(sprintf("Design Effect:                       %.4f\n\n", result$design_effect))

# ==============================================================================
# 3. JUSTIFICATION FOR LARGER SAMPLE SIZE (961 cases)
# ==============================================================================

cat("================================================================================\n")
cat("     JUSTIFICATION FOR ACTUAL SAMPLE SIZE USED IN STUDY (961 cases)\n")
cat("================================================================================\n\n")

# Sample size for prediction modeling (EPV rule)
calculate_prediction_sample <- function(n_predictors, epv = 10, event_rate = 0.15) {
  min_events <- n_predictors * epv
  required_n <- ceiling(min_events / event_rate)
  
  return(list(
    n_predictors = n_predictors,
    events_per_variable = epv,
    expected_event_rate = event_rate,
    min_events_needed = min_events,
    required_sample_size = required_n
  ))
}

# Assuming 10 predictors and 15% complication rate
pred_sample <- calculate_prediction_sample(n_predictors = 12, epv = 10, event_rate = 0.15)

cat("PREDICTION MODEL REQUIREMENTS:\n")
cat("--------------------------------\n")
cat(sprintf("Number of predictor variables:       %d\n", pred_sample$n_predictors))
cat(sprintf("Events per variable (EPV) needed:    %d\n", pred_sample$events_per_variable))
cat(sprintf("Expected complication rate:          %.0f%%\n", pred_sample$expected_event_rate * 100))
cat(sprintf("Minimum events needed:               %d\n", pred_sample$min_events_needed))
cat(sprintf("Required sample size:                %d cases\n\n", pred_sample$required_sample_size))

cat("ACTUAL STUDY SAMPLE:\n")
cat("--------------------------------\n")
actual_sample <- 961
cat(sprintf("Sample size used:                    %d cases\n", actual_sample))
cat(sprintf("Percentage of total population:      %.2f%%\n", (actual_sample/N)*100))
cat(sprintf("Ratio to minimum required:           %.2fx\n\n", actual_sample/result$n_finite))

cat("BENEFITS OF LARGER SAMPLE:\n")
cat("--------------------------------\n")
cat("• Adequate power for multivariable prediction modeling\n")
cat("• Sufficient events per variable (EPV) for stable estimates\n")
cat("• Ability to perform internal validation (e.g., cross-validation)\n")
cat("• Robust subgroup analyses\n")
cat("• Buffer for missing data and loss to follow-up\n")
cat("• Improved model discrimination and calibration\n\n")

# ==============================================================================
# 4. SENSITIVITY ANALYSIS
# ==============================================================================

cat("================================================================================\n")
cat("                        SENSITIVITY ANALYSIS\n")
cat("================================================================================\n\n")

# Create sensitivity table
confidence_levels <- c(0.90, 0.95, 0.99)
margins <- c(0.03, 0.05, 0.07, 0.10)

sensitivity_table <- expand.grid(
  Confidence = confidence_levels,
  Margin = margins
)

sensitivity_table$n_infinite <- NA
sensitivity_table$n_finite <- NA
sensitivity_table$Sampling_Pct <- NA

for (i in 1:nrow(sensitivity_table)) {
  temp_result <- calculate_sample_size(
    N = N,
    p = 0.5,
    conf_level = sensitivity_table$Confidence[i],
    margin = sensitivity_table$Margin[i]
  )
  sensitivity_table$n_infinite[i] <- temp_result$n_infinite
  sensitivity_table$n_finite[i] <- temp_result$n_finite
  sensitivity_table$Sampling_Pct[i] <- temp_result$sampling_fraction
}

# Format for display
sensitivity_table$Confidence <- paste0(sensitivity_table$Confidence * 100, "%")
sensitivity_table$Margin <- paste0(sensitivity_table$Margin * 100, "%")
sensitivity_table$Sampling_Pct <- paste0(sensitivity_table$Sampling_Pct, "%")

cat("Sample Size Under Different Parameters:\n\n")
print(sensitivity_table, row.names = FALSE)

# ==============================================================================
# 5. VISUALIZATION
# ==============================================================================

cat("\n\nGenerating visualizations...\n\n")

# Set up plotting area
par(mfrow = c(2, 2), mar = c(4, 4, 3, 2))

# Plot 1: Sample size vs margin of error
margins_seq <- seq(0.01, 0.10, by = 0.005)
n_by_margin <- sapply(margins_seq, function(m) {
  calculate_sample_size(N = N, p = 0.5, conf_level = 0.95, margin = m)$n_finite
})

plot(margins_seq * 100, n_by_margin, type = "l", col = "blue", lwd = 2,
     xlab = "Margin of Error (%)", ylab = "Required Sample Size",
     main = "Sample Size vs Margin of Error\n(95% CI, N=2498)")
abline(h = result$n_finite, col = "red", lty = 2, lwd = 2)
abline(v = 5, col = "darkgreen", lty = 2)
abline(h = 961, col = "purple", lty = 2, lwd = 2)
legend("topright", 
       legend = c("Required sample", "Min. at 5% (334)", "Actual sample (961)"),
       col = c("blue", "red", "purple"), lty = c(1, 2, 2), lwd = 2, cex = 0.8)
grid()

# Plot 2: Sample size vs confidence level
conf_seq <- seq(0.80, 0.99, by = 0.01)
n_by_conf <- sapply(conf_seq, function(c) {
  calculate_sample_size(N = N, p = 0.5, conf_level = c, margin = 0.05)$n_finite
})

plot(conf_seq * 100, n_by_conf, type = "l", col = "darkgreen", lwd = 2,
     xlab = "Confidence Level (%)", ylab = "Required Sample Size",
     main = "Sample Size vs Confidence Level\n(5% margin, N=2498)")
abline(h = result$n_finite, col = "red", lty = 2, lwd = 2)
abline(v = 95, col = "blue", lty = 2)
abline(h = 961, col = "purple", lty = 2, lwd = 2)
legend("topleft",
       legend = c("Required sample", "At 95% CI (334)", "Actual sample (961)"),
       col = c("darkgreen", "red", "purple"), lty = c(1, 2, 2), lwd = 2, cex = 0.8)
grid()

# Plot 3: Sample size vs proportion
prop_seq <- seq(0.1, 0.9, by = 0.05)
n_by_prop <- sapply(prop_seq, function(p) {
  calculate_sample_size(N = N, p = p, conf_level = 0.95, margin = 0.05)$n_finite
})

plot(prop_seq * 100, n_by_prop, type = "l", col = "darkred", lwd = 2,
     xlab = "Expected Proportion (%)", ylab = "Required Sample Size",
     main = "Sample Size vs Expected Proportion\n(95% CI, 5% margin, N=2498)")
abline(h = result$n_finite, col = "red", lty = 2, lwd = 2)
abline(v = 50, col = "blue", lty = 2)
legend("top",
       legend = c("Required sample", "At p=0.5 (334)", "Conservative estimate"),
       col = c("darkred", "red", "blue"), lty = c(1, 2, 2), lwd = 2, cex = 0.8)
grid()

# Plot 4: Comparison of sample sizes
barplot(c(result$n_finite, pred_sample$required_sample_size, actual_sample),
        names.arg = c("Basic\nEstimation", "Prediction\nModel", "Actual\nStudy"),
        col = c("lightblue", "lightgreen", "lightcoral"),
        main = "Sample Size Comparison",
        ylab = "Sample Size",
        ylim = c(0, max(actual_sample) * 1.2))
text(x = c(0.7, 1.9, 3.1), 
     y = c(result$n_finite, pred_sample$required_sample_size, actual_sample) + 30,
     labels = c(result$n_finite, pred_sample$required_sample_size, actual_sample),
     cex = 1.2, font = 2)
abline(h = result$n_finite, col = "blue", lty = 2)
grid()

par(mfrow = c(1, 1))

# ==============================================================================
# 6. EXPORT SUMMARY FOR MANUSCRIPT
# ==============================================================================

summary_df <- data.frame(
  Parameter = c(
    "Total Population (N)",
    "Confidence Level",
    "Margin of Error",
    "Proportion (p)",
    "Z-score",
    "Sample Size (infinite pop.)",
    "Sample Size (finite pop.)",
    "Actual Sample Used",
    "Sampling Fraction",
    "Ratio to Minimum Required"
  ),
  Value = c(
    N,
    "95%",
    "5%",
    "0.50",
    round(result$z_score, 4),
    result$n_infinite,
    result$n_finite,
    961,
    paste0(round((961/N)*100, 2), "%"),
    round(961/result$n_finite, 2)
  )
)

cat("\n================================================================================\n")
cat("                         SUMMARY TABLE FOR MANUSCRIPT\n")
cat("================================================================================\n\n")
print(summary_df, row.names = FALSE)

# Optional: Save results to file
# write.csv(summary_df, "sample_size_summary.csv", row.names = FALSE)
# write.csv(sensitivity_table, "sample_size_sensitivity.csv", row.names = FALSE)

cat("\n\nCalculations completed successfully!\n")