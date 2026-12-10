# Data Augmentation Methods for SVM Training with Limited Sample Size
# Author: [Your Name]
# Date: October 2, 2025
# Objective: Address 770 observations - various augmentation strategies

# Load required libraries
library(dplyr)
library(caret)
library(e1071)
library(MASS)
library(mice)
library(synthpop)
library(ROSE)
library(smotefamily)

# ==============================================================================
# METHOD 1: PARAMETRIC BOOTSTRAP (Monte Carlo Simulation)
# ==============================================================================
# This method estimates parameters from your data and generates new samples

generate_parametric_bootstrap <- function(train_data, n_synthetic = 191, seed = 123) {
  
  set.seed(seed)
  
  # Separate features and outcome
  outcome_col <- names(train_data)[ncol(train_data)]  # Assume last column is outcome
  X <- train_data[, -ncol(train_data)]
  y <- train_data[, ncol(train_data)]
  
  # Generate synthetic data for each class separately (if binary outcome)
  if(length(unique(y)) == 2) {
    
    synthetic_data <- data.frame()
    classes <- unique(y)
    
    for(cls in classes) {
      # Subset data for this class
      X_class <- X[y == cls, ]
      n_class <- sum(y == cls)
      
      # Proportion of synthetic samples for this class
      n_synthetic_class <- round(n_synthetic * (n_class / nrow(train_data)))
      
      # Estimate mean and covariance for continuous variables
      continuous_vars <- sapply(X_class, is.numeric)
      categorical_vars <- !continuous_vars
      
      # Generate continuous variables using multivariate normal
      if(sum(continuous_vars) > 0) {
        X_continuous <- as.matrix(X_class[, continuous_vars])
        mu <- colMeans(X_continuous, na.rm = TRUE)
        sigma <- cov(X_continuous, use = "pairwise.complete.obs")
        
        # Add small constant to diagonal for numerical stability
        sigma <- sigma + diag(1e-6, ncol(sigma))
        
        # Generate synthetic continuous data
        synthetic_continuous <- mvrnorm(n = n_synthetic_class, 
                                        mu = mu, 
                                        Sigma = sigma)
        synthetic_continuous <- as.data.frame(synthetic_continuous)
        colnames(synthetic_continuous) <- names(X_class)[continuous_vars]
      } else {
        synthetic_continuous <- data.frame()
      }
      
      # Generate categorical variables using multinomial sampling
      if(sum(categorical_vars) > 0) {
        synthetic_categorical <- data.frame(matrix(NA, 
                                                   nrow = n_synthetic_class,
                                                   ncol = sum(categorical_vars)))
        colnames(synthetic_categorical) <- names(X_class)[categorical_vars]
        
        for(var in names(X_class)[categorical_vars]) {
          probs <- table(X_class[[var]]) / nrow(X_class)
          synthetic_categorical[[var]] <- sample(names(probs), 
                                                 size = n_synthetic_class,
                                                 replace = TRUE,
                                                 prob = probs)
          synthetic_categorical[[var]] <- factor(synthetic_categorical[[var]],
                                                 levels = levels(X_class[[var]]))
        }
      } else {
        synthetic_categorical <- data.frame()
      }
      
      # Combine synthetic data
      if(ncol(synthetic_continuous) > 0 && ncol(synthetic_categorical) > 0) {
        synthetic_class <- cbind(synthetic_continuous, synthetic_categorical)
      } else if(ncol(synthetic_continuous) > 0) {
        synthetic_class <- synthetic_continuous
      } else {
        synthetic_class <- synthetic_categorical
      }
      
      # Add outcome
      synthetic_class[[outcome_col]] <- cls
      
      # Reorder columns to match original
      synthetic_class <- synthetic_class[, names(train_data)]
      
      synthetic_data <- rbind(synthetic_data, synthetic_class)
    }
    
    # Combine original and synthetic data
    augmented_data <- rbind(train_data, synthetic_data)
    augmented_data$data_type <- c(rep("original", nrow(train_data)),
                                  rep("synthetic", nrow(synthetic_data)))
    
  } else {
    # For non-binary outcomes, generate without class stratification
    X_matrix <- as.matrix(X[, sapply(X, is.numeric)])
    mu <- colMeans(X_matrix, na.rm = TRUE)
    sigma <- cov(X_matrix, use = "pairwise.complete.obs")
    sigma <- sigma + diag(1e-6, ncol(sigma))
    
    synthetic_X <- mvrnorm(n = n_synthetic, mu = mu, Sigma = sigma)
    synthetic_X <- as.data.frame(synthetic_X)
    
    # Sample outcomes with replacement
    synthetic_y <- sample(y, size = n_synthetic, replace = TRUE)
    
    augmented_data <- rbind(train_data, 
                            cbind(synthetic_X, setNames(data.frame(synthetic_y), outcome_col)))
    augmented_data$data_type <- c(rep("original", nrow(train_data)),
                                  rep("synthetic", n_synthetic))
  }
  
  return(augmented_data)
}

# ==============================================================================
# METHOD 2: SMOTE (Synthetic Minority Over-sampling Technique)
# ==============================================================================
# Best for imbalanced datasets - generates synthetic samples along feature space

generate_smote_data <- function(train_data, target_size = 1000, seed = 123) {
  
  set.seed(seed)
  
  # Prepare data for SMOTE
  outcome_col <- names(train_data)[ncol(train_data)]
  
  # SMOTE requires numeric features
  numeric_data <- train_data[, sapply(train_data, is.numeric)]
  outcome <- train_data[[outcome_col]]
  
  # Calculate oversampling percentage
  current_size <- nrow(train_data)
  perc_over <- ((target_size - current_size) / current_size) * 100
  
  if(length(unique(outcome)) == 2) {
    # For binary classification
    smote_data <- SMOTE(numeric_data, outcome, 
                        K = 5, 
                        dup_size = round(perc_over / 100))
    
    # Combine synthetic data with original
    augmented_data <- smote_data$data
    colnames(augmented_data)[ncol(augmented_data)] <- outcome_col
    
  } else {
    warning("SMOTE works best with binary outcomes. Using alternative method.")
    augmented_data <- train_data
  }
  
  return(augmented_data)
}

# ==============================================================================
# METHOD 3: GAUSSIAN COPULA METHOD
# ==============================================================================
# Preserves marginal distributions and correlation structure

generate_copula_data <- function(train_data, n_synthetic = 191, seed = 123) {
  
  set.seed(seed)
  
  # Use synthpop package for more sophisticated synthesis
  synthetic <- syn(train_data, 
                   m = 1,  # Number of synthetic datasets
                   k = n_synthetic,  # Number of synthetic observations
                   method = "parametric",
                   seed = seed)
  
  synthetic_data <- synthetic$syn
  
  # Combine with original
  augmented_data <- rbind(train_data, synthetic_data)
  augmented_data$data_type <- c(rep("original", nrow(train_data)),
                                rep("synthetic", n_synthetic))
  
  return(augmented_data)
}

# ==============================================================================
# METHOD 4: BOOTSTRAP RESAMPLING
# ==============================================================================
# Simple but effective - sampling with replacement

generate_bootstrap_data <- function(train_data, target_size = 961, seed = 123) {
  
  set.seed(seed)
  
  n_bootstrap <- target_size - nrow(train_data)
  
  # Bootstrap sample
  bootstrap_indices <- sample(1:nrow(train_data), 
                              size = n_bootstrap, 
                              replace = TRUE)
  bootstrap_data <- train_data[bootstrap_indices, ]
  
  # Add noise to continuous variables to create variability
  continuous_vars <- sapply(bootstrap_data, is.numeric)
  
  for(var in names(bootstrap_data)[continuous_vars]) {
    if(var != names(bootstrap_data)[ncol(bootstrap_data)]) {  # Don't add noise to outcome
      sd_var <- sd(train_data[[var]], na.rm = TRUE)
      noise <- rnorm(n_bootstrap, mean = 0, sd = sd_var * 0.1)  # 10% noise
      bootstrap_data[[var]] <- bootstrap_data[[var]] + noise
    }
  }
  
  # Combine
  augmented_data <- rbind(train_data, bootstrap_data)
  augmented_data$data_type <- c(rep("original", nrow(train_data)),
                                rep("bootstrap", n_bootstrap))
  
  return(augmented_data)
}

# ==============================================================================
# METHOD 5: CONDITIONAL GAN-LIKE APPROACH (Simplified)
# ==============================================================================
# Generate samples conditional on class membership

generate_conditional_synthetic <- function(train_data, n_synthetic = 191, seed = 123) {
  
  set.seed(seed)
  
  outcome_col <- names(train_data)[ncol(train_data)]
  y <- train_data[[outcome_col]]
  
  synthetic_list <- list()
  
  for(cls in unique(y)) {
    # Subset by class
    class_data <- train_data[y == cls, ]
    n_class_synthetic <- round(n_synthetic * mean(y == cls))
    
    # For each synthetic sample, select a random original sample
    # and perturb it slightly
    synthetic_class <- data.frame()
    
    for(i in 1:n_class_synthetic) {
      # Select random row
      base_row <- class_data[sample(1:nrow(class_data), 1), ]
      
      # Perturb continuous variables
      for(var in names(base_row)) {
        if(is.numeric(base_row[[var]]) && var != outcome_col) {
          sd_var <- sd(class_data[[var]], na.rm = TRUE)
          base_row[[var]] <- base_row[[var]] + rnorm(1, 0, sd_var * 0.15)
        }
      }
      
      synthetic_class <- rbind(synthetic_class, base_row)
    }
    
    synthetic_list[[as.character(cls)]] <- synthetic_class
  }
  
  synthetic_data <- do.call(rbind, synthetic_list)
  
  augmented_data <- rbind(train_data, synthetic_data)
  augmented_data$data_type <- c(rep("original", nrow(train_data)),
                                rep("synthetic", nrow(synthetic_data)))
  
  return(augmented_data)
}

# ==============================================================================
# COMPARISON AND EVALUATION FRAMEWORK
# ==============================================================================

compare_methods <- function(train_data, test_data = NULL) {
  
  cat("================================================================================\n")
  cat("               DATA AUGMENTATION METHODS COMPARISON\n")
  cat("================================================================================\n\n")
  
  cat("Original training data size:", nrow(train_data), "observations\n")
  cat("Target size: 961 observations\n")
  cat("Additional samples needed:", 961 - nrow(train_data), "\n\n")
  
  # Store results
  results <- list()
  
  # Method 1: Parametric Bootstrap
  cat("Method 1: Parametric Bootstrap (Monte Carlo)...\n")
  tryCatch({
    aug_bootstrap <- generate_parametric_bootstrap(train_data, 
                                                   n_synthetic = 961 - nrow(train_data))
    results$parametric_bootstrap <- aug_bootstrap
    cat("  ✓ Generated", nrow(aug_bootstrap), "total observations\n")
  }, error = function(e) {
    cat("  ✗ Error:", e$message, "\n")
  })
  
  # Method 2: SMOTE
  cat("\nMethod 2: SMOTE...\n")
  tryCatch({
    aug_smote <- generate_smote_data(train_data, target_size = 961)
    results$smote <- aug_smote
    cat("  ✓ Generated", nrow(aug_smote), "total observations\n")
  }, error = function(e) {
    cat("  ✗ Error:", e$message, "\n")
  })
  
  # Method 3: Gaussian Copula
  cat("\nMethod 3: Gaussian Copula (synthpop)...\n")
  tryCatch({
    aug_copula <- generate_copula_data(train_data, 
                                       n_synthetic = 961 - nrow(train_data))
    results$copula <- aug_copula
    cat("  ✓ Generated", nrow(aug_copula), "total observations\n")
  }, error = function(e) {
    cat("  ✗ Error:", e$message, "\n")
  })
  
  # Method 4: Bootstrap with noise
  cat("\nMethod 4: Bootstrap with Noise...\n")
  tryCatch({
    aug_boot_noise <- generate_bootstrap_data(train_data, target_size = 961)
    results$bootstrap_noise <- aug_boot_noise
    cat("  ✓ Generated", nrow(aug_boot_noise), "total observations\n")
  }, error = function(e) {
    cat("  ✗ Error:", e$message, "\n")
  })
  
  # Method 5: Conditional Synthetic
  cat("\nMethod 5: Conditional Synthetic...\n")
  tryCatch({
    aug_conditional <- generate_conditional_synthetic(train_data, 
                                                      n_synthetic = 961 - nrow(train_data))
    results$conditional <- aug_conditional
    cat("  ✓ Generated", nrow(aug_conditional), "total observations\n")
  }, error = function(e) {
    cat("  ✗ Error:", e$message, "\n")
  })
  
  cat("\n================================================================================\n\n")
  
  return(results)
}

# ==============================================================================
# VALIDATION: COMPARE DISTRIBUTIONS
# ==============================================================================

validate_synthetic_data <- function(original_data, synthetic_data, method_name = "Method") {
  
  cat("\n========================================\n")
  cat("Validation for:", method_name, "\n")
  cat("========================================\n")
  
  # Compare summary statistics
  outcome_col <- names(original_data)[ncol(original_data)]
  
  # Remove data_type column if exists
  if("data_type" %in% names(synthetic_data)) {
    synthetic_only <- synthetic_data[synthetic_data$data_type == "synthetic", 
                                     names(original_data)]
  } else {
    synthetic_only <- synthetic_data[-(1:nrow(original_data)), names(original_data)]
  }
  
  # Numeric variables comparison
  numeric_vars <- names(original_data)[sapply(original_data, is.numeric)]
  numeric_vars <- setdiff(numeric_vars, outcome_col)
  
  if(length(numeric_vars) > 0) {
    cat("\nNumeric Variables Comparison:\n")
    cat("Variable | Original Mean | Synthetic Mean | Original SD | Synthetic SD\n")
    cat("---------|---------------|----------------|-------------|-------------\n")
    
    for(var in numeric_vars[1:min(5, length(numeric_vars))]) {
      cat(sprintf("%-8s | %13.3f | %14.3f | %11.3f | %11.3f\n",
                  var,
                  mean(original_data[[var]], na.rm = TRUE),
                  mean(synthetic_only[[var]], na.rm = TRUE),
                  sd(original_data[[var]], na.rm = TRUE),
                  sd(synthetic_only[[var]], na.rm = TRUE)))
    }
  }
  
  # Outcome distribution
  cat("\nOutcome Distribution:\n")
  orig_table <- prop.table(table(original_data[[outcome_col]]))
  synth_table <- prop.table(table(synthetic_only[[outcome_col]]))
  
  cat("Original:\n")
  print(round(orig_table, 3))
  cat("\nSynthetic:\n")
  print(round(synth_table, 3))
  
  cat("\n")
}

# ==============================================================================
# RECOMMENDED APPROACH FOR THESIS
# ==============================================================================

recommended_augmentation <- function(train_data, method = "parametric_bootstrap",
                                     target_size = 1000, seed = 123) {
  
  cat("================================================================================\n")
  cat("                    RECOMMENDED DATA AUGMENTATION\n")
  cat("================================================================================\n\n")
  
  cat("Method selected:", toupper(method), "\n")
  cat("Original size:", nrow(train_data), "observations\n")
  cat("Target size:", target_size, "observations\n")
  cat("Synthetic samples to generate:", target_size - nrow(train_data), "\n\n")
  
  n_synthetic <- target_size - nrow(train_data)
  
  augmented_data <- switch(method,
                           "parametric_bootstrap" = generate_parametric_bootstrap(train_data, n_synthetic, seed),
                           "smote" = generate_smote_data(train_data, target_size, seed),
                           "copula" = generate_copula_data(train_data, n_synthetic, seed),
                           "bootstrap_noise" = generate_bootstrap_data(train_data, target_size, seed),
                           "conditional" = generate_conditional_synthetic(train_data, n_synthetic, seed),
                           stop("Unknown method. Choose: parametric_bootstrap, smote, copula, bootstrap_noise, conditional")
  )
  
  cat("✓ Augmentation complete!\n")
  cat("Final dataset size:", nrow(augmented_data), "observations\n\n")
  
  # Validate
  validate_synthetic_data(train_data, augmented_data, method_name = method)
  
  # Remove data_type column before returning
  if("data_type" %in% names(augmented_data)) {
    augmented_data <- augmented_data[, !names(augmented_data) %in% "data_type"]
  }
  
  return(augmented_data)
}

# ==============================================================================
# EXAMPLE USAGE
# ==============================================================================

# Example with your data (assuming train_data exists)
# Uncomment and run these lines:

# # Compare all methods
# results <- compare_methods(train_data)
# 
# # Use recommended method (Parametric Bootstrap - Monte Carlo)
# train_data_augmented <- recommended_augmentation(
#   train_data = train_data,
#   method = "parametric_bootstrap",  # or "bootstrap_noise" for simpler approach
#   target_size = 961,
#   seed = 123
# )
# 
# # Verify the size
# cat("Augmented training data dimensions:", dim(train_data_augmented), "\n")
# 
# # Train SVM with augmented data
# library(e1071)
# svm_model <- svm(outcome ~ ., 
#                  data = train_data_augmented,
#                  kernel = "radial",
#                  cost = 1,
#                  gamma = "scale")

cat("\n================================================================================\n")
cat("All functions loaded successfully!\n")
cat("================================================================================\n")
cat("\nRECOMMENDED USAGE:\n")
cat("1. train_augmented <- recommended_augmentation(train_data, method='parametric_bootstrap')\n")
cat("2. Or compare all methods: results <- compare_methods(train_data)\n")
cat("\nMETHODS AVAILABLE:\n")
cat("- parametric_bootstrap: Monte Carlo simulation (RECOMMENDED for thesis)\n")
cat("- bootstrap_noise: Simple bootstrap with added noise\n")
cat("- smote: For imbalanced classes\n")
cat("- copula: Preserves complex dependencies\n")
cat("- conditional: Class-conditional generation\n")
cat("================================================================================\n")