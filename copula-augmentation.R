# ============================================================================
# GAUSSIAN COPULA DATA AUGMENTATION WITH STRUCTURE PRESERVATION
# ============================================================================

# Load required libraries
library(copula)
library(e1071)
library(caret)
library(pROC)
library(dplyr)

# ============================================================================
# STEP 1: VERIFY INITIAL DATA
# ============================================================================

cat("\n=== Initial Data Check ===\n")
cat("Training data structure:\n")
str(train_data)
cat("\nTraining class distribution:\n")
print(table(train_data$MCOMPLICATIONS))
cat("Proportions:\n")
print(prop.table(table(train_data$MCOMPLICATIONS)))

cat("\nTest data structure:\n")
str(test_data)
cat("\nTest class distribution:\n")
print(table(test_data$MCOMPLICATIONS))

# ============================================================================
# STEP 2: GAUSSIAN COPULA AUGMENTATION FUNCTION
# ============================================================================

generate_copula_data <- function(original_data, target_col, augmentation_pct, seed = 123) {
  
  cat("\n--- Generating", augmentation_pct * 100, "% additional data with Gaussian Copula ---\n")
  
  set.seed(seed)
  
  # Separate by class
  minority_class <- original_data[original_data[[target_col]] == "YES", ]
  majority_class <- original_data[original_data[[target_col]] == "NO", ]
  
  cat("Original minority class size:", nrow(minority_class), "\n")
  cat("Original majority class size:", nrow(majority_class), "\n")
  
  # Store original factor information
  factor_info <- list()
  numeric_cols <- c()
  
  for(col in names(original_data)) {
    if(col != target_col) {
      if(is.factor(original_data[[col]])) {
        factor_info[[col]] <- list(
          levels = levels(original_data[[col]]),
          is_factor = TRUE
        )
      } else {
        numeric_cols <- c(numeric_cols, col)
        factor_info[[col]] <- list(
          is_factor = FALSE,
          min = min(original_data[[col]], na.rm = TRUE),
          max = max(original_data[[col]], na.rm = TRUE),
          mean = mean(original_data[[col]], na.rm = TRUE),
          sd = sd(original_data[[col]], na.rm = TRUE)
        )
      }
    }
  }
  
  # Function to generate synthetic samples for a class
  generate_class_samples <- function(class_data, n_synthetic) {
    
    if(nrow(class_data) < 2) {
      cat("Warning: Not enough samples in class, using bootstrap\n")
      return(class_data[sample(1:nrow(class_data), n_synthetic, replace = TRUE), ])
    }
    
    # Convert to numeric for copula
    data_numeric <- class_data[, -which(names(class_data) == target_col), drop = FALSE]
    data_matrix <- as.matrix(data.frame(lapply(data_numeric, function(x) {
      if(is.factor(x)) as.numeric(x) else x
    })))
    
    # Handle constant columns
    constant_cols <- apply(data_matrix, 2, function(x) length(unique(x)) == 1)
    if(any(constant_cols)) {
      constant_values <- data_matrix[1, constant_cols]
    }
    
    # Remove constant columns for copula fitting
    data_matrix_var <- data_matrix[, !constant_cols, drop = FALSE]
    
    if(ncol(data_matrix_var) < 2) {
      cat("Warning: Not enough variable columns for copula, using bootstrap\n")
      return(class_data[sample(1:nrow(class_data), n_synthetic, replace = TRUE), ])
    }
    
    # Fit Gaussian Copula
    tryCatch({
      # Convert to pseudo-observations
      u <- pobs(data_matrix_var)
      
      # Fit normal copula
      if(ncol(data_matrix_var) == 2) {
        cop <- normalCopula(dim = ncol(data_matrix_var))
      } else {
        cop <- normalCopula(dim = ncol(data_matrix_var), dispstr = "un")
      }
      
      fit_cop <- fitCopula(cop, u, method = "itau")
      
      # Generate synthetic samples
      synthetic_u <- rCopula(n_synthetic, fit_cop@copula)
      
      # Transform back to original scale
      synthetic_matrix <- matrix(NA, nrow = n_synthetic, ncol = ncol(data_matrix))
      colnames(synthetic_matrix) <- colnames(data_matrix)
      
      # Fill variable columns
      var_col_idx <- which(!constant_cols)
      for(j in 1:length(var_col_idx)) {
        col_idx <- var_col_idx[j]
        col_data <- data_matrix[, col_idx]
        synthetic_matrix[, col_idx] <- quantile(col_data, 
                                                probs = synthetic_u[, j], 
                                                na.rm = TRUE, 
                                                type = 1)
      }
      
      # Fill constant columns
      if(any(constant_cols)) {
        synthetic_matrix[, constant_cols] <- rep(constant_values, each = n_synthetic)
      }
      
      # Convert back to data frame
      synthetic_df <- as.data.frame(synthetic_matrix)
      colnames(synthetic_df) <- colnames(data_numeric)
      
      # Restore factor levels and ensure proper types
      for(col in names(synthetic_df)) {
        if(factor_info[[col]]$is_factor) {
          # Round and clip to valid factor levels
          synthetic_df[[col]] <- round(synthetic_df[[col]])
          n_levels <- length(factor_info[[col]]$levels)
          synthetic_df[[col]] <- pmin(pmax(synthetic_df[[col]], 1), n_levels)
          synthetic_df[[col]] <- factor(synthetic_df[[col]], 
                                        levels = 1:n_levels,
                                        labels = factor_info[[col]]$levels)
        } else {
          # Clip numeric values to observed range
          synthetic_df[[col]] <- pmin(pmax(synthetic_df[[col]], 
                                           factor_info[[col]]$min), 
                                      factor_info[[col]]$max)
        }
      }
      
      # Add target column
      synthetic_df[[target_col]] <- class_data[[target_col]][1]
      
      return(synthetic_df)
      
    }, error = function(e) {
      cat("Warning: Copula fitting failed, using bootstrap instead\n")
      cat("Error:", e$message, "\n")
      return(class_data[sample(1:nrow(class_data), n_synthetic, replace = TRUE), ])
    })
  }
  
  # Calculate number of synthetic samples to generate
  # Generate proportionally for both classes
  n_synthetic_minority <- round(nrow(minority_class) * augmentation_pct)
  n_synthetic_majority <- round(nrow(majority_class) * augmentation_pct)
  
  cat("Generating", n_synthetic_minority, "synthetic minority samples\n")
  cat("Generating", n_synthetic_majority, "synthetic majority samples\n")
  
  # Generate synthetic samples
  synthetic_minority <- generate_class_samples(minority_class, n_synthetic_minority)
  synthetic_majority <- generate_class_samples(majority_class, n_synthetic_majority)
  
  # Combine all data
  augmented_data <- rbind(original_data, synthetic_minority, synthetic_majority)
  
  # Ensure column order matches original
  augmented_data <- augmented_data[, names(original_data)]
  
  cat("\nAugmented dataset size:", nrow(augmented_data), "\n")
  cat("Augmented class distribution:\n")
  print(table(augmented_data[[target_col]]))
  cat("Proportions:\n")
  print(prop.table(table(augmented_data[[target_col]])))
  
  return(augmented_data)
}

# ============================================================================
# STEP 3: GENERATE AUGMENTED DATASETS (3 LEVELS)
# ============================================================================

cat("\n\n========================================\n")
cat("GENERATING AUGMENTED DATASETS\n")
cat("========================================\n")

# Level 1: 50% augmentation
train_copula_50 <- generate_copula_data(train_data, "MCOMPLICATIONS", 
                                        augmentation_pct = 0.50, seed = 123)

# Level 2: 100% augmentation (double the data)
train_copula_100 <- generate_copula_data(train_data, "MCOMPLICATIONS", 
                                         augmentation_pct = 1.0, seed = 123)

# Level 3: 150% augmentation
train_copula_150 <- generate_copula_data(train_data, "MCOMPLICATIONS", 
                                         augmentation_pct = 1.5, seed = 123)

# Level 4: 200% augmentation
train_copula_200 <- generate_copula_data(train_data, "MCOMPLICATIONS", 
                                         augmentation_pct = 2, seed = 123)

# ============================================================================
# STEP 4: VERIFY STRUCTURE MATCHES
# ============================================================================

cat("\n\n========================================\n")
cat("VERIFYING DATA STRUCTURE\n")
cat("========================================\n")

cat("\nOriginal training data:\n")
str(train_data)

cat("\nAugmented data (50%):\n")
str(train_copula_50)

cat("\nColumn order verification:\n")
cat("Original vs Augmented 50%:", all(names(train_data) == names(train_copula_50)), "\n")
cat("Original vs Test:", all(names(train_data) == names(test_data)), "\n")
cat("Augmented 50% vs Test:", all(names(train_copula_50) == names(test_data)), "\n")

