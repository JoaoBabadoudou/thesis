# SVM Hyperparameter Tuning Optimized for 8GB RAM
# This script provides efficient grid search for Linear, Radial, and Polynomial SVMs

library(caret)
library(kernlab)
library(doParallel)
library(tictoc)

# ============================================
# MEMORY MANAGEMENT FUNCTIONS
# ============================================

# Function to check available memory
check_memory <- function() {
  if(Sys.info()["sysname"] == "Windows") {
    memory.limit()
    memory.size()
  } else {
    system("free -m", intern = TRUE)
  }
  gc() # Garbage collection
}

# Function to optimize data size
optimize_data <- function(data) {
  # Convert character columns to factors
  char_cols <- sapply(data, is.character)
  data[char_cols] <- lapply(data[char_cols], as.factor)
  
  # Convert integer64 to integer if possible
  for(col in names(data)) {
    if(class(data[[col]])[1] == "integer64") {
      data[[col]] <- as.integer(data[[col]])
    }
  }
  
  # Remove near-zero variance predictors
  nzv <- nearZeroVar(data)
  if(length(nzv) > 0) {
    cat("Removing", length(nzv), "near-zero variance features\n")
    data <- data[, -nzv]
  }
  
  return(data)
}

# ============================================
# TRAINING CONTROL SETUP (OPTIMIZED FOR 8GB RAM)
# ============================================

# Conservative training control for limited RAM
create_train_control <- function(method = "cv", number = 5, repeats = 1) {
  
  # Use fewer cores to save memory (use only 2 cores max)
  cores_to_use <- min(2, detectCores() - 1)
  
  # Register parallel backend with limited cores
  cl <- makeCluster(cores_to_use)
  registerDoParallel(cl)
  
  train_control <- trainControl(
    method = method,                    # Use "cv" for cross-validation
    number = number,                     # 5-fold CV (less memory than 10-fold)
    repeats = repeats,                   # 1 repeat to save memory
    verboseIter = TRUE,                  # Show progress
    allowParallel = TRUE,                # Use parallel processing
    returnData = FALSE,                  # Don't store data in model
    returnResamp = "none",               # Don't save resampling results
    savePredictions = "final",           # Only save final predictions
    classProbs = TRUE,                   # For ROC calculation
    summaryFunction = twoClassSummary,   # For binary classification
    trim = TRUE                          # Remove unnecessary model info
  )
  
  return(list(control = train_control, cluster = cl))
}

# ============================================
# 1. LINEAR SVM TUNING
# ============================================

tune_svm_linear <- function(train_data, train_labels, sample_size = NULL) {
  
  cat("\n========== LINEAR SVM TUNING ==========\n")
  
  # Sample data if needed to reduce memory usage
  if(!is.null(sample_size) && sample_size < nrow(train_data)) {
    idx <- sample(nrow(train_data), sample_size)
    train_data <- train_data[idx,]
    train_labels <- train_labels[idx]
    cat("Using", sample_size, "samples for tuning\n")
  }
  
  # Clean memory before starting
  gc()
  
  # Setup training control
  tc <- create_train_control(method = "cv", number = 5)
  
  # Conservative grid for Linear SVM
  # C: Cost parameter (regularization)
  grid_linear <- expand.grid(
    C = c(0.01, 0.1, 1, 10, 100)  # 5 values only
  )
  
  cat("Grid size:", nrow(grid_linear), "combinations\n")
  cat("Estimated time: 2-5 minutes\n\n")
  
  # Train model
  tic()
  tryCatch({
    model_linear <- train(
      x = train_data,
      y = train_labels,
      method = "svmLinear",
      trControl = tc$control,
      tuneGrid = grid_linear,
      preProcess = c("center", "scale"),  # Standardize features
      metric = "ROC",                      # Optimize for AUC
      maxIter = 1000                        # Limit iterations
    )
    toc()
    
    # Clean up
    stopCluster(tc$cluster)
    gc()
    
    # Print results
    cat("\nBest parameters for Linear SVM:\n")
    print(model_linear$bestTune)
    cat("\nBest ROC:", max(model_linear$results$ROC), "\n")
    
    return(model_linear)
    
  }, error = function(e) {
    stopCluster(tc$cluster)
    cat("Error in Linear SVM:", e$message, "\n")
    cat("Try reducing sample_size parameter\n")
    return(NULL)
  })
}

# ============================================
# 2. RADIAL (RBF) SVM TUNING
# ============================================

tune_svm_radial <- function(train_data, train_labels, sample_size = NULL) {
  
  cat("\n========== RADIAL SVM TUNING ==========\n")
  
  # Sample data if needed
  if(!is.null(sample_size) && sample_size < nrow(train_data)) {
    idx <- sample(nrow(train_data), sample_size)
    train_data <- train_data[idx,]
    train_labels <- train_labels[idx]
    cat("Using", sample_size, "samples for tuning\n")
  }
  
  # Clean memory
  gc()
  
  # Setup training control
  tc <- create_train_control(method = "cv", number = 5)
  
  # Conservative grid for Radial SVM
  # sigma: kernel width (inverse of gamma)
  # C: cost parameter
  grid_radial <- expand.grid(
    sigma = c(0.001, 0.01, 0.1),      # 3 values
    C = c(0.1, 1, 10, 100)             # 4 values
  )
  
  cat("Grid size:", nrow(grid_radial), "combinations\n")
  cat("Estimated time: 5-10 minutes\n\n")
  
  # Train model
  tic()
  tryCatch({
    model_radial <- train(
      x = train_data,
      y = train_labels,
      method = "svmRadial",
      trControl = tc$control,
      tuneGrid = grid_radial,
      preProcess = c("center", "scale"),
      metric = "ROC"
    )
    toc()
    
    # Clean up
    stopCluster(tc$cluster)
    gc()
    
    # Print results
    cat("\nBest parameters for Radial SVM:\n")
    print(model_radial$bestTune)
    cat("\nBest ROC:", max(model_radial$results$ROC), "\n")
    
    return(model_radial)
    
  }, error = function(e) {
    stopCluster(tc$cluster)
    cat("Error in Radial SVM:", e$message, "\n")
    cat("Try reducing sample_size parameter\n")
    return(NULL)
  })
}

# ============================================
# 3. POLYNOMIAL SVM TUNING
# ============================================

tune_svm_polynomial <- function(train_data, train_labels, sample_size = NULL) {
  
  cat("\n========== POLYNOMIAL SVM TUNING ==========\n")
  
  # Sample data if needed
  if(!is.null(sample_size) && sample_size < nrow(train_data)) {
    idx <- sample(nrow(train_data), sample_size)
    train_data <- train_data[idx,]
    train_labels <- train_labels[idx]
    cat("Using", sample_size, "samples for tuning\n")
  }
  
  # Clean memory
  gc()
  
  # Setup training control
  tc <- create_train_control(method = "cv", number = 3)  # Even fewer folds for polynomial
  
  # Very conservative grid for Polynomial SVM (memory intensive)
  # degree: polynomial degree
  # scale: kernel coefficient
  # C: cost parameter
  grid_poly <- expand.grid(
    degree = c(2, 3),                  # Only 2 values (higher degrees are very slow)
    scale = c(0.01, 0.1),              # 2 values
    C = c(0.1, 1, 10)                  # 3 values
  )
  
  cat("Grid size:", nrow(grid_poly), "combinations\n")
  cat("Estimated time: 10-20 minutes\n")
  cat("WARNING: Polynomial SVM is memory-intensive. Monitor your RAM usage.\n\n")
  
  # Train model
  tic()
  tryCatch({
    model_poly <- train(
      x = train_data,
      y = train_labels,
      method = "svmPoly",
      trControl = tc$control,
      tuneGrid = grid_poly,
      preProcess = c("center", "scale"),
      metric = "ROC"
    )
    toc()
    
    # Clean up
    stopCluster(tc$cluster)
    gc()
    
    # Print results
    cat("\nBest parameters for Polynomial SVM:\n")
    print(model_poly$bestTune)
    cat("\nBest ROC:", max(model_poly$results$ROC), "\n")
    
    return(model_poly)
    
  }, error = function(e) {
    stopCluster(tc$cluster)
    cat("Error in Polynomial SVM:", e$message, "\n")
    cat("Try reducing sample_size parameter or using smaller degree values\n")
    return(NULL)
  })
}

# ============================================
# MAIN TUNING FUNCTION - RUN ALL THREE
# ============================================

tune_all_svms <- function(train_data, train_labels, 
                          sample_size = NULL,
                          run_linear = TRUE,
                          run_radial = TRUE,
                          run_polynomial = TRUE) {
  
  cat("\n################################################\n")
  cat("     SVM HYPERPARAMETER TUNING FOR 8GB RAM\n")
  cat("################################################\n")
  
  # Check initial memory
  cat("\nInitial memory check:\n")
  check_memory()
  
  # Optimize data
  cat("\nOptimizing data for memory efficiency...\n")
  train_data <- optimize_data(train_data)
  
  # Store results
  results <- list()
  
  # 1. Linear SVM (fastest, least memory)
  if(run_linear) {
    results$linear <- tune_svm_linear(train_data, train_labels, sample_size)
    gc()  # Clean memory between models
    Sys.sleep(2)  # Give system time to free memory
  }
  
  # 2. Radial SVM (moderate memory)
  if(run_radial) {
    results$radial <- tune_svm_radial(train_data, train_labels, sample_size)
    gc()
    Sys.sleep(2)
  }
  
  # 3. Polynomial SVM (most memory intensive)
  if(run_polynomial) {
    # Use smaller sample for polynomial if not specified
    poly_sample <- ifelse(is.null(sample_size), 
                          min(3000, nrow(train_data)), 
                          min(sample_size, 3000))
    results$polynomial <- tune_svm_polynomial(train_data, train_labels, poly_sample)
    gc()
  }
  
  # Summary comparison
  cat("\n################################################\n")
  cat("           TUNING RESULTS SUMMARY\n")
  cat("################################################\n\n")
  
  if(!is.null(results$linear)) {
    cat("LINEAR SVM:\n")
    cat("  Best C:", results$linear$bestTune$C, "\n")
    cat("  Best ROC:", max(results$linear$results$ROC), "\n\n")
  }
  
  if(!is.null(results$radial)) {
    cat("RADIAL SVM:\n")
    cat("  Best sigma:", results$radial$bestTune$sigma, "\n")
    cat("  Best C:", results$radial$bestTune$C, "\n")
    cat("  Best ROC:", max(results$radial$results$ROC), "\n\n")
  }
  
  if(!is.null(results$polynomial)) {
    cat("POLYNOMIAL SVM:\n")
    cat("  Best degree:", results$polynomial$bestTune$degree, "\n")
    cat("  Best scale:", results$polynomial$bestTune$scale, "\n")
    cat("  Best C:", results$polynomial$bestTune$C, "\n")
    cat("  Best ROC:", max(results$polynomial$results$ROC), "\n\n")
  }
  
  return(results)
}

# ============================================
# QUICK START FUNCTION
# ============================================

quick_svm_tune <- function(train_data, train_labels) {
  # Conservative settings for 8GB RAM
  # Adjust sample_size based on your data dimensions
  
  n_samples <- nrow(train_data)
  n_features <- ncol(train_data)
  
  # Recommend sample size based on features
  if(n_features > 100) {
    recommended_sample <- min(2000, n_samples)
  } else if(n_features > 50) {
    recommended_sample <- min(3000, n_samples)
  } else {
    recommended_sample <- min(5000, n_samples)
  }
  
  cat("Data dimensions:", n_samples, "samples,", n_features, "features\n")
  cat("Recommended sample size for tuning:", recommended_sample, "\n")
  cat("This will help prevent memory issues on 8GB RAM\n\n")
  
  results <- tune_all_svms(
    train_data = train_data,
    train_labels = train_labels,
    sample_size = recommended_sample,
    run_linear = TRUE,
    run_radial = TRUE,
    run_polynomial = FALSE  # Set to TRUE if you have time and memory
  )
  
  return(results)
}

# ============================================
# EXAMPLE USAGE
# ============================================

# # Load your data
# train_data <- your_training_features
# train_labels <- your_training_labels

# # Option 1: Quick tune with automatic settings
# results <- quick_svm_tune(train_data, train_labels)

# # Option 2: Custom tune with specific settings
# results <- tune_all_svms(
#   train_data = train_data,
#   train_labels = train_labels,
#   sample_size = 2500,        # Use 2500 samples for tuning
#   run_linear = TRUE,
#   run_radial = TRUE,
#   run_polynomial = FALSE     # Skip polynomial to save memory
# )

# # Access individual models
# best_linear_model <- results$linear
# best_radial_model <- results$radial

# # Make predictions with best model
# predictions <- predict(best_radial_model, test_data)

# ============================================
# MEMORY MONITORING FUNCTION
# ============================================

monitor_memory_usage <- function() {
  cat("\n=== Memory Usage Report ===\n")
  
  # Get memory info
  mem_used <- memory.size()
  mem_limit <- memory.limit()
  
  cat("Memory used:", round(mem_used, 2), "MB\n")
  cat("Memory limit:", mem_limit, "MB\n")
  cat("Available:", round(mem_limit - mem_used, 2), "MB\n")
  cat("Usage:", round(100 * mem_used / mem_limit, 1), "%\n")
  
  if(mem_used / mem_limit > 0.8) {
    cat("\nWARNING: High memory usage! Consider:\n")
    cat("- Reducing sample_size parameter\n")
    cat("- Running fewer models simultaneously\n")
    cat("- Closing other applications\n")
  }
  
  invisible(gc())
}

# ============================================
# TIPS FOR 8GB RAM SYSTEMS
# ============================================

cat("\n=== TIPS FOR OPTIMAL PERFORMANCE ON 8GB RAM ===\n")
cat("1. Close unnecessary applications before running\n")
cat("2. Start with Linear SVM (fastest, least memory)\n")
cat("3. Use sample_size parameter (2000-5000 samples)\n")
cat("4. Run models one at a time if memory issues occur\n")
cat("5. Use 3-fold CV instead of 5-fold for large datasets\n")
cat("6. Monitor memory with monitor_memory_usage() function\n")
cat("7. Restart R session between runs if memory accumulates\n")
cat("================================================\n")


linear <- tune_svm_linear(train_data = train_data,
                          train_labels = train_data$MCOMPLICATIONS)

rad <- tune_svm_radial(train_data = train_data,
                       train_labels = train_data$MCOMPLICATIONS)
pol <- tune_svm_polynomial(train_data = train_data,
                           train_labels = train_data$MCOMPLICATIONS)