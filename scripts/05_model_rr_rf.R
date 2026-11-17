# 05_model_rr_rf.R
# SUMMARY ... ridge regression (rr) & random forest (rf) (baseline + full models)
# input: 04_model_setup.R -> output: data/results/ridge_rf_results.rds

library(here)
library(glmnet)
library(ranger)
source(here("scripts", "04_model_setup.R"))

# RIDGE REGRESSION

# Generating 50 lambda values to test (1,000 to 0.01)
lambda_vals <- 10^seq(3, -2, length.out = 50)

# Calculate validation RMSE (one for each lambda)
rr_tv_folds_rmse <- function(tv_folds, vars) {
  tra_set <- tv_folds$train[, c("on_track_rate", vars)]
  val_set <- tv_folds$validate[, c("on_track_rate", vars)]
  X_train <- model.matrix(on_track_rate ~ ., tra_set)[, -1, drop = FALSE]
  X_val <- model.matrix(on_track_rate ~ ., val_set)[, -1, drop = FALSE]
  fit <- glmnet(X_train, tra_set$on_track_rate, alpha = 0, lambda = lambda_vals)
  pred <- predict(fit, newx = X_val)
  sqrt(colMeans((val_set$on_track_rate - pred)^2))
}

# Avg validation RMSE across folds (one for each lambda value)
rr_cv_rmse <- function(vars) {rowMeans(sapply(tv_folds, rr_tv_folds_rmse, vars = vars))}

# Hyperparameter tuning for baseline and full models
rr_base_rmse <- rr_cv_rmse(base_vars)
rr_full_rmse <- rr_cv_rmse(full_vars)

# Best lambda (per model)
best_base_lambda <- lambda_vals[which.min(rr_base_rmse)]
best_full_lambda <- lambda_vals[which.min(rr_full_rmse)]

# Baseline model
X_train_base <- model.matrix(on_track_rate ~ ., train_final[, c("on_track_rate", base_vars)])[, -1, drop = FALSE]
X_test_base <- model.matrix(on_track_rate ~ ., test_final[, c("on_track_rate", base_vars)])[, -1, drop = FALSE]
rr_base <- glmnet(X_train_base, train_final$on_track_rate,alpha = 0, lambda = best_base_lambda)
rr_base_pred <- predict(rr_base, newx = X_test_base)

# Full model
X_train_full <- model.matrix(on_track_rate ~ ., train_final[, c("on_track_rate", full_vars)])[, -1, drop = FALSE]
X_test_full <- model.matrix(on_track_rate ~ ., test_final[, c("on_track_rate", full_vars)])[, -1, drop = FALSE]
rr_full <- glmnet(X_train_full, train_final$on_track_rate, alpha = 0, lambda = best_full_lambda)
rr_full_pred <- predict(rr_full, newx = X_test_full)

# Calculate test RMSE
rr_test_base_rmse <- rmse(test_final$on_track_rate, rr_base_pred)
rr_test_full_rmse <- rmse(test_final$on_track_rate, rr_full_pred)

# Ridge regression results
rr_results <- data.frame(
  Model = c("Ridge Baseline", "Ridge Full"),
  Best_Lambda = c(best_base_lambda, best_full_lambda),
  Validation_RMSE = c(min(rr_base_rmse), min(rr_full_rmse)),
  Test_RMSE = c(rr_test_base_rmse, rr_test_full_rmse))

# RANDOM FOREST

# Hyperparameters to test
rf_grid <- expand.grid(mtry = 1:6, min_node = c(5, 10, 20))
rf_base_grid <- filter(rf_grid, mtry <= length(base_vars))
rf_full_grid <- filter(rf_grid, mtry <= length(full_vars))

# Avg validation RMSE across folds (one for each row of the grid)
rf_cv_rmse <- function(vars, grid) {
  sapply(1:nrow(grid), function(i) {
    # Fitting on each fold's training yrs; scoring on validation year
    fold_rmse <- sapply(tv_folds, function(f) {
      fit <- ranger(on_track_rate ~ .,
                    data = f$train[, c("on_track_rate", vars)],
                    mtry = grid$mtry[i],
                    min.node.size = grid$min_node[i],
                    respect.unordered.factors = "order", seed = seed)
      pred <- predict(fit, f$validate)$predictions
      rmse(f$validate$on_track_rate, pred)
    }) 
    mean(fold_rmse)
  })
 }

# Hyperparameter tuning for baseline and full models
rf_base_rmse <- rf_cv_rmse(base_vars, rf_base_grid)
rf_full_rmse <- rf_cv_rmse(full_vars, rf_full_grid)

# Best hyperparameters (per model)
best_base_rf <- rf_base_grid[which.min(rf_base_rmse), ]
best_full_rf <- rf_full_grid[which.min(rf_full_rmse), ]

# Baseline model
rf_base <- ranger(
  on_track_rate ~ ., data = train_final[, c("on_track_rate", base_vars)],
  mtry = best_base_rf$mtry, min.node.size = best_base_rf$min_node,
  respect.unordered.factors = "order", seed = seed)
rf_base_pred <- predict(rf_base, test_final)$predictions

# Full model
rf_full <- ranger(
  on_track_rate ~ ., data = train_final[, c("on_track_rate", full_vars)],
  mtry = best_full_rf$mtry, min.node.size = best_full_rf$min_node,
  respect.unordered.factors = "order", seed = seed)
rf_full_pred <- predict(rf_full, test_final)$predictions

# Calculate test RMSE
rf_test_base_rmse <- rmse(test_final$on_track_rate, rf_base_pred)
rf_test_full_rmse <- rmse(test_final$on_track_rate, rf_full_pred)

# Random forest results
rf_results <- data.frame(
  Model = c("RF Baseline", "RF Full"),
  Best_mtry = c(best_base_rf$mtry, best_full_rf$mtry),
  Best_min_node = c(best_base_rf$min_node, best_full_rf$min_node),
  Validation_RMSE = c(min(rf_base_rmse), min(rf_full_rmse)),
  Test_RMSE = c(rf_test_base_rmse, rf_test_full_rmse))

# Creating file containing ridge regression and random forest results
saveRDS(list(ridge = rr_results, rf = rf_results),
        here("data", "results", "ridge_rf_results.rds"))