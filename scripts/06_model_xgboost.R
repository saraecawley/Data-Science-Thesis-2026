# 06_model_xgboost.R
# SUMMARY ... XGBoost (baseline + full models) (w/ & w/o NAs)
# input: 05_model_setup.R -> output: data/results/xgb_results.rds

library(here)
library(xgboost)
source(here("scripts", "04_model_setup.R"))
seed = seed

# Test hyperparameters
xgb_hyp_grid <- expand.grid(max_depth = c(2, 3, 4), 
                            eta = c(0.05, 0.1), 
                            nrounds = c(100, 300))

# Avg validation RMSE across folds (one for each grid row)
xgb_cv_rmse <- function(vars, folds) {
  sapply(1:nrow(xgb_hyp_grid), function(i) {
    # Fitting on each fold's training yrs; scoring on validation year
    fold_rmse <- sapply(folds, function(f) {
      fit <- xgb_fit(f$train, 
                     vars, 
                     xgb_grid$max_depth[i], 
                     xgb_grid$eta[i], 
                     xgb_grid$nrounds[i])
      pred <- predict(fit, xgb_mat(f$validate, vars))
      rmse(f$validate$on_track_rate, pred)
    }) 
    mean(fold_rmse)
  })
 }

# Hyperparameter tuning for baseline and full models
xgb_run <- function(train_d, folds) {
  lapply(list(base = base_vars, full = full_vars), function(vars) {
    cv <- xgb_cv_rmse(vars, folds)
    best <- xgb_grid[which.min(cv), ]
    fit <- xgb_fit(train_d, vars, best$max_depth, best$eta, best$nrounds)
    list(best = best, val_rmse = min(cv), pred = predict(fit, xgb_mat(test_final, vars)))})}

# Tuning both the model with and without (this version matches RR + RF) NA rows
xgb_mod_match <- xgb_run(train_final, tv_folds)
xgb_na <- xgb_run(train, tv_folds_na)

# XGBoost results
xgb_row <- function(r, label) {
  data.frame(Model = label,
             Best_max_depth = r$best$max_depth, Best_eta = r$best$eta, Best_nrounds = r$best$nrounds,
             Validation_RMSE = r$val_rmse,
             Test_RMSE = rmse(test_final$on_track_rate, r$pred))}
xgb_results <- rbind(
  xgb_row(xgb_mod_match$base, "(No NAs) XGB Baseline"),
  xgb_row(xgb_mod_match$full, "(No NAs) XGB Full"),
  xgb_row(xgb_na$base, "(w/ NAs) XGB Baseline"),
  xgb_row(xgb_na$full, "(w/ NAs) XGB Full"))

# Creating file containing XGBoost results
saveRDS(list(table = xgb_results, matched = xgb_matched), here("data", "results", "xgb_results.rds"))