# 06_model_xgboost.R
# SUMMARY ... XGBoost (baseline + full models), w/ and w/o NAs
# input: 04_model_setup.R -> output: data/results/xgb_results.rds

library(here)
library(xgboost)
source(here("scripts", "04_model_setup.R"))

# Matrix that keeps NA vals
xgb_matrix <- function(d, vars) {
  model.matrix(~ ., model.frame(~ ., d[, vars], na.action = na.pass))[, -1, drop = FALSE]
}

# Fit XGBoost trained model
xgb_fit <- function(d, vars, max_depth, eta, nrounds) {
  xgb.train(
    params = list(objective = "reg:squarederror", max_depth = max_depth, eta = eta,
                  subsample = 0.8, min_child_weight = 5, seed = seed, nthread = 1),
    data = xgb.DMatrix(xgb_matrix(d, vars), label = d$on_track_rate),
    nrounds = nrounds, verbose = 0)
}

# Test hyperparameters
xgb_hyp_grid <- expand.grid(max_depth = c(1, 2, 3), 
                            eta = c(0.05, 0.1), 
                            nrounds = c(50, 100, 200))

# Avg validation RMSE across folds (one for each grid row)
xgb_cv_rmse <- function(vars, folds) {
  sapply(1:nrow(xgb_hyp_grid), function(i) {
    # Fitting on each fold's training yrs; scoring on validation year
    fold_rmse <- sapply(folds, function(f) {
      fit <- xgb_fit(f$train, 
                     vars, 
                     xgb_hyp_grid$max_depth[i], 
                     xgb_hyp_grid$eta[i], 
                     xgb_hyp_grid$nrounds[i])
      pred <- predict(fit, xgb_matrix(f$validate, vars))
      rmse(f$validate$on_track_rate, pred)
    }) 
    mean(fold_rmse)
  })
}

# Tune -> refit on training rows -> predict base & full result
xgb_run <- function(train_d, folds) {
  lapply(list(base = base_vars, full = full_vars), function(vars) {
    cv <- xgb_cv_rmse(vars, folds)
    best <- xgb_hyp_grid[which.min(cv), ]
    fit <- xgb_fit(train_d, vars, best$max_depth, best$eta, best$nrounds)
    list(best = best, val_rmse = min(cv), pred = predict(fit, xgb_matrix(test_final, vars)))
  })
}

# xgb_mod_match matches RR + RF; xgb_na keeps NA rows
xgb_mod_match <- xgb_run(train_final, tv_folds)
xgb_na <- xgb_run(train, tv_folds_na)

# Results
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
saveRDS(list(table = xgb_results, matched = xgb_mod_match), here("data", "results", "xgb_results.rds"))