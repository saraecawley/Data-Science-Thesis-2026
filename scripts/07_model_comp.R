# 07_model_comp.R
# SUMMARY ... model comparison table & XGBoost bootstrap CI (baseline vs. full)
# input: 04_model_setup.R, data/results/rr_rf_results.rds, & data/results/xgb_results.rds
# output: data/results/xgb_bootstrap.csv & data/results/model_comp.csv

library(here)
source(here("scripts", "04_model_setup.R"))
rr_rf <- readRDS(here("data", "results", "rr_rf_results.rds"))
xgb <- readRDS(here("data", "results", "xgb_results.rds"))

# MODEL COMPARISON TABLE (model_comp)
mean_only <- data.frame(Model = "Mean Only", Validation_RMSE = NA,
                        Test_RMSE = rmse(test_final$on_track_rate, mean(train_final$on_track_rate)))
cols <- c("Model", "Validation_RMSE", "Test_RMSE")
model_comp <- rbind(mean_only, rr_rf$rr[, cols], rr_rf$rf[, cols], xgb$table[, cols])

# BOOTSTRAP (xgb_bootstrap)
y <- test_final$on_track_rate
base_pred <- xgb$matched$base$pred
full_pred <- xgb$matched$full$pred

# Row positions for each school (both test rows)
school_rows <- split(seq_along(y), test_final$school_id)

# One bootstrap difference: rmse(base) - rmse(full) (resample & repeat 1000x)
boot_diff <- replicate(1000, {
  idx <- unlist(school_rows[sample(names(school_rows), replace = TRUE)])
  rmse(y[idx], base_pred[idx]) - rmse(y[idx], full_pred[idx])
})

# Middle 95% of 1,000 bootstrap diff vals (xgb_bootstrap)
xgb_bootstrap <- data.frame(
  Diff_RMSE = rmse(y, base_pred) - rmse(y, full_pred),
  CI_low = unname(quantile(boot_diff, 0.025)),
  CI_high = unname(quantile(boot_diff, 0.975)),
  Share_wins = mean(boot_diff > 0))

# Save outputs (xgb_bootstrap.csv & model_comp.csv)
write.csv(model_comp, here("data", "results", "model_comp.csv"), row.names = FALSE)
write.csv(xgb_bootstrap, here("data", "results", "xgb_bootstrap.csv"), row.names = FALSE)