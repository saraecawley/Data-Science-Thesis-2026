# 08_SHAP.R
# SUMMARY ... SHAP importance + stability across seeds/resamples/years
# input: 04_model_setup.R, data/results/xgb_results.rds -> output: data/results/shap_results.rds

library(here)
source(here("scripts", "04_model_setup.R"))

xgb <- readRDS(here("data", "results", "xgb_results.rds"))
best <- xgb$matched$full$best
main_xgb_fit <- xgb_fit(train_final, full_vars, best$max_depth, best$eta, best$nrounds)

# SHAP value: each variable for each row
shap_var_val <- function(fit, d) {
  contrib <- predict(fit, xgb_matrix(d, full_vars), predcontrib = TRUE)
  contrib <- contrib[, -ncol(contrib)]
  sapply(full_vars, function(v) rowSums(contrib[, startsWith(colnames(contrib), v), drop = FALSE]))
}
main_val <- shap_var_val(main_xgb_fit, test_final)

# Mean |SHAP|: each variable (on test rows)
shap_var_imp <- function(fit) colMeans(abs(shap_var_val(fit, test_final)))
main_imp <- colMeans(abs(main_val))
# Combined importance of most correlated pair (% econ dis. & mod SI)
main_pair_imp <- mean(abs(main_val[, "pct_econ_disadv"] + main_val[, "simpson_index"]))

# Importance within each test year
year_imp <- t(sapply(split(seq_len(nrow(test_final)), test_final$school_year),
                     function(i) colMeans(abs(main_val[i, ]))))

# Correlations (predictor variables)
pred_corr <- cor(train_final[, core_vars])

# Seed stability (refit w/ 20 seeds)
seed_imp <- t(sapply(1:20, function(s)
  shap_var_imp(xgb_fit(train_final, full_vars, best$max_depth, best$eta, best$nrounds, s = s))))

# Resampling stability (refit on 300 bootstrap samples (training schools))
set.seed(seed)
train_rows <- split(seq_len(nrow(train_final)), train_final$school_id)
boot_imp <- t(sapply(1:300, function(b) {
  idx <- unlist(train_rows[sample(names(train_rows), replace = TRUE)])
  shap_var_imp(xgb_fit(train_final[idx, ], full_vars, best$max_depth, best$eta, best$nrounds))
}))

# SUMMARY (stability of core predictors)
stability_summary <- function(imp, ref) {
  # Each pred's share of total importance per run
  share <- imp / rowSums(imp)
  # Share of runs in which each pred ranks first
  rank1 <- table(factor(colnames(imp)[max.col(imp)], levels = colnames(imp))) / nrow(imp)
  # Rank corr between each run's imp ranking and main model
  spearman <- apply(imp, 1, cor, y = ref, method = "spearman")
  # For each pair of preds: share of runs where importance order differs from main model
  pairs <- combn(colnames(imp), 2, paste, collapse = " vs ")
  flips <- combn(colnames(imp), 2, function(p)
    mean(sign(imp[, p[1]] - imp[, p[2]]) != sign(ref[p[1]] - ref[p[2]])))
  list(share = rbind(mean = colMeans(share), sd = apply(share, 2, sd)),
       rank1 = rank1, spearman = spearman, flips = setNames(flips, pairs))
}

stability <- list(
  seed = stability_summary(seed_imp[, core_vars], main_imp[core_vars]),
  boot = stability_summary(boot_imp[, core_vars], main_imp[core_vars]))

# Creating file w/ SHAP + stability results
saveRDS(list(main_imp = main_imp, main_pair_imp = main_pair_imp, main_val = main_val, year_imp = year_imp,
             seed_imp = seed_imp, boot_imp = boot_imp, pred_corr = pred_corr, stability = stability),
        here("data", "results", "shap_results.rds"))