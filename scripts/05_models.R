# File: 05_models.R
# Purpose: Ridge regression (baseline + full model)
# Input: data/tidied/merged_targPred_tidied.csv
# Output: Results of baseline vs. full ridege regression model comparison

library(here)
library(dplyr)
library(glmnet)

merged_targPred <- read.csv(here("data", "tidied", "merged_targPred_tidied.csv"))


# DATA PREP

# School type is a categorical variable
model_data <- merged_targPred |>
  mutate(school_type = factor(school_type))

# Test/train split
train <- filter(model_data, !school_year %in% c("SY 2022-23", "SY 2023-24"))
test <- filter(model_data, school_year %in% c("SY 2022-23", "SY 2023-24"))

# Establish predictors
base_vars <- c("school_type", "total_enrollment")
full_vars <- c(base_vars, "pct_eng_learn", "pct_spec_ed",
               "pct_econ_disadv", "simpson_index")

# Drop all rows w/ NA values
complete_rows <- function(d) {d[complete.cases(d[, full_vars]), ]}


# EXPANDING WINDOW VALIDATION

train_yrs <- sort(unique(train$school_year))
tv_folds <- lapply(3:(length(train_yrs)-1), function(k) {
  list(
    train = filter(train, school_year %in% train_yrs[1:k]),
    validate = filter(train, school_year == train_yrs[k+1]))
})


# BASELINE VS FULL: RIDGE REGRESSION

# Generating 50 lambda values to test (1,000 to 0.01)
lambda_vals <- 10^seq(3, -2, length.out = 50)

# Calculate validation RMSE (one for each lambda)
rr_tv_folds_rmse <- function(tv_folds, vars) {

  tra_set <- complete_rows(tv_folds$train)[, c("on_track_rate", vars)]
  val_set <- complete_rows(tv_folds$validate)[, c("on_track_rate", vars)]
  
  X_train <- model.matrix(on_track_rate ~ ., tra_set)[, -1, drop = FALSE]
  X_val <- model.matrix(on_track_rate ~ ., val_set)[, -1, drop = FALSE]

  fit <- glmnet(X_train, tra_set$on_track_rate, 
                alpha = 0, lambda = lambda_vals)
  pred <- predict(fit, newx = X_val)
  sqrt(colMeans((val_set$on_track_rate - pred)^2))
}

# Avg validation RMSE across folds
rr_cv_rmse <- function(vars) {
  rowMeans(sapply(tv_folds, rr_tv_folds_rmse, vars = vars))
}

# Hyperparameter tuning for baseline and full models
rr_base_rmse <- rr_cv_rmse(base_vars)
rr_full_rmse <- rr_cv_rmse(full_vars)

# Best lambda (per model)
best_base_lambda <- lambda_vals[which.min(rr_base_rmse)]
best_full_lambda <- lambda_vals[which.min(rr_full_rmse)]


# FINAL MODEL TESTING

# Test/train data
train_final <- complete_rows(train)
test_final <- complete_rows(test)

# Baseline model
X_train_base <- model.matrix(
  on_track_rate ~ ., train_final[, c("on_track_rate", base_vars)])[, -1, drop = FALSE]
X_test_base <- model.matrix(
  on_track_rate ~ ., test_final[, c("on_track_rate", base_vars)])[, -1, drop = FALSE]
rr_base <- glmnet(
  X_train_base, train_final$on_track_rate,
  alpha = 0, lambda = best_base_lambda)

base_model <- predict(rr_base, newx = X_test_base)

# Full model
X_train_full <- model.matrix(
  on_track_rate ~ ., train_final[, c("on_track_rate", full_vars)])[, -1, drop = FALSE]
X_test_full <- model.matrix(
  on_track_rate ~ ., test_final[, c("on_track_rate", full_vars)])[, -1, drop = FALSE]
rr_full <- glmnet(
  X_train_full, train_final$on_track_rate,
  alpha = 0, lambda = best_full_lambda)

full_model <- predict(rr_full, newx = X_test_full)

# Calculate test RMSE
test_base_rmse <- sqrt(mean((test_final$on_track_rate - base_model)^2))
test_full_rmse <- sqrt(mean((test_final$on_track_rate - full_model)^2))

# Baseline (2 predictors) vs. Full (6 predictors) model comparison
data.frame(
  Model = c("Baseline", "Full"),
  Best_Lambda = c(best_base_lambda, best_full_lambda),
  Validation_RMSE = c(min(rr_base_rmse), min(rr_full_rmse)),
  Test_RMSE = c(test_base_rmse, test_full_rmse)
)
