# 04_model_setup.R
# SUMMARY ... setup for all 3 models (ridge, random forest, and xgboost)
# input: data/tidied/merged_targPred_tidied.csv

library(here)
library(dplyr)
seed <- 3030
set.seed(seed)

merged_targPred <- read.csv(here("data", "tidied", "merged_targPred_tidied.csv"))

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

# Final test/train samples (no NA values)
train_final <- complete_rows(train)
test_final <- complete_rows(test)

# Expanding window validation
train_yrs <- sort(unique(train$school_year))
# For runs WITHOUT NA values
tv_folds <- lapply(3:(length(train_yrs)-1), function(k) {
  list(
    train = complete_rows(filter(train, school_year %in% train_yrs[1:k])),
    validate = complete_rows(filter(train, school_year == train_yrs[k+1])))})
# For XGBoost runs WITH NA values
tv_folds_na <- lapply(3:(length(train_yrs)-1), function(k) {
  list(
    train = filter(train, school_year %in% train_yrs[1:k]),
    validate = filter(train, school_year == train_yrs[k+1]))})

# RMSE
rmse <- function(y, p) sqrt(mean((y - p)^2))