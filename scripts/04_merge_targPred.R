# File: 04_merge_targPred.R
# Purpose: Join target + predictors into one table
# Input: data/tidied/targetFOT_tidied.csv, pred_li_el_iep_tidied.csv, 
# pred_race_tidied.csv, school_types.csv
# Output: data/tidied/merged_targPred_tidied.csv

library(here)
library(dplyr)

targetFOT <- read.csv(here("data", "tidied", "targetFOT_tidied.csv"))
pred_li <- read.csv(here("data", "tidied", "pred_li_el_iep_tidied.csv"))
pred_race <- read.csv(here("data", "tidied", "pred_race_tidied.csv"))
school_types <- read.csv(here("data", "raw", "school_type.csv"))

# Merge the three tables (starting from target so only schools w/ FOT rates are kept)
merged_targPred <- targetFOT |>
  left_join(select(pred_li, -school_name), by = c("school_id", "school_year")) |>
  left_join(pred_race, by = c("school_id", "school_year")) |>
  left_join(select(school_types, -school_name), by = "school_id")
write.csv(merged_targPred, here("data", "tidied", "merged_targPred_tidied.csv"), row.names = FALSE)