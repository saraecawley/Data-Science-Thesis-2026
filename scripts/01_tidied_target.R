# File: 01_tidied_target.R
# Purpose: import raw SY2014-15 to SY2023-24 (note: no data for SY2019-2020)
# Input: data/raw/metrics_9ot_schoollevel.xlsx
# Output: data/tidied/targetFOT_tidied.csv

library(here)
library(readxl)
library(dplyr)
library(tidyr)

# Read the data sheet of the raw FOT file
targetFOT_raw <- read_excel(
  here("data", "raw", "metrics_9ot_schoollevel.xlsx"),
  sheet = "9OT - School Level"
  )

# Columns: ID, school name, FOT per SY, and student count per SY
sy <- c("SY 2014-15", "SY 2015-16", "SY 2016-17", "SY 2017-18", "SY 2018-19",
        "SY 2020-21", "SY 2021-22", "SY 2022-23", "SY 2023-24")
names(targetFOT_raw) <- c("school_id", "school_name",
                          paste0(c("rate_", "n_"), rep(sy, each = 2)))
targetFOT_raw <- slice(targetFOT_raw, -1)

# Reshape wide to long: one row per school per year
rates <- targetFOT_raw |>
  select(school_id, school_name, starts_with("rate_")) |>
  pivot_longer(starts_with("rate_"), names_prefix = "rate_",
               names_to = "school_year", values_to = "on_track_rate")

counts <- targetFOT_raw |>
  select(school_id, starts_with("n_")) |>
  pivot_longer(starts_with("n_"), names_prefix = "n_",
               names_to = "school_year", values_to = "n_9th_graders")

# Join rates and counts; convert text to numbers 
targetFOT_long <- left_join(rates, counts, by = c("school_id", "school_year")) |>
  mutate(on_track_rate = as.numeric(on_track_rate),
         n_9th_graders = as.numeric(n_9th_graders))

# Keep SYs with a reported FOT rate for tidied target dataset
targetFOT_tidied <- filter(targetFOT_long, !is.na(on_track_rate))
write.csv(targetFOT_tidied, here("data", "tidied", "targetFOT_tidied.csv"), row.names = FALSE)

# FOR METHODS: row counts
nrow(targetFOT_long)
nrow(targetFOT_tidied)
