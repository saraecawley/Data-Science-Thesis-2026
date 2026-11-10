# File: 03_tidied_race_pred.R
# Purpose: Build one row per SY with Simpson's Index
# Input: data/raw/race_ethnicity/ (one file per SY)
# Output: data/tidied/pred_race_tidied.csv

library(here)
library(readxl)
library(dplyr)

# File name -> school year
race_files <- tibble(
  file = c("fy15_racial_ethnic_survey.xls",
           "fy16_student_racial_ethnic_report_20151023.xls",
           "demographics_racialethnic_2017 (1).xls",
           "demographics_racialethnic_2018.xls",
           "demographics_racialethnic_2019.xls",
           "demographics_racialethnic_2021_v10072020.xls",
           "demographics_racialethnic_2022_v10272021.xls",
           "demographics_racialethnic_20thday_2023 (1).xlsx",
           "demographics_racialethnic_20thday_sy2024_finalv2.xlsx"),
  school_year = c("SY 2014-15", "SY 2015-16", "SY 2016-17", "SY 2017-18", "SY 2018-19",
                  "SY 2020-21", "SY 2021-22", "SY 2022-23", "SY 2023-24")
)

# Read one SY file -> compute each school's Simpson index
read_race <- function(file, school_year) {
  path <- here("data", "raw", "race_ethnicity", file)
  
  # Pulling school-level sheet
  school_sheet <- grep("Schools|Units", excel_sheets(path), value = TRUE)
  raw <- read_excel(path, sheet = school_sheet, col_names = FALSE, col_types = "text")
  
  # Col labels are always on row containing "School ID"
  header  <- which(rowSums(raw == "School ID", na.rm = TRUE) > 0)[1]
  labels  <- unlist(raw[header, ])
  measure <- unlist(raw[header - 1, ])
  col_id <- which(labels == "School ID")
  # Pct scale differs across years -> using counts to calculate pct
  num <- which(labels == "No")
  
  # Layout check
  stopifnot(length(num) == 9, grepl("Available", measure[num[9]]))
  
  # Keep only school rows
  body   <- raw[grepl("^[0-9]+$", raw[[col_id]]), ]
  counts <- sapply(body[num[1:8]], as.numeric)
  
  # Simpson's index = sum of squared racial group shares
  tibble(school_id = body[[col_id]], school_year = school_year,
         simpson_index = rowSums((counts / rowSums(counts))^2))
}

# Run for each SY file and stack tables
pred_race <- bind_rows(Map(read_race, race_files$file, race_files$school_year))
write.csv(pred_race, here("data", "tidied", "pred_race_tidied.csv"), row.names = FALSE)
