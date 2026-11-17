# 02_tidied_predictors.R
# SUMMARY ... 
# (1) build one row per school per SY with % econ disadvantaged, % w/ disability, & % EL
# input: data/raw/lowincome_el_iep/ (one file per SY) -> output: data/tidied/pred_li_el_iep_tidied.csv
# (2) build one row per school per SY with Simpson's Index
# input: data/raw/race_ethnicity/ (one file per SY) -> output: data/tidied/pred_race_tidied.csv

library(here)
library(readxl)
library(dplyr)

# (1) TABLE FOR % LI, EL, & IEP

# File name -> school year
li_el_iep_files <- tibble(
  file = c("demographics_lepsped_2015 (1).xls",
           "lep_sped_frl_report_2016_20151023.xls",
           "demographics_lepsped_2017_10202020.xls",
           "demographics_lepsped_2018_10202020.xls",
           "demographics_lepsped_2019_10202020.xls",
           "demographics_lepsped_2021_v10072020.xls",
           "demographics_lepsped_2022_v10272021.xls",
           "demographics_lepsped_20thday_2023.xlsx",
           "demographics_lepiepfrm_20thday_sy2024_finalv2.xlsx"),
  school_year = c("SY 2014-15", "SY 2015-16", "SY 2016-17", "SY 2017-18", "SY 2018-19",
                  "SY 2020-21", "SY 2021-22", "SY 2022-23", "SY 2023-24")
)

# Read one SY file; locating columns from headers (structure/content differs across SYs)
read_li_el_iep <- function(file, school_year) {
  path <- here("data", "raw", "lowincome_el_iep", file)
  
  # Pulling school-level sheet
  school_sheet <- grep("Schools", excel_sheets(path), value = TRUE)
  raw <- read_excel(path, sheet = school_sheet, col_names = FALSE, col_types = "text")
  
  # Col labels are always on row containing "School ID"
  header <- which(rowSums(raw == "School ID", na.rm = TRUE) > 0)[1]
  labels <- unlist(raw[header, ])
  measure <- unlist(raw[header - 1, ])   
  
  # Assigning col position by labels
  col_id <- which(labels == "School ID")
  col_name <- which(labels == "School Name")
  col_network <- which(labels %in% c("Network", "Networks"))
  col_total <- which(labels == "Total")
  pct <- which(labels == "%")
  
  # Layout check
  stopifnot(length(pct) == 3,
            measure[pct[1] - 1] %in% c("Bilingual", "State English Learners"),
            measure[pct[2] - 1] %in% c("SpED", "Diverse Learners"))
  
  # Create one table per SY
  tibble(school_id = raw[[col_id]], school_name = raw[[col_name]],
         network = raw[[col_network]], total_enrollment = raw[[col_total]],
         pct_eng_learn = raw[[pct[1]]], pct_spec_ed = raw[[pct[2]]],
         pct_econ_disadv = raw[[pct[3]]]) |>
    # Keep only school rows
    filter(grepl("^[0-9]+$", school_id)) |>
    mutate(school_year = school_year,
           across(c(total_enrollment, pct_eng_learn, pct_spec_ed, pct_econ_disadv), as.numeric))
}

# Run for each SY file and stack tables
predictors_li_el_iep <- bind_rows(Map(read_li_el_iep, li_el_iep_files$file, li_el_iep_files$school_year))
write.csv(predictors_li_el_iep, here("data", "tidied", "pred_li_el_iep_tidied.csv"), row.names = FALSE)


# (2) TABLE FOR SIMPSON'S INDEX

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
  header <- which(rowSums(raw == "School ID", na.rm = TRUE) > 0)[1]
  labels <- unlist(raw[header, ])
  measure <- unlist(raw[header - 1, ])
  col_id <- which(labels == "School ID")
  # Pct scale differs across years -> using counts to calculate pct
  num <- which(labels == "No")
  
  # Layout check
  stopifnot(length(num) == 9, grepl("Available", measure[num[9]]))
  
  # Keep only school rows
  body <- raw[grepl("^[0-9]+$", raw[[col_id]]), ]
  counts <- sapply(body[num[1:8]], as.numeric)
  
  # Simpson's index = sum of squared racial group shares
  tibble(school_id = body[[col_id]], school_year = school_year,
         simpson_index = rowSums((counts / rowSums(counts))^2))
}

# Run for each SY file and stack tables
pred_race <- bind_rows(Map(read_race, race_files$file, race_files$school_year))
write.csv(pred_race, here("data", "tidied", "pred_race_tidied.csv"), row.names = FALSE)
