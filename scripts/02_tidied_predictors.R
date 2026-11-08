# File: 02_tidied_predictors.R
# Purpose: Build one row per school per SY with % economically disadvantaged, 
# % w/ disability, % EL, and total school enrollment
# Input: data/raw/li_el_iep/ (one file per SY)
# Output: data/tidied/predictors_tidied.csv

library(here)
library(readxl)
library(dplyr)

# Mapping file name -> school year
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

# Read one SY file: find columns by header text (structure/content differs across SYs)
read_li_el_iep <- function(file, school_year) {
  path <- here("data", "raw", "lowincome_el_iep", file)
  
  # Identifying school-level sheet
  school_sheet <- grep("Schools", excel_sheets(path), value = TRUE)
  raw <- read_excel(path, sheet = school_sheet, col_names = FALSE, col_types = "text")
  
  # Column labels sit on the row containing "School ID" (row 2 in most years, row 3 in 2024)
  header <- which(rowSums(raw == "School ID", na.rm = TRUE) > 0)[1]
  labels  <- unlist(raw[header, ])       # column labels (School ID, Total, N, %, ...)
  measure <- unlist(raw[header - 1, ])   # the row above, naming each measure
  
  # Find columns by label
  col_id    <- which(labels == "School ID")
  col_name  <- which(labels == "School Name")
  col_net   <- which(labels %in% c("Network", "Networks"))
  col_total <- which(labels == "Total")
  pct       <- which(labels == "%")   # the three % columns, in order: EL, SpED, economic
  
  # Stop with an error if the layout is not what we expect
  stopifnot(length(pct) == 3,
            measure[pct[1] - 1] %in% c("Bilingual", "State English Learners"),
            measure[pct[2] - 1] %in% c("SpED", "Diverse Learners"))
  
  body <- raw[-(1:header), ]   # drop everything down to and including the label row
  
  tibble(school_id = body[[col_id]], school_name = body[[col_name]],
         network = body[[col_net]], enrollment = body[[col_total]],
         pct_el = body[[pct[1]]], pct_sped = body[[pct[2]]],
         pct_econ_disadv = body[[pct[3]]]) |>
    filter(grepl("^[0-9]+$", school_id)) |>   # keep only rows with a numeric school ID
    mutate(school_year = school_year,
           across(c(enrollment, pct_el, pct_sped, pct_econ_disadv), as.numeric))
}

# Run it once per row of the lookup table and stack the years
predictors_el <- bind_rows(Map(read_li_el_iep, li_el_iep_files$file, li_el_iep_files$school_year))