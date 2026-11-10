### Setup ----

library(rstudioapi)

if (!require("pacman")) install.packages("pacman", repos = "http://cran.us.r-project.org"); library(pacman);
pacman::p_load(yaml, here, dplyr, tidyr, readr, stringr, lubridate, openxlsx, data.table, purrr, tidyverse, readxl, haven)

if (interactive()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}

### Set Paths and Load Data ----

config <- yaml::read_yaml("../config.yaml")

input_dir <- config$paths$input_dir
output_dir <- config$paths$output_dir
path1 <- file.path(input_dir, "c_case.csv")
path2 <- file.path(input_dir, "c_master.csv")

cats <- read_csv(path1, col_names = TRUE)
chips <- read_csv(path2, col_names = TRUE)

### Clean Data ----

cats <- cats %>%
  mutate(across(c(date_filed, date_closed, disposition_due, 
                  investigation_complete, disposition_date), ymd))
chips <- chips %>%
  mutate(across(c(file_date, close_date, date_last_action), ymd))

# Exploration: is case_number a unique identifier? Compare overlapping years: 1999, 2000

length(unique(chips$case_number))  # no duplicate case entries
length(unique(cats$c_case_number)) # has duplicate case entries

cats <- cats %>%
  distinct(c_case_number, .keep_all = TRUE) %>%
  rename(case_number = c_case_number)

View(chips[chips$close_date >= as.Date("1999-01-01"),])
check <- merge(chips, cats, by = "case_number", all = FALSE) # 0 matching observations -> good to stack

### Stack Data ----




