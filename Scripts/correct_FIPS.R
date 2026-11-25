### Setup ----

library(rstudioapi)

if (!require("pacman")) install.packages("pacman", repos = "http://cran.us.r-project.org"); library(pacman);
pacman::p_load(yaml, here, dplyr, tidyr, readr, stringr, lubridate, openxlsx, 
               data.table, purrr, tidyverse, readxl, haven, ggplot2, sf, wesanderson)

if (interactive()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}

source('../R/functions.R')

### Set Paths and Load Data ----

config <- yaml::read_yaml("../config.yaml")

before = config$parameters$lead_93
after = config$parameters$lead_07
start = config$parameters$start
end = config$parameters$end

input_dir <- config$paths$input_dir
output_dir <- config$paths$output_dir
path1 <- file.path(output_dir, "unmatched.csv")
path2 <- file.path(input_dir, "national_gcn_1970_1999.txt")
path3 <- file.path(input_dir, "national_gcn_2000_2010.txt")

unmatched <- read.csv(path1)
changes_70_99 <- read_delim(path2, delim = "|", col_types = cols(.default = "c"))
changes_00_10 <- read_delim(path3, delim = "|", col_types = cols(.default = "c"))

### clean changes ----

changes_70_99 <- changes_70_99 %>%
  rename_with(~ str_replace_all(str_to_lower(.x), "[^a-z]+", "_")) %>%
  mutate(
    state_fips   = str_extract(state, "\\d{2}$"),
    eff_date     = mdy(effective_date),
    entity_code  = str_trim(entity_code)
  ) %>%
  filter(!state_fips %in% c("02", "15", "60", "66", "69", "72", "78"))  # AK, HI, territories

changes_00_10 <- changes_00_10 %>%
  rename_with(~ str_replace_all(str_to_lower(.x), "[^a-z]+", "_")) %>%
  mutate(
    state_fips   = state,
    eff_date     = mdy(effective_date),
    entity_code  = str_trim(entity_code)
  ) %>%
  filter(!state_fips %in% c("02", "15", "60", "66", "69", "72", "78"))  # AK, HI, territories

count(changes_70_99, type_of_change, sort = TRUE)

# 2000_2010 changes have entries from <2000, and seems more usable

changes_00_10 <- changes_00_10 %>% #create FIPS codes
  mutate(
    state = str_pad(str_trim(state), 2, "left", "0"),
    # last "-NNN)" at the end of the name
    county_code = str_match(entity_name, "-(\\d{3})\\)\\s*$")[, 2],
    county_fips = if_else(!is.na(county_code), paste0(state, county_code), NA_character_)
  )

# how many rows parsed, and which didn't
changes_00_10 %>% summarise(n = n(), parsed = sum(!is.na(county_fips)))
changes_00_10 %>% filter(is.na(county_fips)) %>% count(type_of_change, sort = TRUE)

view <- changes_00_10 %>% 
  filter(is.na(county_fips)) 

changes_county <- changes_00_10 %>%
  filter(is.na(county_code), type_of_change == "FIPS Code Change" | type_of_change == "Name Change, FIPS Code Change")

# match

changes_00_10 <- changes_00_10 %>%
  mutate(entity_code = str_pad(str_trim(entity_code), 5, "left", "0"))

entity_county <- changes_00_10 %>%
  filter(!is.na(county_fips)) %>%
  distinct(state, entity_code, county_fips)
entity_county %>% count(state, entity_code) %>% filter(n > 1)
