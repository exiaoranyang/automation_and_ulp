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
path3 <- file.path(input_dir, "stateabrv_to_fips")
path4 <- file.path(input_dir, "2022-NAICS-to-SIC-Crosswalk.xlsx")
path5 <- file.path(input_dir, "l_county_matched.csv")
path6 <- file.path(output_dir, "zipfipcz_crosswalk.csv")

cats <- read_csv(path1, col_names = TRUE)
chips <- read_csv(path2, col_names = TRUE)
state_to_fips <- read.csv(path3, sep="")
dic <- read_excel(path4)
chip_county <- read_csv(path5, col_names = TRUE)
crosswalk <- read_csv(path6, col_names = TRUE)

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

# there are two CHIPS cases with COUNTY = str instead of number

CHIPS_check <- chips %>%
  filter(is.na(suppressWarnings(as.numeric(as.character(county)))) & !is.na(county) | 
           is.na(suppressWarnings(as.numeric(as.character(state)))) & !is.na(state)  ) # drop these cases

chips <- chips %>%
  filter(suppressWarnings(!is.na(as.numeric(county))))

# Filter for CA, Take necessary columns

CA_cats <- cats %>% 
  filter(case_type == "CA") %>%
  select(case_number, case_type, date_filed, date_closed, naics_code, 
         num_employees, num_8a3_discriminatees, dispute_loc_state, dispute_loc_county, dispute_loc_zip) %>%
  rename(
    state = dispute_loc_state,
    county = dispute_loc_county,
    ZCTA = dispute_loc_zip
    ) %>%
  left_join(state_to_fips, by = "state") %>% # Generate FIPS county Codes
  mutate(
    SIC_code = NA,
    state = str_pad(stateFIPS, width = 2, side = "left", pad = "0"),
    county = str_pad(county, width = 3, side = "left", pad = "0"),
    FIPS = paste0(state, county),
    ZCTA = substr(as.character(ZCTA), 1, 5)
    ) %>%
  select(-stateFIPS)

CA_chips <- chips %>% 
  filter(ctype == "CA") %>%
  select(case_number, ctype, file_date, close_date, industry, 
         number_employed, number_discrim, state, county) %>%
  rename(
    case_type = ctype,
    num_employees = number_employed,
    num_8a3_discriminatees = number_discrim,
    SIC_code = industry,
    date_filed = file_date,
    date_closed = close_date
  ) %>%
  mutate(
    ZCTA = NA,
    naics_code = NA,
    state = as.numeric(state),
    county = as.numeric(county)
         ) # Generate FIPS county Codes

# merge for chips county, then adjust to FIPS code

CA_chips_FIPS <- CA_chips %>%
  left_join(chip_county %>%
              select(numeric_state_code, county_number, county_name, alpha_state_code), 
            by = join_by(state == numeric_state_code, county == county_number)
            , multiple = "first")

all(str_detect(crosswalk$`County Name`, "County"))

crosswalk <- crosswalk %>%
  distinct(FIPS, .keep_all = TRUE) %>%
  mutate(
    county_name = str_to_upper(`County Name`),
    county_name = str_remove_all(county_name, "\\b(PARISH|COUNTY|BOROUGH|CITY|CENSUS AREA)\\b|[.]"),
    county_name = str_squish(county_name),
    stateFIPS = as.integer(substr(FIPS, 1, 2))
  )
  

CA_chips_FIPS <- CA_chips_FIPS %>%
  filter(!is.na(county_name)) %>%
  left_join(state_to_fips, by = join_by(alpha_state_code == state)) %>%
  left_join(crosswalk %>% 
            select(FIPS, stateFIPS, county_name), by = join_by(stateFIPS, county_name), multiple = "first")

na.check <- CA_chips_FIPS %>%
  filter(is.na(FIPS)) %>%
  distinct(county_name, .keep_all = TRUE) # check and make manual adjustments

### Sanity Check: How many NA geographic entries? ----

sum(stringr::str_detect(CA_cats$FIPS, "NA"), na.rm = TRUE)
sum(is.na(CA_chips_FIPS$FIPS))

# we can remove entries that have no FIPS AND is missing ZCTA
CA_cats <- CA_cats %>%
  filter(!(stringr::str_detect(CA_cats$FIPS, "NA") & is.na(ZCTA))) %>%
  mutate(state = as.numeric(state),
         county = as.numeric(county))
CA_chips_FIPS <- CA_chips_FIPS %>%
  filter(!is.na(FIPS)) %>%
  select(-c(county_name, alpha_state_code, stateFIPS))

# Stack and clean

master_case <- bind_rows(CA_cats, CA_chips_FIPS)

master_case <- master_case %>%
  relocate(ZCTA, FIPS, .after = case_number) %>%
  arrange(date_filed)

#TODO: Check dic : naics -> sic code crosswalk

# Export

output_csv_path <- file.path(output_dir, "stacked_cases.csv")
fwrite(master_case, output_csv_path)

