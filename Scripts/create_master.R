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
path1 <- file.path(output_dir, "zipfipcz_crosswalk.csv")
path2 <- file.path(input_dir, "ar2019/czones_exposure_longdif.dta")
path3 <- file.path(input_dir, "ar2019/covariates_1990.dta")
path4 <- file.path(output_dir, "stacked_cases.csv")

crosswalk <- read_csv(path1, col_names = TRUE)
czone_exposure <- read_dta(path2)
covariates <- read_dta(path3)
cases <- read_csv(path4, col_names = TRUE)

### Match cases to CZ ----

sub1 <- cases %>% 
  filter(stringr::str_detect(FIPS, "NA"))

sub2 <- cases %>% 
  filter(!(stringr::str_detect(FIPS, "NA")))

(length(sub1$case_number) + length(sub2$case_number) 
  == length(cases$case_number))*1 #check that it is a clean split

sub1 <- sub1 %>%
  left_join(crosswalk %>%
              select(ZCTA, FIPS, CZ90, `County Name`), by = "ZCTA", multiple = "first")

sub2 <- sub2 %>%
  left_join(crosswalk %>%
              select(FIPS, CZ90, `County Name`), by = "FIPS", multiple = "first")

cases_cz <- bind_rows(sub1, sub2)

### Sanity Checks ----

sum(is.na(cases_cz$CZ90)) # we lose 137876
sum(is.na(cases_cz$CZ90)) / length(cases_cz$case_number) # 22.22% of our data

sum((as.numeric(substr(as.character(cases_cz$FIPS), 1, 2)) > 56)*1,na.rm = TRUE) # 3942 are outside of the 50 states + DC

# exploration -> what is causing us to lose information

sum(is.na(cases_cz$CZ90) & is.na(cases_cz$FIPS))
sum(is.na(cases_cz$CZ90) & is.na(cases_cz$ZCTA) & is.na(cases_cz$FIPS)) # ZCTA should cover if there are missing FIPS

# primary problem is that FIPS codes are not being matched

unmatched <- cases_cz %>% filter(is.na(CZ90)) # 31 are because zip code is not matching

unmatched %>%
  count(FIPS, sort = TRUE) %>%
  mutate(share = n / sum(n), cum_share = cumsum(share)) %>%
  head # top is 04037, cases in 1968 -> which was San Diego, CA. Now 04037 does not exist

sum(unmatched$date_filed <= as.Date(start)-years(before)) # 42092 of these cases are before our timeline

unmatched2 <- unmatched %>%
  filter(date_filed >= as.Date(start)-years(before)) %>%
  filter(date_filed <= as.Date(end))

unmatched2 %>%
  count(FIPS, sort = TRUE) %>%
  mutate(share = n / sum(n), cum_share = cumsum(share)) %>%
  head  

ccz_drop <- cases_cz[!is.na(cases_cz[,"CZ90"]),] # for now, drop these cases

summary <- unmatched %>% 
  group_by(state) %>% 
  summarise(n = n())

output_pathunmatched <- file.path(output_dir, "unmatched.csv")
fwrite(unmatched, output_pathunmatched)
  
### create summary statistics ----

ccz_before <- ccz_drop %>%
  filter(date_filed >= as.Date(start)-years(before) & date_filed <= as.Date(start))

ccz_after <- ccz_drop %>%
  filter(date_filed >= as.Date(end)-years(after) & date_filed <= as.Date(end))

summary_before <- ccz_before %>%
  group_by(CZ90) %>%
  summarise(ccases = n(), mode_naics = get_mode(naics_code), avg_emp = mean(num_employees, na.rm=TRUE)) %>%
  rename(czone = CZ90)

summary_after <- ccz_after %>%
  group_by(CZ90) %>%
  summarise(ccases = n(), mode_naics = get_mode(naics_code), avg_emp = mean(num_employees, na.rm=TRUE)) %>%
  rename(czone = CZ90)

### Export step 1 ----

output_path1 <- file.path(output_dir, "cz_cases_before.csv")
output_path2 <- file.path(output_dir, "cz_cases_after.csv")
fwrite(summary_before, output_path1)
fwrite(summary_after, output_path2)

### merge AR2019 data

covariates <- covariates %>%
  mutate(
    czone = str_pad(czone, width = 5, side = "left", pad = "0")
    )

czone_exposure <- czone_exposure %>%
  mutate(
    czone = str_pad(czone, width = 5, side = "left", pad = "0")
  )

cases_before <- covariates %>%
  left_join(summary_before, by = "czone") %>%
  replace_na(list(ccases = 0)) %>%
  mutate(
    case_p1000 = ccases / (ipums_pop_1990/1000)
      )

cases_after <- covariates %>%
  left_join(summary_after, by = "czone") %>%
  replace_na(list(ccases = 0)) %>%
  mutate(
    case_p1000 = ccases / (ipums_pop_1990/1000)
  )

output_path3 <- file.path(output_dir, "merged_before.csv")
output_path4 <- file.path(output_dir, "merged_after.csv")
fwrite(cases_before, output_path3)
fwrite(cases_after, output_path4) 

