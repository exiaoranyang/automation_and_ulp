### Setup ----

library(rstudioapi)

if (!require("pacman")) install.packages("pacman", repos = "http://cran.us.r-project.org"); library(pacman);
pacman::p_load(RKaggle, yaml, here, dplyr, tidyr, readr, stringr, lubridate, openxlsx, data.table, purrr, tidyverse, readxl)

if (interactive()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}

### Set Paths and Load Data ----

config <- yaml::read_yaml("../config.yaml")

input_dir <- config$paths$input_dir
output_dir <- config$paths$output_dir
path1 <- file.path(input_dir, "nhgis_blk1990_zcta2010/nhgis_blk1990_zcta2010.csv")
path2 <- file.path(input_dir, "commuting zone 1990.xls")

zcta_to_fips <- read_csv(path1, col_names = TRUE)
fips_to_cz <- read_excel(path2, sheet = "CZLMA903")

### Clean ZCTA ----

zcta_to_fips <- zcta_to_fips %>%
  summarise(
    across(c(blk1990ge), first),
    .by = zcta2010ge
  )  

# first 5 digits of blk1990ge gives the county FIP code

zcta_to_fips <- zcta_to_fips %>%
  mutate(
    FIPS = substr(as.character(blk1990ge), 1, 5),
    .keep = "unused") %>%
  rename(ZCTA = zcta2010ge)

### Create Crosswalk ----

fips_to_cz <- fips_to_cz %>%
  rename(FIPS = c("County FIPS Code"))

zipfipcz_crosswalk <- merge(fips_to_cz, zcta_to_fips, by = "FIPS", all = FALSE, all.x = FALSE, all.y = TRUE)

zipfipcz_crosswalk <- zipfipcz_crosswalk %>%
  relocate(ZCTA, .before = 3) %>%
  select(-CZ80)

### Export ----

output_csv_path <- file.path(output_dir, "zipfipcz_crosswalk.csv")
fwrite(zipfipcz_crosswalk, output_csv_path)
