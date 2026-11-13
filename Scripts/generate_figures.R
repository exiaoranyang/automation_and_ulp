### Setup ----

library(rstudioapi)

if (!require("pacman")) install.packages("pacman", repos = "http://cran.us.r-project.org"); library(pacman);
pacman::p_load(yaml, here, dplyr, tidyr, readr, stringr, lubridate, openxlsx, 
               data.table, purrr, tidyverse, readxl, haven, ggplot2, sf, wesanderson, scales)

if (interactive()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}

source('../R/functions.R')

### Set Paths and Load Data ----

config <- yaml::read_yaml("../config.yaml")

input_dir <- config$paths$input_dir
output_dir <- config$paths$output_dir
path1 <- file.path(input_dir, "ar2019/czones_exposure_longdif.dta")
path2 <- file.path(output_dir, "merged_before.csv")
path3 <- file.path(output_dir, "merged_after.csv")
path4 <- file.path(input_dir, "geo_cz1990/cz1990_coords.dta")
path5 <- file.path(input_dir, "geo_cz1990/cz1990_database.dta")

czone_exposure <- read_dta(path1)
covariates_before <- read_csv(path2, col_names = TRUE)
covariates_after <- read_csv(path3, col_names = TRUE)

coords <- read_dta(path4)
db     <- read_dta(path5)

### create map figures ----

# set up

covariates_before <- covariates_before %>%
  mutate(czone = as.numeric(czone))

covariates_after <- covariates_after %>%
  mutate(czone = as.numeric(czone))

czone_exposure <- czone_exposure %>%
  mutate(czone = as.numeric(czone))

cz_sf <- coords %>%
  mutate(ring = cumsum(is.na(`_X`))) %>%
  filter(!is.na(`_X`), !is.na(`_Y`)) %>%
  st_as_sf(coords = c("_X", "_Y")) %>%
  group_by(`_ID`, ring) %>%
  summarise(do_union = FALSE, .groups = "drop_last") %>%
  st_cast("POLYGON") %>%
  summarise(geometry = st_union(geometry), .groups = "drop") %>%
  left_join(db, by = c("_ID" = "id")) %>%
  rename(czone = cz)

cz_map <- cz_sf %>%
  left_join(covariates_before %>%
              select(czone, case_p1000), by = "czone") %>%
  left_join(covariates_after %>%
              select(czone, case_p1000), by = "czone") %>%
  mutate(diffcase = log1p(case_p1000.y) - log1p(case_p1000.x))

cz_expo <- cz_sf %>%
  left_join(czone_exposure %>%
              select(czone, expof_b80_euro5_qo93_07), by = "czone")

# generate

ggplot(cz_map) +
  geom_sf(aes(fill = diffcase)) +
  scale_fill_gradientn(
    colours = c("#b2182b", "#f4a582", "#f7f7f7", "#92c5de", "#2166ac"),
    values = rescale(c(-4, -1, 0, 0.5, 1)),
    limits = c(-4, 1),
    breaks = c(-4, -2, 0, 1),
    name = "Log Difference"
  ) +
  theme_minimal()

ggplot(cz_expo) +
  geom_sf(aes(fill = expof_b80_euro5_qo93_07)) +
  scale_fill_gradientn(
    colours = c("#b2182b", "#f4a582", "#f7f7f7", "#92c5de", "#2166ac"),
    values = rescale(c(0, 0.5, 1, 3, 7)),
    limits = c(0, 7),
    breaks = c(0, 1, 3, 7),
    name = "Automation Exposure"
  ) +
  theme_minimal()

