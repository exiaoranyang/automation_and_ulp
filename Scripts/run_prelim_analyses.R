### Setup ----

library(rstudioapi)

if (!require("pacman")) install.packages("pacman", repos = "http://cran.us.r-project.org"); library(pacman);
pacman::p_load(yaml, here, dplyr, tidyr, readr, stringr, lubridate, openxlsx, 
               data.table, purrr, tidyverse, readxl, haven, ggplot2, sf, wesanderson, scales, fixest, psych, knitr)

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
path6 <- file.path(input_dir, "ar2019/covariates_1990.dta")

arcov <- read_dta(path6)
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

p1 <- ggplot(cz_map) +
  geom_sf(aes(fill = diffcase)) +
  scale_fill_gradientn(
    colours = c("#b2182b", "#f4a582", "#f7f7f7", "#92c5de", "#2166ac"),
    values = scales::rescale(c(-2, -0.5, 0, 0.25, 0.5)),
    limits = c(-2, 0.5),
    breaks = c(-2, -0.5, 0, 0.5),
    name = "Log Difference ULP Cases"
  ) +
  theme_minimal()

png("log_diff.png", width = 8, height = 6, units = "in", res = 300)
print(p1)
dev.off()

p2 <- ggplot(cz_expo) +
  geom_sf(aes(fill = expof_b80_euro5_qo93_07)) +
  scale_fill_gradientn(
    colours = c("#b2182b", "#f4a582", "#f7f7f7", "#92c5de", "#2166ac"),
    values = scales::rescale(c(0, 0.7, 1.3, 3, 7)),
    limits = c(0, 7),
    breaks = c(0, 0.7, 1.3, 7),
    name = "Automation Exposure"
  ) +
  theme_minimal()

png("expo.png", width = 8, height = 6, units = "in", res = 300)
print(p2)
dev.off()

### Regression setup ----

ld <- czone_exposure %>%
  left_join(arcov %>%
              select(-c(statefip, state, region, division, name_czone)), by = "czone") %>%
  left_join(cz_map %>% 
              select(czone, case_p1000.x, diffcase), by = "czone") %>%
  rename(
    exposure_robots = expof_us_adj04_07,
    exposure_robots.iv = expof_euro5_qo93_07,
    base_ulp = case_p1000.x,
    d_ulp = diffcase
         )

# Control sets
demographics   <- c("ipums_female_1990", "ipums_somecollege_1990", "ipums_college_1990", "ipums_masters_1990",
                    "ipums_black_1990", "ipums_asian_1990",
                    "ipums_hispanic_1990", "ipums_orace_1990", "ipums_above65_1990")
industry_shares <- c("ind_share_manufacturing_1990", "ind_share_manufacturing_f_1990", "ind_share_light_manuf_1990")
other_shocks   <- c("chinashock_iv_90_07", "expo_share_occ_routine_1990")

m1_ld <- feols(
  make_fml("d_ulp", "exposure_robots",
           c("base_ulp", demographics),
           fe = "division"),                 # region fixed effects
  data    = ld,
  weights = ~ ipums_pop_1990,
  cluster = ~ statefip
)

m2_ld <- feols(
  make_fml("d_ulp", "exposure_robots.iv",
           c("base_ulp", demographics),
           fe = "division"),                 # region fixed effects
  data    = ld,
  weights = ~ ipums_pop_1990,
  cluster = ~ statefip
)

m3_ld <- feols(
  make_fml("d_ulp", "exposure_robots",
           c("base_ulp", demographics, industry_shares, other_shocks),
           fe = "division"),                 # region fixed effects
  data    = ld,
  weights = ~ ipums_pop_1990,
  cluster = ~ statefip
)

m4_ld <- feols(
  make_fml("d_ulp", "exposure_robots.iv",
           c("base_ulp", demographics, industry_shares, other_shocks),
           fe = "division"),                 # region fixed effects
  data    = ld,
  weights = ~ ipums_pop_1990,
  cluster = ~ statefip
)

etable(m1_ld, m2_ld, m3_ld, m4_ld,
       group = list(
         "Demographic controls" = "ipums_female_1990|ipums_somecollege_1990|
         |ipums_college_1990|ipums_masters_1990|ipums_black_1990|ipums_asian_1990|
         |ipums_hispanic_1990|ipums_orace_1990|ipums_above65_1990",
         "Industry Controls" = "ind_share_manufacturing_1990|ind_share_manufacturing_f_1990|ind_share_light_manuf_1990"
         ),
       file = "regression_table.tex", 
       replace = TRUE)

### create summary statistics ----

sum <- as.data.frame(psych::describe(ld[, 
        c("d_ulp", "base_ulp", "exposure_robots","exposure_robots.iv",industry_shares)]))[,
                              c("n", "mean", "sd", "median","max","min","range","skew","kurtosis")]

tex_code <- kable(
  sum,
  format = "latex",
  booktabs = TRUE,
  digits = 2,
  caption = "Descriptive Statistics"
)

writeLines(as.character(tex_code), "describe_table.tex")
