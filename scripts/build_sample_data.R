#!/usr/bin/env Rscript
# Generates realistic bundled LAUS and ACS snapshots for offline-first swirl lessons.
# Schema matches BLSloadR::get_laus() and tidycensus::get_acs() output.

suppressPackageStartupMessages({
  library(tibble)
  library(dplyr)
})

set.seed(2024)

# 20 Ohio counties spanning large metros, mid-sized metros, and rural counties
counties <- tibble(
  fips = c(
    "39049", "39035", "39061", "39153", "39113",
    "39095", "39017", "39151", "39093", "39041",
    "39165", "39099", "39085", "39025", "39089",
    "39009", "39145", "39105", "39001", "39111"
  ),
  county_short = c(
    "Franklin County", "Cuyahoga County", "Hamilton County", "Summit County", "Montgomery County",
    "Lucas County", "Butler County", "Stark County", "Lorain County", "Delaware County",
    "Warren County", "Mahoning County", "Lake County", "Clermont County", "Licking County",
    "Athens County", "Scioto County", "Meigs County", "Adams County", "Monroe County"
  ),
  base_lf = c(
    715000, 610000, 425000, 272000, 255000,
    210000, 196000, 185000, 152000, 122000,
    126000, 102000, 124000, 108000, 94000,
    27500, 29000, 9100, 10800, 5600
  ),
  base_ur = c(
    0.036, 0.047, 0.039, 0.044, 0.045,
    0.052, 0.038, 0.046, 0.050, 0.030,
    0.034, 0.054, 0.041, 0.038, 0.039,
    0.056, 0.063, 0.068, 0.065, 0.071
  ),
  median_income = c(
    71800, 60200, 68400, 66100, 61500,
    57400, 77200, 64300, 67800, 124600,
    104200, 55800, 74900, 79500, 76400,
    47200, 49600, 48900, 46800, 52400
  ),
  income_moe = c(
    1100, 950, 1250, 1300, 1180,
    1400, 1650, 1200, 1550, 2400,
    2100, 1450, 1750, 1900, 1800,
    2200, 2100, 2600, 2500, 2800
  )
)

# Mild seasonal pattern across 2024 months M01-M12
seasonal_adj <- c(
  0.004, 0.003, 0.001, -0.002, -0.002, 0.002,
  0.003, 0.000, -0.003, -0.003, -0.001, 0.000
)

months_tbl <- tibble(
  month_num = 1:12,
  period = sprintf("M%02d", 1:12),
  date = as.Date(sprintf("2024-%02d-01", 1:12)),
  seas_delta = seasonal_adj
)

# --- Lesson 1: Clean tidy county LAUS snapshot (20 counties x 12 months) ---
laus_sample <- tidyr::crossing(counties, months_tbl) |>
  mutate(
    area_name = paste0(county_short, ", OH"),
    year = 2024L,
    labor_force = as.integer(round(base_lf * (1 + rnorm(n(), 0, 0.004)))),
    unemployment_rate = round(pmax(0.020, base_ur + seas_delta + rnorm(n(), 0, 0.0015)), 4),
    unemployed = as.integer(round(labor_force * unemployment_rate)),
    employed = labor_force - unemployed,
    unemployment_rate = round(unemployed / labor_force, 4)
  ) |>
  select(area_name, fips, year, period, labor_force, employed, unemployed, unemployment_rate) |>
  arrange(fips, period)

dir.create("01_R_Basics_and_First_ETL/data", recursive = TRUE, showWarnings = FALSE)
saveRDS(laus_sample, "01_R_Basics_and_First_ETL/data/laus_sample.rds")

# --- Lesson 2: BLSloadR::get_laus("OH") schema fallback (long format with area_code) ---
laus_latest <- laus_sample |>
  filter(period %in% c("M10", "M11", "M12")) |>
  mutate(
    area_code = paste0("CN", fips, "00000000"),
    area_text = area_name,
    area_type_code = "F",
    seasonal = "U",
    date = as.Date(paste0(year, "-", substr(period, 2, 3), "-01"))
  )

laus_fallback <- bind_rows(
  laus_latest |>
    transmute(
      series_id = paste0("LAU", area_code, "03"),
      year, period,
      value = unemployment_rate,
      date, area_code, area_text, area_type_code,
      measure_code = "03",
      measure_text = "unemployment rate",
      seasonal
    ),
  laus_latest |>
    transmute(
      series_id = paste0("LAU", area_code, "06"),
      year, period,
      value = as.numeric(labor_force),
      date, area_code, area_text, area_type_code,
      measure_code = "06",
      measure_text = "labor force",
      seasonal
    )
) |>
  arrange(area_code, period, measure_code)

# --- Lesson 2: tidycensus::get_acs() schema fallback ---
acs_fallback <- counties |>
  transmute(
    GEOID = fips,
    NAME = paste0(county_short, ", Ohio"),
    variable = "B19013_001",
    estimate = as.numeric(median_income),
    moe = as.numeric(income_moe)
  ) |>
  arrange(GEOID)

dir.create("02_Pulling_and_Joining_LMI_Data/data", recursive = TRUE, showWarnings = FALSE)
saveRDS(laus_fallback, "02_Pulling_and_Joining_LMI_Data/data/laus_fallback.rds")
saveRDS(acs_fallback, "02_Pulling_and_Joining_LMI_Data/data/acs_fallback.rds")

cat("Saved:\n")
cat(" - 01_R_Basics_and_First_ETL/data/laus_sample.rds (", nrow(laus_sample), " rows)\n", sep = "")
cat(" - 02_Pulling_and_Joining_LMI_Data/data/laus_fallback.rds (", nrow(laus_fallback), " rows)\n", sep = "")
cat(" - 02_Pulling_and_Joining_LMI_Data/data/acs_fallback.rds (", nrow(acs_fallback), " rows)\n", sep = "")
