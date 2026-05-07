
################################################################################
# 0. SETUP AND HELPER FUNCTIONS
################################################################################

# Set working directory
setwd("~/OneDrive/Dissertation_Data")

# Load required packages
library(dplyr)
library(tidyr)
library(ggplot2)
library(readxl)
library(readr)
library(stringr)
library(lubridate)
library(countrycode)
library(fixest)
library(modelsummary)
library(xtable)
library(patchwork)

# Set constants
MAX_YEAR              <- 2025
MIN_MONTHS_PER_YEAR   <- 10
MIN_DAILY_OBS_PER_YR  <- 100
MIN_YEARS_PER_COUNTRY <- 7

# Helper functions
# Replace World Bank ".." missing code with NA
clean_dots <- function(df) {
  df %>%
    mutate(across(everything(), ~ na_if(as.character(.x), "..")))
}

# Pivot World Bank year columns to long format
pivot_wb_years <- function(df, value_name = "value") {
  df %>%
    pivot_longer(
      cols      = matches("^\\d{4} \\[YR\\d{4}\\]$"),
      names_to  = "year_raw",
      values_to = "value_raw"
    ) %>%
    mutate(
      year            = as.integer(str_extract(year_raw, "^\\d{4}")),
      !!value_name   := parse_number(value_raw)
    ) %>%
    filter(!is.na(year), year <= MAX_YEAR) %>%
    select(-year_raw, -value_raw)
}

# Build fixed effects formula
make_fe_formula <- function(dep, rhs, fe = "borrower_iso3 + year") {
  as.formula(
    paste0(dep, " ~ ", paste(rhs, collapse = " + "), " | ", fe)
  )
}

# Build OLS formula
make_ols_formula <- function(dep, rhs) {
  as.formula(
    paste0(dep, " ~ ", paste(rhs, collapse = " + "))
  )
}


################################################################################
# 1. BILATERAL DEBT DATA (INDEPENDENT VARIABLE)
################################################################################

# Baseline Paris Club members (members throughout the sample)
paris_club_always <- c(
  "Australia", "Austria", "Belgium", "Canada", "Denmark", "Finland",
  "France", "Germany, Fed. Rep. of", "Ireland", "Italy", "Japan",
  "Netherlands", "Norway", "Spain", "Sweden", "Switzerland",
  "United Kingdom", "United States",
  "Russian Federation"
)

# Load bilateral debt stock
bilateral_raw <- read.csv(
  "Bilateral_Debt_Dataset.csv",
  stringsAsFactors = FALSE,
  check.names      = FALSE
) %>%
  clean_dots() %>%
  pivot_wb_years("debt_usd") %>%
  filter(!is.na(debt_usd)) %>%
  mutate(debt_usd = pmax(debt_usd, 0)) %>%
  rename(
    borrower      = `Country Name`,
    borrower_iso3 = `Country Code`,
    creditor      = `Counterpart-Area Name`,
    creditor_code = `Counterpart-Area Code`,
    series_name   = `Series Name`,
    series_code   = `Series Code`
  ) %>%
  filter(!creditor %in% c("World", "Multiple Lenders"))

# Define creditor groups (time-varying Paris Club membership where applicable)
bilateral_raw <- bilateral_raw %>%
  mutate(
    is_paris_club = case_when(
      creditor %in% paris_club_always                  ~ TRUE,
      creditor == "Israel"              & year >= 2014 ~ TRUE,
      creditor == "Brazil"              & year >= 2016 ~ TRUE,
      creditor == "Korea, Republic of"  & year >= 2016 ~ TRUE,
      TRUE                                             ~ FALSE
    ),
    is_china      = creditor == "China",
    is_saudi      = creditor == "Saudi Arabia",
    is_kuwait     = creditor == "Kuwait",
    is_uae        = creditor == "United Arab Emirates",
    is_india      = creditor == "India",
    is_venezuela  = creditor == "Venezuela, Republic Bolivarian",
    is_korea      = creditor == "Korea, Republic of",
    is_portugal   = creditor == "Portugal",
    is_azerbaijan = creditor == "Azerbaijan",
    is_brazil     = creditor == "Brazil"
  )

# Aggregate to borrower-year level
debt_by_borrower_year <- bilateral_raw %>%
  group_by(borrower, borrower_iso3, year) %>%
  summarise(
    bilateral_total = sum(debt_usd,                                 na.rm = TRUE),
    paris_club_amt  = sum(debt_usd[is_paris_club],                  na.rm = TRUE),
    non_paris_amt   = sum(debt_usd[!is_paris_club],                 na.rm = TRUE),
    china_amt       = sum(debt_usd[is_china],                       na.rm = TRUE),
    saudi_amt       = sum(debt_usd[is_saudi],                       na.rm = TRUE),
    kuwait_amt      = sum(debt_usd[is_kuwait],                      na.rm = TRUE),
    uae_amt         = sum(debt_usd[is_uae],                         na.rm = TRUE),
    india_amt       = sum(debt_usd[is_india],                       na.rm = TRUE),
    brazil_amt      = sum(debt_usd[is_brazil    & !is_paris_club],  na.rm = TRUE),
    korea_amt       = sum(debt_usd[is_korea     & !is_paris_club],  na.rm = TRUE),
    portugal_amt    = sum(debt_usd[is_portugal],                    na.rm = TRUE),
    azerbaijan_amt  = sum(debt_usd[is_azerbaijan],                  na.rm = TRUE),
    venezuela_amt   = sum(debt_usd[is_venezuela],                   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    bilateral_total  = if_else(bilateral_total > 0, bilateral_total, NA_real_),
    paris_club_share = paris_club_amt / bilateral_total,
    non_paris_share  = non_paris_amt  / bilateral_total,
    china_share      = china_amt      / bilateral_total,
    saudi_share      = saudi_amt      / bilateral_total,
    kuwait_share     = kuwait_amt     / bilateral_total,
    uae_share        = uae_amt        / bilateral_total,
    india_share      = india_amt      / bilateral_total,
    brazil_share     = brazil_amt     / bilateral_total,
    korea_share      = korea_amt      / bilateral_total,
    portugal_share   = portugal_amt   / bilateral_total,
    azerbaijan_share = azerbaijan_amt / bilateral_total,
    venezuela_share  = venezuela_amt  / bilateral_total
  )

# Consistency check: Paris Club + non-Paris Club = total
stopifnot(
  debt_by_borrower_year %>%
    transmute(diff = bilateral_total - (paris_club_amt + non_paris_amt)) %>%
    summarise(max_abs = max(abs(diff), na.rm = TRUE)) %>%
    pull(max_abs) < 1e-4
)

# Create Non-Paris creditor count and concentration measures
nonparis_creditor_counts <- bilateral_raw %>%
  filter(!is_paris_club) %>%
  group_by(borrower_iso3, borrower, year, creditor) %>%
  summarise(creditor_amt = sum(debt_usd, na.rm = TRUE), .groups = "drop") %>%
  group_by(borrower_iso3, borrower, year) %>%
  mutate(
    total_nonparis = sum(creditor_amt, na.rm = TRUE),
    creditor_share = if_else(total_nonparis > 0,
                             creditor_amt / total_nonparis, 0)
  ) %>%
  summarise(
    n_nonparis_creditors       = sum(creditor_amt > 0,       na.rm = TRUE),
    n_nonparis_creditors_1pct  = sum(creditor_share >= 0.01, na.rm = TRUE),
    n_nonparis_creditors_5pct  = sum(creditor_share >= 0.05, na.rm = TRUE),
    n_nonparis_creditors_10pct = sum(creditor_share >= 0.10, na.rm = TRUE),
    hhi_nonparis_raw           = sum(creditor_share^2,       na.rm = TRUE),
    hhi_nonparis               = if_else(hhi_nonparis_raw > 0,
                                         hhi_nonparis_raw, NA_real_),
    effective_n_creditors      = if_else(hhi_nonparis_raw > 0,
                                         1 / hhi_nonparis_raw, NA_real_),
    .groups = "drop"
  ) %>%
  select(-hhi_nonparis_raw)

# Merge creditor counts into borrower-year panel
debt_by_borrower_year <- debt_by_borrower_year %>%
  left_join(nonparis_creditor_counts,
            by = c("borrower_iso3", "borrower", "year")) %>%
  mutate(
    across(starts_with("n_nonparis_creditors"), ~ coalesce(.x, 0L)),
    across(starts_with("n_creditors_"),         ~ coalesce(.x, 0L))
  )


################################################################################
# 2. CONTROLS
################################################################################

# Load and clean macroeconomic controls data
macro_controls <- read.csv(
  "Controls_1_Dataset.csv",
  stringsAsFactors = FALSE,
  check.names      = FALSE
) %>%
  clean_dots() %>%
  mutate(`Series Name` = trimws(`Series Name`)) %>%
  filter(`Series Name` %in% c(
    "External debt stocks (% of GNI)",
    "Total reserves (% of total external debt)",
    "Current account balance (% of GDP)",
    "GDP growth (annual %)",
    "Inflation, consumer prices (annual %)",
    "Total debt service (% of GNI)"
  )) %>%
  pivot_wb_years("value") %>%
  rename(
    borrower_iso3 = `Country Code`,
    series_name   = `Series Name`
  ) %>%
  select(borrower_iso3, year, series_name, value) %>%
  filter(!is.na(series_name), series_name != "") %>%
  pivot_wider(
    names_from  = series_name,
    values_from = value,
    values_fn   = ~ mean(.x, na.rm = TRUE)
  ) %>%
  rename(
    ext_debt_gni     = `External debt stocks (% of GNI)`,
    gdp_growth       = `GDP growth (annual %)`,
    inflation        = `Inflation, consumer prices (annual %)`,
    ca_balance_gdp   = `Current account balance (% of GDP)`,
    reserves_pct     = `Total reserves (% of total external debt)`,
    debt_service_gni = `Total debt service (% of GNI)`
  )

# Load and clean total PPG external debt stock data
ppg_ext_debt <- read.csv(
  "Total_Debt_Data.csv",
  stringsAsFactors = FALSE,
  check.names      = FALSE
) %>%
  clean_dots() %>%
  mutate(`Series Name` = trimws(`Series Name`)) %>%
  filter(
    `Series Name`          == "External debt stocks, public and publicly guaranteed (PPG) (DOD, current US$)",
    `Counterpart-Area Name` == "World"
  ) %>%
  pivot_wb_years("value") %>%
  rename(
    borrower_iso3    = `Country Code`,
    ppg_ext_debt_usd = value
  ) %>%
  select(borrower_iso3, year, ppg_ext_debt_usd) %>%
  mutate(
    ppg_ext_debt_usd = if_else(ppg_ext_debt_usd == 0, NA_real_, ppg_ext_debt_usd)
  )

# Load and clean institutional quality data
governance <- read.csv(
  "Controls_2_Dataset.csv",
  stringsAsFactors = FALSE,
  check.names      = FALSE
) %>%
  clean_dots() %>%
  mutate(
    `Series Name` = trimws(`Series Name`),
    `Series Code` = trimws(`Series Code`)
  ) %>%
  filter(`Series Name` %in% c(
    "Government Effectiveness: Estimate",
    "Rule of Law: Estimate",
    "Control of Corruption: Estimate"
  )) %>%
  pivot_wb_years("value") %>%
  transmute(
    borrower_iso3 = `Country Code`,
    year,
    series_name   = `Series Name`,
    value
  ) %>%
  pivot_wider(
    names_from  = series_name,
    values_from = value,
    values_fn   = ~ mean(.x, na.rm = TRUE)
  ) %>%
  rename(
    wgi_govt_eff   = `Government Effectiveness: Estimate`,
    wgi_rule_law   = `Rule of Law: Estimate`,
    wgi_corruption = `Control of Corruption: Estimate`
  )

# Load and clean fiscal balance data
fiscal_balance <- read_excel("WEO_Data.xlsx") %>%
  clean_dots() %>%
  filter(`Subject Descriptor` == "General government net lending/borrowing") %>%
  pivot_longer(
    cols      = matches("^\\d{4}$"),
    names_to  = "year",
    values_to = "fiscal_balance"
  ) %>%
  transmute(
    borrower_iso3  = ISO,
    year           = as.integer(year),
    fiscal_balance = parse_number(fiscal_balance, na = c("n/a", "NA", "")),
    fiscal_deficit = -fiscal_balance
  )

# Load and clean terms of trade data
terms_of_trade <- read.csv(
  "Controls_3_Dataset.csv",
  stringsAsFactors = FALSE,
  check.names      = FALSE
) %>%
  filter(
    FREQ             == "A",
    INDICATOR        == "IMF_PCTOT_XM_GDP",
    COMP_BREAKDOWN_1 == "IMF_PCTOT_H_FW_IX",
    SEX == "_T", AGE == "_T", URBANISATION == "_T"
  ) %>%
  transmute(
    borrower_iso3 = REF_AREA,
    year          = as.integer(TIME_PERIOD),
    tot_index     = as.numeric(OBS_VALUE)
  ) %>%
  filter(!is.na(borrower_iso3), !is.na(year), year <= MAX_YEAR) %>%
  arrange(borrower_iso3, year) %>%
  group_by(borrower_iso3) %>%
  mutate(
    tot_log_change = 100 * (log(tot_index) - log(lag(tot_index)))
  ) %>%
  ungroup() %>%
  select(borrower_iso3, year, tot_index, tot_log_change)

# Load and clean exchange rate data
exchange_rate <- read.csv(
  "Controls_4_Dataset.csv",
  stringsAsFactors = FALSE,
  check.names      = FALSE
) %>%
  clean_dots() %>%
  mutate(
    `Series Name` = trimws(`Series Name`),
    `Series Code` = trimws(`Series Code`)
  ) %>%
  filter(`Series Code` == "PA.NUS.FCRF") %>%
  pivot_wb_years("fx_rate") %>%
  transmute(
    borrower_iso3 = `Country Code`,
    year,
    fx_rate
  ) %>%
  arrange(borrower_iso3, year)

# Load and clean VIX data
vix_annual <- read.csv("VIX_Data.csv") %>%
  rename(date = observation_date, vix = VIXCLS) %>%
  mutate(
    date = as.Date(date),
    vix  = as.numeric(vix),
    year = year(date)
  ) %>%
  filter(!is.na(date), !is.na(vix), year <= MAX_YEAR) %>%
  group_by(year) %>%
  summarise(vix = mean(vix, na.rm = TRUE), .groups = "drop")

# Load and clean US high-yield spread data
hy_spread <- read.csv("US_HY_Data.csv") %>%
  rename(date = observation_date, hy_spread = BAMLH0A0HYM2) %>%
  mutate(
    date      = as.Date(date),
    hy_spread = as.numeric(hy_spread),
    year      = year(date)
  ) %>%
  filter(!is.na(hy_spread), year <= MAX_YEAR) %>%
  group_by(year) %>%
  summarise(hy_spread = mean(hy_spread, na.rm = TRUE), .groups = "drop")

# Load and clean US 10Y Treasury yield data
us10y <- read.csv("US10Y.csv") %>%
  rename(date = observation_date, us10y = DGS10) %>%
  mutate(
    date  = as.Date(date),
    us10y = as.numeric(us10y),
    year  = year(date)
  ) %>%
  filter(!is.na(us10y), year <= MAX_YEAR) %>%
  group_by(year) %>%
  summarise(us10y = mean(us10y, na.rm = TRUE), .groups = "drop")

# Load and clean historical World Bank income classification data
income_hist <- read_excel(
  "Income_Classification_Data.xlsx",
  sheet = "Country Analytical History",
  skip  = 5
) %>%
  rename(
    borrower_iso3 = 1,
    borrower_name = 2
  ) %>%
  select(
    borrower_iso3,
    borrower_name,
    matches("^\\d{4}$")
  ) %>%
  filter(!is.na(borrower_iso3)) %>%
  pivot_longer(
    cols      = matches("^\\d{4}$"),
    names_to  = "year",
    values_to = "income_group_code"
  ) %>%
  mutate(
    year         = as.integer(year),
    income_group = case_when(
      income_group_code == "L"  ~ "Low income",
      income_group_code == "LM" ~ "Lower middle income",
      income_group_code == "UM" ~ "Upper middle income",
      income_group_code == "H"  ~ "High income",
      TRUE                      ~ NA_character_
    )
  ) %>%
  select(borrower_iso3, year, income_group, income_group_code)

# Merge all controls into the borrower-year panel
debt_by_borrower_year <- debt_by_borrower_year %>%
  left_join(macro_controls,  by = c("borrower_iso3", "year")) %>%
  left_join(ppg_ext_debt,    by = c("borrower_iso3", "year")) %>%
  left_join(governance,      by = c("borrower_iso3", "year")) %>%
  left_join(fiscal_balance,  by = c("borrower_iso3", "year")) %>%
  left_join(terms_of_trade,  by = c("borrower_iso3", "year")) %>%
  left_join(exchange_rate,   by = c("borrower_iso3", "year")) %>%
  left_join(vix_annual,      by = "year") %>%
  left_join(hy_spread,       by = "year") %>%
  left_join(us10y,           by = "year") %>%
  left_join(income_hist,     by = c("borrower_iso3", "year")) %>%
  mutate(
    bilateral_ppg_share = if_else(
      !is.na(ppg_ext_debt_usd) & ppg_ext_debt_usd > 0,
      bilateral_total / ppg_ext_debt_usd,
      NA_real_
    )
  ) %>%
  group_by(borrower_iso3) %>%
  arrange(year) %>%
  mutate(
    fx_depreciation = if_else(
      !is.na(fx_rate) & fx_rate > 0 & !is.na(lag(fx_rate)) & lag(fx_rate) > 0,
      100 * (log(fx_rate) - log(lag(fx_rate))),
      NA_real_
    )
  ) %>%
  ungroup()


################################################################################
# 3. CDS SPREADS (DEPENDENT VARIABLE)
################################################################################

# Load and clean CDS dataset
cds_raw <- read_excel("CDS_Data.xlsx")
names(cds_raw)[1] <- "date_raw"
cds_raw <- cds_raw %>%
  mutate(date_num = suppressWarnings(parse_number(date_raw))) %>%
  filter(!is.na(date_num)) %>%
  mutate(date = as.Date(date_num, origin = "1899-12-30")) %>%
  select(-date_raw, -date_num)

# Clean column names
names(cds_raw) <- sub("\\.\\.\\.[0-9]+$", "", names(cds_raw))
cds_raw        <- cds_raw[, !duplicated(names(cds_raw))]
cds_raw        <- cds_raw[, !grepl("USAB", names(cds_raw))]

# Compute annual average CDS spread, applying filters
cds_annual <- cds_raw %>%
  pivot_longer(
    cols      = matches("^[A-Z]{2}GV5Y.*=R$"),
    names_to  = "ric_code",
    values_to = "spread_raw"
  ) %>%
  mutate(
    spread_bps    = parse_number(spread_raw),
    iso2          = substr(ric_code, 1, 2),
    borrower_iso3 = countrycode(iso2, "iso2c", "iso3c")
  ) %>%
  filter(!is.na(spread_bps), !is.na(borrower_iso3)) %>%
  mutate(
    year  = year(date),
    month = month(date)
  ) %>%
  group_by(borrower_iso3, year) %>%
  summarise(
    cds_spread  = mean(spread_bps, na.rm = TRUE),
    n_daily_obs = n(),
    n_months    = n_distinct(month),
    .groups     = "drop"
  ) %>%
  filter(
    year        <= MAX_YEAR,
    n_months    >= MIN_MONTHS_PER_YEAR,
    n_daily_obs >= MIN_DAILY_OBS_PER_YR
  )


################################################################################
# 4. PANEL ASSEMBLY AND SAMPLE RESTRICTIONS
################################################################################

# Inner-join on CDS availability
panel <- debt_by_borrower_year %>%
  inner_join(cds_annual, by = c("borrower_iso3", "year"))

# Restrict to countries with a minimum time-series length
countries_with_enough_years <- panel %>%
  group_by(borrower_iso3) %>%
  summarise(n_years = n_distinct(year), .groups = "drop") %>%
  filter(n_years >= MIN_YEARS_PER_COUNTRY) %>%
  pull(borrower_iso3)
panel <- panel %>%
  filter(borrower_iso3 %in% countries_with_enough_years)


################################################################################
# 5. VARIABLE CONSTRUCTION
################################################################################

# Create institutional quality variable using PCA
pca_input  <- panel %>%
  select(wgi_govt_eff, wgi_rule_law, wgi_corruption) %>%
  drop_na()
pca_fit    <- prcomp(pca_input, scale. = TRUE)
pca_scores <- predict(
  pca_fit,
  newdata = panel %>% select(wgi_govt_eff, wgi_rule_law, wgi_corruption)
)
panel$inst_quality <- as.numeric(scale(pca_scores[, 1]))

# Log transform CDS and scale global factors
panel <- panel %>%
  mutate(
    log_cds       = log(cds_spread),
    vix_std       = as.numeric(scale(vix)),
    hy_spread_std = as.numeric(scale(hy_spread)),
    us10y_std     = as.numeric(scale(us10y))
  )

# Rescale shares from 0-1 to 0-100
panel <- panel %>%
  mutate(
    non_paris_share     = non_paris_share     * 100,
    china_share         = china_share         * 100,
    paris_club_share    = paris_club_share    * 100,
    saudi_share         = saudi_share         * 100,
    uae_share           = uae_share           * 100,
    kuwait_share        = kuwait_share        * 100,
    india_share         = india_share         * 100,
    brazil_share        = brazil_share        * 100,
    venezuela_share     = venezuela_share     * 100,
    korea_share         = korea_share         * 100,
    portugal_share      = portugal_share      * 100,
    azerbaijan_share    = azerbaijan_share    * 100,
    bilateral_ppg_share = bilateral_ppg_share * 100
  )

# One-year lags
panel <- panel %>%
  group_by(borrower_iso3) %>%
  arrange(year) %>%
  mutate(
    non_paris_share_lag            = lag(non_paris_share),
    china_share_lag                = lag(china_share),
    saudi_share_lag                = lag(saudi_share),
    uae_share_lag                  = lag(uae_share),
    kuwait_share_lag               = lag(kuwait_share),
    india_share_lag                = lag(india_share),
    brazil_share_lag               = lag(brazil_share),
    korea_share_lag                = lag(korea_share),
    portugal_share_lag             = lag(portugal_share),
    azerbaijan_share_lag           = lag(azerbaijan_share),
    venezuela_share_lag            = lag(venezuela_share),
    bilateral_ppg_share_lag        = lag(bilateral_ppg_share),
    tot_log_change_lag             = lag(tot_log_change),
    fiscal_deficit_lag             = lag(fiscal_deficit),
    fx_depreciation_lag            = lag(fx_depreciation),
    inst_quality_lag               = lag(inst_quality),
    gdp_growth_lag                 = lag(gdp_growth),
    inflation_lag                  = lag(inflation),
    ca_balance_gdp_lag             = lag(ca_balance_gdp),
    ext_debt_gni_lag               = lag(ext_debt_gni),
    reserves_pct_lag               = lag(reserves_pct),
    debt_service_gni_lag           = lag(debt_service_gni),
    n_nonparis_creditors_lag       = lag(n_nonparis_creditors),
    n_nonparis_creditors_1pct_lag  = lag(n_nonparis_creditors_1pct),
    n_nonparis_creditors_5pct_lag  = lag(n_nonparis_creditors_5pct),
    n_nonparis_creditors_10pct_lag = lag(n_nonparis_creditors_10pct),
    effective_n_creditors_lag      = lag(effective_n_creditors),
    hhi_nonparis_lag               = lag(hhi_nonparis)
  ) %>%
  ungroup()

# Ensure numeric types for key variables
panel <- panel %>%
  mutate(
    inst_quality    = as.numeric(inst_quality),
    reserves_pct    = as.numeric(reserves_pct),
    fx_depreciation = as.numeric(fx_depreciation)
  )

# Add region labels and convert income classification to a factor
panel <- panel %>%
  mutate(
    region       = countrycode(borrower_iso3, "iso3c", "region"),
    broad_region = case_when(
      region %in% c("Latin America & Caribbean") ~ "Latin America",
      region %in% c("Sub-Saharan Africa", "Middle East & North Africa") ~ "Africa_MENA",
      region %in% c("East Asia & Pacific", "South Asia",
                    "Europe & Central Asia") ~ "Asia_Europe",
      TRUE ~ "Other"
    ),
    broad_region = as.factor(broad_region),
    income_group = as.factor(income_group)
  )


################################################################################
# 6. FINAL ESTIMATION SAMPLE
################################################################################

# Require a non-missing lagged non-Paris share
panel_est <- panel %>%
  filter(!is.na(non_paris_share_lag))

# Control vectors used across regressions
controls_lagged <- c(
  "bilateral_ppg_share_lag",
  "tot_log_change_lag",
  "fiscal_deficit_lag",
  "fx_depreciation_lag",
  "inst_quality_lag",
  "ext_debt_gni_lag",
  "gdp_growth_lag",
  "inflation_lag",
  "ca_balance_gdp_lag",
  "debt_service_gni_lag",
  "reserves_pct_lag"
)

# Estimation sample summary
cat("\n=== Estimation sample ===\n")
cat("Observations:", nrow(panel_est), "\n")
cat("Countries:",    n_distinct(panel_est$borrower_iso3), "\n")
cat("Year range:",   paste(range(panel_est$year), collapse = "-"), "\n")


################################################################################
# 7. ANALYSIS: H1
################################################################################

rhs_main <- c("non_paris_share_lag", controls_lagged)

# Baseline OLS, no fixed effects
m1_baseline <- feols(
  make_ols_formula("log_cds", rhs_main),
  data    = panel_est,
  cluster = ~ borrower_iso3
)

# Country fixed effects only
m2_country_fe <- feols(
  make_fe_formula("log_cds", rhs_main, fe = "borrower_iso3"),
  data    = panel_est,
  cluster = ~ borrower_iso3
)

# Country + year fixed effects (two-way FE)
m3_twfe <- feols(
  make_fe_formula("log_cds", rhs_main),
  data    = panel_est,
  cluster = ~ borrower_iso3
)


################################################################################
# 8. ANALYSIS: H2
################################################################################

# Identify top non-Paris creditors within the estimation sample by total lending size
top_creditors_size <- bilateral_raw %>%
  semi_join(panel_est, by = c("borrower_iso3", "year")) %>%
  filter(!is_paris_club) %>%
  group_by(creditor) %>%
  summarise(
    total_debt  = sum(debt_usd, na.rm = TRUE),
    n_countries = n_distinct(borrower_iso3[debt_usd > 0]),
    .groups     = "drop"
  ) %>%
  arrange(desc(total_debt))
top_creditors_size

# Drop borrowers that also appear as (non-Paris) creditors
panel_est_nochina  <- panel_est %>% filter(borrower_iso3 != "CHN")
panel_est_nobrazil <- panel_est %>% filter(borrower_iso3 != "BRA")

# China: single model, TWFE
rhs_china <- c("china_share_lag", controls_lagged)
c3_twfe <- feols(
  make_fe_formula("log_cds", rhs_china),
  data    = panel_est_nochina,
  cluster = ~ borrower_iso3
)
summary(c3_twfe)

# Top-10 non-Paris creditors: one TWFE model per creditor
top10_creditors <- c(
  "china_share_lag",
  "uae_share_lag",
  "india_share_lag",
  "kuwait_share_lag",
  "venezuela_share_lag",
  "korea_share_lag",
  "saudi_share_lag",
  "brazil_share_lag",
  "portugal_share_lag",
  "azerbaijan_share_lag"
)

# Readable creditor labels
creditor_labels <- c(
  "china_share_lag"      = "China",
  "uae_share_lag"        = "UAE",
  "india_share_lag"      = "India",
  "kuwait_share_lag"     = "Kuwait",
  "venezuela_share_lag"  = "Venezuela",
  "korea_share_lag"      = "Korea",
  "saudi_share_lag"      = "Saudi Arabia",
  "brazil_share_lag"     = "Brazil",
  "portugal_share_lag"   = "Portugal",
  "azerbaijan_share_lag" = "Azerbaijan"
)

# Pick appropriate base panel for each creditor
get_base_panel <- function(var) {
  if (var == "china_share_lag") {
    panel_est_nochina
  } else if (var == "brazil_share_lag") {
    panel_est_nobrazil
  } else {
    panel_est
  }
}
h2_top10 <- lapply(top10_creditors, function(var) {
  feols(
    make_fe_formula("log_cds", c(var, controls_lagged)),
    data    = get_base_panel(var),
    cluster = ~ borrower_iso3
  )
})
names(h2_top10) <- unname(creditor_labels[top10_creditors])

################################################################################
# 9. ROBUSTNESS CHECKS
################################################################################

# Global-factor controls
global_controls <- c("vix_std", "hy_spread_std", "us10y_std")

# H1 with global controls
rhs_h1_global <- c("non_paris_share_lag", controls_lagged, global_controls)
h1_global <- feols(
  make_fe_formula("log_cds", rhs_h1_global, fe = "borrower_iso3"),
  data    = panel_est,
  cluster = ~ borrower_iso3
)

# H2 (China) with global controls
rhs_china_global <- c("china_share_lag", controls_lagged, global_controls)
china_global <- feols(
  make_fe_formula("log_cds", rhs_china_global, fe = "borrower_iso3"),
  data    = panel_est_nochina,
  cluster = ~ borrower_iso3
)


# Region-by-year and income-by-year fixed effects
# China: country FE + broad region-by-year FE
china_region_year_fe <- feols(
  make_fe_formula("log_cds", rhs_china,
                  fe = "borrower_iso3 + broad_region^year"),
  data    = panel_est_nochina,
  cluster = ~ borrower_iso3
)

# China: country FE + income-by-year FE
china_income_year_fe <- feols(
  make_fe_formula("log_cds", rhs_china,
                  fe = "borrower_iso3 + income_group^year"),
  data    = panel_est_nochina,
  cluster = ~ borrower_iso3
)

# Alternative creditor-count measures
creditor_count_vars <- c(
  "n_nonparis_creditors_lag",
  "n_nonparis_creditors_1pct_lag",
  "n_nonparis_creditors_5pct_lag",
  "n_nonparis_creditors_10pct_lag",
  "effective_n_creditors_lag"
)
rob_credcount_variants <- lapply(creditor_count_vars, function(var) {
  feols(
    make_fe_formula("log_cds", c(var, controls_lagged)),
    data    = panel_est,
    cluster = ~ borrower_iso3
  )
})
names(rob_credcount_variants) <- c(
  "Count: all", "Count: >1%", "Count: >5%", "Count: >10%", "Effective number"
)

# Leave-one-out analysis
loo_top10 <- bind_rows(lapply(top10_creditors, function(var) {
  data <- get_base_panel(var)
  iso_list <- c(NA, sort(unique(data$borrower_iso3)))  
  bind_rows(lapply(iso_list, function(cty) {
    sub_data <- if (is.na(cty)) data else dplyr::filter(data, borrower_iso3 != cty)
    mod <- feols(
      make_fe_formula("log_cds", c(var, controls_lagged)),
      data    = sub_data,
      cluster = ~ borrower_iso3
    )
    data.frame(
      variable = var,
      dropped  = cty,
      estimate = unname(coef(mod)[var]),
      p_value  = unname(pvalue(mod)[var])
    )
  }))
})) %>%
  mutate(creditor = unname(creditor_labels[variable]))

# LOO summary table
loo_table <- loo_top10 %>%
  group_by(creditor, variable) %>%
  summarise(
    full_estimate = estimate[is.na(dropped)],
    full_p_value  = p_value[is.na(dropped)],
    min_est       = min(estimate[!is.na(dropped)], na.rm = TRUE),
    max_est       = max(estimate[!is.na(dropped)], na.rm = TRUE),
    sd_est        = sd(estimate[!is.na(dropped)],  na.rm = TRUE),
    n_sig         = sum(p_value[!is.na(dropped)] < 0.05, na.rm = TRUE),
    n_total       = sum(!is.na(dropped) & !is.na(estimate)),
    .groups = "drop"
  ) %>%
  transmute(
    Creditor             = creditor,
    `Full-sample coef.`  = sprintf("%.4f", full_estimate),
    `p-value`            = sprintf("%.3f", full_p_value),
    `LOO range`          = sprintf("[%.4f, %.4f]", min_est, max_est),
    `SD`                 = sprintf("%.4f", sd_est),
    `Significant LOO`    = paste0(n_sig, "/", n_total)
  )

################################################################################
# 10. TABLES AND FIGURES
################################################################################

# Table 1: Description of sample countries
table1_countries <- panel_est %>%
  group_by(borrower, borrower_iso3) %>%
  summarise(
    N                    = n(),
    mean_cds             = mean(cds_spread,      na.rm = TRUE),
    mean_non_paris_share = mean(non_paris_share, na.rm = TRUE),
    mean_china_share     = mean(china_share,     na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(borrower) %>%
  transmute(
    Country                       = borrower,
    N                             = N,
    `Mean CDS Spread (bp)`        = round(mean_cds, 0),
    `Mean Non-Paris Share (%)`    = round(mean_non_paris_share, 1),
    `Mean China Share (%)`        = round(mean_china_share, 1)
  )

print(table1_countries, n = Inf)

# Figure 1: CDS spreads over the sample period
cds_time_series <- panel_est %>%
  group_by(year) %>%
  summarise(
    cds_median = median(cds_spread,         na.rm = TRUE),
    cds_p25    = quantile(cds_spread, 0.25, na.rm = TRUE),
    cds_p75    = quantile(cds_spread, 0.75, na.rm = TRUE),
    .groups = "drop"
  )
fig1 <- ggplot(cds_time_series, aes(x = year)) +
  geom_ribbon(
    aes(ymin = cds_p25, ymax = cds_p75),
    fill = "grey70", alpha = 0.4
  ) +
  geom_line(
    aes(y = cds_median),
    linewidth = 1, color = "black"
  ) +
  scale_y_continuous(
    limits = c(0, NA),
    breaks = pretty(c(0, cds_time_series$cds_median, cds_time_series$cds_p75)),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_x_continuous(
    limits = c(2009, 2024),
    breaks = c(2009, 2012, 2016, 2020, 2024),
    expand = c(0, 1)
  ) +
  labs(x = "Year", y = "CDS Spread (bp)") +
  theme_minimal(base_size = 12) +
  theme(
    panel.background   = element_rect(fill = "white", color = NA),
    plot.background    = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(color = "grey92", linewidth = 0.8),
    panel.grid.major.x = element_line(color = "grey92", linewidth = 0.6),
    panel.grid.minor   = element_blank(),
    axis.title.x       = element_text(size = 10, margin = margin(t = 10)),
    axis.title.y       = element_text(size = 10, margin = margin(r = 12)),
    axis.text          = element_text(size = 10),
    axis.ticks.length  = unit(0.2, "cm")
  )


# Figure 2: Non-Paris Club and China shares over time
trend_bands <- panel_est %>%
  group_by(year) %>%
  summarise(
    nonparis_p25    = quantile(non_paris_share, 0.25, na.rm = TRUE),
    nonparis_median = median(non_paris_share,         na.rm = TRUE),
    nonparis_p75    = quantile(non_paris_share, 0.75, na.rm = TRUE),
    china_p25       = quantile(china_share,     0.25, na.rm = TRUE),
    china_median    = median(china_share,             na.rm = TRUE),
    china_p75       = quantile(china_share,     0.75, na.rm = TRUE),
    .groups = "drop"
  )
fig2 <- ggplot(trend_bands, aes(x = year)) +
  geom_ribbon(aes(ymin = nonparis_p25, ymax = nonparis_p75,
                  fill = "Non-Paris Club"), alpha = 0.25) +
  geom_ribbon(aes(ymin = china_p25,    ymax = china_p75,
                  fill = "China"),         alpha = 0.25) +
  geom_line(aes(y = nonparis_median, linetype = "Non-Paris Club"),
            linewidth = 0.8, color = "black") +
  geom_line(aes(y = china_median,    linetype = "China"),
            linewidth = 0.8, color = "black") +
  scale_linetype_manual(
    values = c("Non-Paris Club" = "solid", "China" = "longdash"),
    name   = NULL
  ) +
  scale_fill_manual(
    values = c("Non-Paris Club" = "grey60", "China" = "steelblue"),
    name   = "IQR"
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(x, 0), "%"),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_x_continuous(
    breaks = unique(c(
      min(trend_bands$year),
      seq(2008, 2024, by = 4),
      max(trend_bands$year)
    ))
  ) +
  labs(x = "Year", y = "Share of Total Bilateral Debt") +
  guides(
    linetype = guide_legend(order = 1, nrow = 1),
    fill     = guide_legend(order = 2, nrow = 1)
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.background   = element_rect(fill = "white", color = NA),
    plot.background    = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(color = "grey92", linewidth = 0.8),
    panel.grid.major.x = element_line(color = "grey92", linewidth = 0.6),
    panel.grid.minor   = element_blank(),
    axis.title.x       = element_text(size = 10, margin = margin(t = 15)),
    axis.title.y       = element_text(size = 10, margin = margin(r = 15)),
    axis.text          = element_text(size = 10),
    axis.ticks.length  = unit(0.2, "cm"),
    legend.position    = "none",
    legend.title       = element_text(size = 10),
    legend.text        = element_text(size = 10)
  )

# Table 2: Summary statistics
desc_vars <- panel_est %>%
  select(
    log_cds,
    non_paris_share,
    china_share,
    bilateral_ppg_share,
    ext_debt_gni,
    reserves_pct,
    debt_service_gni,
    fiscal_deficit,
    ca_balance_gdp,
    gdp_growth,
    inflation,
    fx_depreciation,
    tot_log_change,
    inst_quality
  )
desc_stats <- desc_vars %>%
  summarise(across(
    everything(),
    list(
      mean = ~mean(., na.rm = TRUE),
      sd   = ~sd(.,   na.rm = TRUE),
      min  = ~min(.,  na.rm = TRUE),
      max  = ~max(.,  na.rm = TRUE)
    )
  ))

# Variable labels
var_labels <- c(
  "log_cds"             = "CDS Spread (log)",
  "non_paris_share"     = "Non-Paris Club Debt Share (%)",
  "china_share"         = "China Debt Share (%)",
  "bilateral_ppg_share" = "Bilateral Debt (% of PPG)",
  "ext_debt_gni"        = "External Debt (% GNI)",
  "reserves_pct"        = "Reserves (% External Debt)",
  "debt_service_gni"    = "Debt Service (% GNI)",
  "fiscal_deficit"      = "Fiscal Deficit (% of GDP)",
  "ca_balance_gdp"      = "Current Account Balance (% of GDP)",
  "gdp_growth"          = "GDP Growth (%)",
  "inflation"           = "Inflation (%)",
  "fx_depreciation"     = "Exchange Rate Depreciation (%)",
  "tot_log_change"      = "Terms of Trade Growth (%)",
  "inst_quality"        = "Institutional Quality (PCA)"
)
table2_summary <- desc_stats %>%
  pivot_longer(
    cols          = everything(),
    names_to      = c("variable", "stat"),
    names_pattern = "^(.*)_(mean|sd|min|max)$"
  ) %>%
  pivot_wider(names_from = stat, values_from = value) %>%
  mutate(
    variable = factor(variable, levels = names(var_labels)),
    Variable = unname(var_labels[as.character(variable)])
  ) %>%
  arrange(variable) %>%
  transmute(
    Variable,
    Mean       = round(mean, 2),
    `Std. Dev.` = round(sd,   2),
    Min        = round(min,  2),
    Max        = round(max,  2)
  )
print(table2_summary, n = Inf)
cat("\nN =", nrow(panel_est), "\n")

# Figure 3: Raw vs. within-country scatter
# Panel (a): Non-Paris Club
scatter_raw_np <- panel_est %>%
  filter(!is.na(log_cds), !is.na(non_paris_share_lag)) %>%
  mutate(panel_type = "Raw (cross-country)")
scatter_within_np <- panel_est %>%
  group_by(borrower_iso3) %>%
  mutate(
    log_cds             = log_cds             - mean(log_cds,             na.rm = TRUE),
    non_paris_share_lag = non_paris_share_lag - mean(non_paris_share_lag, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  filter(!is.na(log_cds), !is.na(non_paris_share_lag)) %>%
  mutate(panel_type = "Within-country (demeaned)")
scatter_np <- bind_rows(scatter_raw_np, scatter_within_np)

# Panel (b): China
scatter_raw_china <- panel_est %>%
  filter(!is.na(log_cds), !is.na(china_share_lag)) %>%
  mutate(panel_type = "Raw (cross-country)")
scatter_within_china <- panel_est %>%
  group_by(borrower_iso3) %>%
  mutate(
    log_cds         = log_cds         - mean(log_cds,         na.rm = TRUE),
    china_share_lag = china_share_lag - mean(china_share_lag, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  filter(!is.na(log_cds), !is.na(china_share_lag)) %>%
  mutate(panel_type = "Within-country (demeaned)")
scatter_china <- bind_rows(scatter_raw_china, scatter_within_china)

# Shared theme
shared_theme <- theme_minimal(base_size = 12) +
  theme(
    panel.background   = element_rect(fill = "white", color = NA),
    plot.background    = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(color = "grey92", linewidth = 0.8),
    panel.grid.major.x = element_line(color = "grey92", linewidth = 0.6),
    panel.grid.minor   = element_blank(),
    axis.title.x       = element_text(size = 8, margin = margin(t = 10)),
    axis.title.y       = element_text(size = 8, margin = margin(r = 12)),
    axis.text          = element_text(size = 8),
    strip.text         = element_text(size = 8),
    strip.background   = element_blank(),
    axis.ticks.length  = unit(0.2, "cm")
  )
p_np <- ggplot(scatter_np, aes(x = non_paris_share_lag, y = log_cds)) +
  geom_point(alpha = 0.3, size = 1.2, color = "grey40") +
  geom_smooth(method = "lm", se = TRUE,
              color = "steelblue", fill = "steelblue",
              alpha = 0.2, linewidth = 0.8) +
  facet_wrap(~ panel_type, scales = "free") +
  labs(x = "Debt Share (t-1)", y = "CDS Spread (log)") +
  shared_theme
p_china <- ggplot(scatter_china, aes(x = china_share_lag, y = log_cds)) +
  geom_point(alpha = 0.3, size = 1.2, color = "grey40") +
  geom_smooth(method = "lm", se = TRUE,
              color = "steelblue", fill = "steelblue",
              alpha = 0.2, linewidth = 0.8) +
  facet_wrap(~ panel_type, scales = "free") +
  labs(x = "Debt Share (t-1)", y = "CDS Spread (log)") +
  shared_theme






