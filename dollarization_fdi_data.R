## <<<<<<<<<< Setting Up >>>>>>>>>>
rm(list=ls())                          # Clear environment
oldpar <- par()                        # save default graphical parameters
if (!is.null(dev.list()["RStudioGD"])) # Clear plot window
  dev.off(dev.list()["RStudioGD"])   
cat("\014")

packages <- c(
  "tidyverse", # for data cleaning and ggplot
  "WDI", # for World Bank API
  "janitor", # for cleaning variable names
  "plm", # for panel models and FE/RE
  "lmtest", # for tests and coeftest
  "sandwich", # for robust/clustered SEs
  "car", # for VIF
  "modelsummary" # for making regression tables
)

installed <- rownames(installed.packages())
for (p in packages) {
  if (!(p %in% installed)) {
    install.packages(p)
  }
}

lapply(packages, library, character.only = TRUE)
##==============================================================================

## <<<<<<<<<< Getting Dollarization Data >>>>>>>>>>
data_dollarization <- read_csv("foreign_currency_deposits_percentage_of_total_depo.csv")
### names(data_dollarization)
### glimpse(data_dollarization)

data_dollarization_annual <- data_dollarization %>%
  filter(frequency == "Annual") %>%
  transmute(
    isoalpha3,
    country,
    year = as.integer(period),
    dollarization = as.numeric(value)
  )

### glimpse(data_dollarization_annual)

data_dollarization_annual %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(isoalpha3),
    min_year = min(year, na.rm = TRUE),
    max_year = max(year, na.rm = TRUE)
  )

## <<<<<<<<<< Getting World Bank Data >>>>>>>>>>
countries <- unique(data_dollarization_annual$isoalpha3)

wb_indicators <- c(
  fdi_gdp = "BX.KLT.DINV.WD.GD.ZS", # FDI net inflows (% of GDP)
  exchange_rate = "PA.NUS.FCRF", # official exchange rate, LCU per USD
  trade_gdp = "NE.TRD.GNFS.ZS", # trade (% of GDP)
  inflation = "FP.CPI.TOTL.ZG", # inflation, consumer prices (annual %)
  gdp_growth = "NY.GDP.MKTP.KD.ZG" # GDP growth (annual %)
)

data_wb <- WDI(
  country = countries,
  indicator = wb_indicators,
  start = min(data_dollarization_annual$year, na.rm = TRUE),
  end = max(data_dollarization_annual$year, na.rm = TRUE),
)

data_wb_clean <- data_wb %>%
  rename(
    isoalpha3 = iso3c,
    country_wb = country
  ) %>%
  select(
    isoalpha3,
    country_wb,
    year,
    fdi_gdp,
    exchange_rate,
    trade_gdp,
    inflation,
    gdp_growth
  )

## <<<<<<<<<< Merging the Two Datasets >>>>>>>>>>
data_dollarization_wb <- data_dollarization_annual %>% 
  left_join(data_wb_clean, by = c("isoalpha3", "year"))
data_dollarization_wb <- data_dollarization_wb %>%
  select(-country_wb)

data_dollarization_wb %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(isoalpha3),
    min_year = min(year),
    max_year = max(year),
    missing_dollarization = sum(is.na(dollarization)),
    missing_fdi = sum(is.na(fdi_gdp)),
    missing_exchange = sum(is.na(exchange_rate)),
    missing_trade = sum(is.na(trade_gdp)),
    missing_inflation = sum(is.na(inflation)),
    missing_growth = sum(is.na(gdp_growth))
  ) %>%
  print(width = Inf)

### glimpse(data_dollarization_wb)

## <<<<<<<<<< Checking for Earliest Available Year for Each Variable by Country >>>>>>>>>>
data_earliest_data <- data_dollarization_wb %>%
  group_by(country, isoalpha3) %>%
  summarise(
    dollarization_start = min(year[!is.na(dollarization)], na.rm = TRUE),
    fdi_start           = min(year[!is.na(fdi_gdp)], na.rm = TRUE),
    exchange_start      = min(year[!is.na(exchange_rate)], na.rm = TRUE),
    trade_start         = min(year[!is.na(trade_gdp)], na.rm = TRUE),
    inflation_start     = min(year[!is.na(inflation)], na.rm = TRUE),
    growth_start        = min(year[!is.na(gdp_growth)], na.rm = TRUE),
    .groups = "drop"
  )

data_earliest_data
### Neither Barbados nor Trinidad and Tobago have any data on trade, so they will be dropped.
### Argentina has inflation data only from 2019 onwards.
### For all other countries, all variables are available from at least 2004 onward.

## <<<<<<<<<< Dropping the Two Island-Countries >>>>>>>>>>
data_dollarization_wb_main <- data_dollarization_wb %>%
  filter(!isoalpha3 %in% c("BRB", "TTO")) %>%
  filter(year >= 2004)

data_dollarization_wb_main %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(isoalpha3),
    min_year = min(year),
    max_year = max(year)
  )

## <<<<<<<<<< Checking for NA >>>>>>>>>>
na_locations <- data_dollarization_wb_main %>%
  pivot_longer(
    cols = c(dollarization, fdi_gdp, exchange_rate, trade_gdp, inflation, gdp_growth),
    names_to = "variable",
    values_to = "value"
  ) %>%
  filter(is.na(value)) %>%
  select(country, isoalpha3, year, variable) %>%
  arrange(country, year, variable)

na_locations
### The only missing values are the inflation records for Argentina from 2004 to 2017.


expected_panel <- expand_grid(
  isoalpha3 = unique(data_dollarization_wb_main$isoalpha3),
  year = 2004:2023
)

missing_country_years <- expected_panel %>%
  anti_join(
    data_dollarization_wb_main %>% select(isoalpha3, year),
    by = c("isoalpha3", "year")
  ) %>%
  left_join(
    data_dollarization_wb_main %>% distinct(isoalpha3, country),
    by = "isoalpha3"
  ) %>%
  arrange(country, year)

missing_country_years

### Fifteen countries have missing dollarization data in 2023, so 2023 would not be considered.

data_dollarization_wb_main <- data_dollarization_wb %>%
  filter(!isoalpha3 %in% c("BRB", "TTO")) %>%
  filter(year >= 2004, year <= 2022)

## <<<<<<<<<< Creating Two Versions of Data >>>>>>>>>>
data_model_main <- data_dollarization_wb_main %>%
  drop_na(fdi_gdp, dollarization, exchange_rate, trade_gdp, gdp_growth)
data_model_with_inflation <- data_dollarization_wb_main %>%
  drop_na(fdi_gdp, dollarization, exchange_rate, trade_gdp, inflation, gdp_growth)

data_model_main %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(isoalpha3),
    min_year = min(year),
    max_year = max(year)
  )

data_model_with_inflation %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(isoalpha3),
    min_year = min(year),
    max_year = max(year)
  )

data_model_main %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(isoalpha3),
    countries = paste(sort(unique(isoalpha3)), collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(year)

data_model_with_inflation %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(isoalpha3),
    countries = paste(sort(unique(isoalpha3)), collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(year)

setdiff(2004:2022, unique(data_model_main$year))
setdiff(2004:2022, unique(data_model_with_inflation$year))

## <<<<<<<<<< Saving the Files >>>>>>>>>>
write_csv(data_dollarization_wb_main, "data_dollarization_wb_main.csv")
write_csv(data_model_main, "data_model_main.csv")
write_csv(data_model_with_inflation, "data_model_with_inflation.csv")
