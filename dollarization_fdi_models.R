## <<<<<<<<<< Setting Up >>>>>>>>>>
rm(list=ls())                          # Clear environment
oldpar <- par()                        # save default graphical parameters
if (!is.null(dev.list()["RStudioGD"])) # Clear plot window
  dev.off(dev.list()["RStudioGD"])   
cat("\014")

packages <- c(
  "tidyverse", # for data cleaning and ggplot
  "janitor", # for cleaning variable names
  "plm", # for panel models and FE/RE
  "lmtest", # for tests and coeftest
  "sandwich", # for robust/clustered SEs
  "car", # for VIF
  "modelsummary", # for making regression tables
  "nlme", # for AR(1) error models
  "clubSandwich" # for clustered SEs
)

installed <- rownames(installed.packages())
for (p in packages) {
  if (!(p %in% installed)) {
    install.packages(p)
  }
}

lapply(packages, library, character.only = TRUE)
##==============================================================================

## <<<<<<<<<< Pulling Data and Applying Lags >>>>>>>>>>
data_model_main <- read_csv("data_model_main.csv") %>%
  arrange(isoalpha3, year) %>%
  group_by(isoalpha3) %>%
  mutate(
    dollarization_lag = dplyr::lag(dollarization, 1),
    exchange_rate_lag = dplyr::lag(exchange_rate, 1),
    trade_gdp_lag = dplyr::lag(trade_gdp, 1),
    gdp_growth_lag = dplyr::lag(gdp_growth, 1),
    year_lag = dplyr::lag(year, 1)
  ) %>%
  mutate(
    dollarization = if_else(year - year_lag == 1, dollarization_lag, NA_real_),
    exchange_rate = if_else(year - year_lag == 1, exchange_rate_lag, NA_real_),
    trade_gdp = if_else(year - year_lag == 1, trade_gdp_lag, NA_real_),
    gdp_growth = if_else(year - year_lag == 1, gdp_growth_lag, NA_real_)
  ) %>%
  ungroup() %>%
  select(-dollarization_lag, -exchange_rate_lag, -trade_gdp_lag, -gdp_growth_lag, -year_lag) %>%
  drop_na(fdi_gdp, dollarization, exchange_rate, trade_gdp, gdp_growth)

data_model_with_inflation <- read_csv("data_model_with_inflation.csv") %>%
  arrange(isoalpha3, year) %>%
  group_by(isoalpha3) %>%
  mutate(
    dollarization_lag = dplyr::lag(dollarization, 1),
    exchange_rate_lag = dplyr::lag(exchange_rate, 1),
    trade_gdp_lag = dplyr::lag(trade_gdp, 1),
    gdp_growth_lag = dplyr::lag(gdp_growth, 1),
    inflation_lag = dplyr::lag(inflation, 1),
    year_lag = dplyr::lag(year, 1)
  ) %>%
  mutate(
    dollarization = if_else(year - year_lag == 1, dollarization_lag, NA_real_),
    exchange_rate = if_else(year - year_lag == 1, exchange_rate_lag, NA_real_),
    trade_gdp = if_else(year - year_lag == 1, trade_gdp_lag, NA_real_),
    gdp_growth = if_else(year - year_lag == 1, gdp_growth_lag, NA_real_),
    inflation = if_else(year - year_lag == 1, inflation_lag, NA_real_)
  ) %>%
  ungroup() %>%
  select(-dollarization_lag, -exchange_rate_lag, -trade_gdp_lag, -gdp_growth_lag, -inflation_lag, -year_lag) %>%
  drop_na(fdi_gdp, dollarization, exchange_rate, trade_gdp, gdp_growth, inflation)

glimpse(data_model_main)
glimpse(data_model_with_inflation)

data_model_main %>%
  summarise(
    observations = n(),
    countries = n_distinct(isoalpha3),
    min_year = min(year),
    max_year = max(year)
  )

data_model_with_inflation %>%
  summarise(
    observations = n(),
    countries = n_distinct(isoalpha3),
    min_year = min(year),
    max_year = max(year)
  )

## <<<<<<<<<< Creating Panel Data >>>>>>>>>>
pdata_main <- pdata.frame(data_model_main, index = c("isoalpha3", "year"))
pdata_inflation <- pdata.frame(data_model_with_inflation, index = c("isoalpha3", "year"))

## <<<<<<<<<< Main Model >>>>>>>>>>
main_variables <- fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth

model_main_ols <- plm(
  main_variables,
  data = pdata_main,
  model ="pooling"
)

## Oneway FE/RE Effects
model_main_fe_oneway <- plm(
  main_variables,
  data = pdata_main,
  model ="within",
  effect = "individual"
)

model_main_re_oneway <- plm(
  main_variables,
  data = pdata_main,
  model ="random",
  effect = "individual"
)

summary(model_main_ols)
summary(model_main_fe_oneway)
summary(model_main_re_oneway)

hausman_main_oneway <- phtest(model_main_fe_oneway, model_main_re_oneway)
hausman_main_oneway
### p-value is 0.9783, so RE can be used here for main model (one-way)

## Twoway FE/RE Effects
model_main_fe_twoway <- plm(
  main_variables,
  data = pdata_main,
  model ="within",
  effect = "twoways"
)

model_main_re_twoway <- plm(
  main_variables,
  data = pdata_main,
  model ="random",
  effect = "twoways"
)

summary(model_main_fe_twoway)
summary(model_main_re_twoway)

hausman_main_twoway <- phtest(model_main_fe_twoway, model_main_re_twoway)
hausman_main_twoway
### p-value is 0.9735, so RE can be used here for main model (two-way)

##==============================================================================

## <<<<<<<<<< Inflation Model >>>>>>>>>>
inflation_variables <- fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth + inflation

model_inflation_ols <- plm(
  inflation_variables,
  data = pdata_inflation,
  model ="pooling"
)

## Oneway FE/RE Effects
model_inflation_fe_oneway <- plm(
  inflation_variables,
  data = pdata_inflation,
  model ="within",
  effect = "individual"
)

model_inflation_re_oneway <- plm(
  inflation_variables,
  data = pdata_inflation,
  model ="random",
  effect = "individual"
)

summary(model_inflation_ols)
summary(model_inflation_fe_oneway)
summary(model_inflation_re_oneway)

hausman_inflation_oneway <- phtest(model_inflation_fe_oneway, model_inflation_re_oneway)
hausman_inflation_oneway
### p-value is 0.8203, so RE can be used here for inflation model (one-way)

## Twoway FE/RE Effects
model_inflation_fe_twoway <- plm(
  inflation_variables,
  data = pdata_inflation,
  model ="within",
  effect = "twoways"
)

model_inflation_re_twoway <- plm(
  inflation_variables,
  data = pdata_inflation,
  model ="random",
  effect = "twoways"
)

summary(model_inflation_fe_twoway)
summary(model_inflation_re_twoway)

hausman_inflation_twoway <- phtest(model_inflation_fe_twoway, model_inflation_re_twoway)
hausman_inflation_twoway
### p-value is 0.9675, so RE can be used here for inflation model (two-way)

##==============================================================================

## <<<<<<<<<< Regression Diagnostics >>>>>>>>>>

## Checking for Multicollinearity with VIF
lm_main <- lm(
  fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth,
  data = data_model_main
)

vif_main <- car::vif(lm_main)
vif_main
### all vif values are very close to 1, so almost no multicollinearity

lm_inflation <- lm(
  fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth + inflation,
  data = data_model_with_inflation
)

vif_inflation <- car::vif(lm_inflation)
vif_inflation
### all vif values are very close to 1, so almost no multicollinearity

## Checking for Heteroscedasticity
bptest(model_main_re_twoway)
bptest(model_inflation_re_twoway)

### There is evidence of heteroscedasticity in the main models because the BP p-value is below 0.05.
### There is no statistically significant evidence of heteroscedasticity in the inflation models at the 5% level.

## Checking for Serial Correlation
pbgtest(model_main_re_twoway)
pbgtest(model_inflation_re_twoway)

### All serial correlation tests here have p-values below 0.05, so there is strong evidence of serial correlation.

## Checking for Cross-Sectional Dependence
pcdtest(model_main_re_twoway, test = "cd")
pcdtest(model_inflation_re_twoway, test = "cd")

## Robustness Check for Main Model
lm_main <- lm(
  fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth,
  data = data_model_main
)
vif_main <- car::vif(lm_main)
vif_main
bptest(model_main_re_twoway)
pbgtest(model_main_re_twoway)
pcdtest(model_main_re_twoway, test = "cd")


## ===================== Addressing Serial Correlation with AR(1) =============================
## Main Model: Two-way RE + AR(1)
model_main_re_twoway_ar1 <- lme(
  fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth + factor(year),
  random = ~ 1 | isoalpha3,
  data = data_model_main,
  correlation = corCAR1(form = ~ year | isoalpha3),
  method = "ML"
)
summary(model_main_re_twoway_ar1)

## Inflation Model: Twoway RE + AR(1)
model_inflation_re_twoway_ar1 <- lme(
  fdi_gdp ~ dollarization + exchange_rate + trade_gdp + gdp_growth + inflation +
    factor(year),
  random = ~ 1 | isoalpha3,
  data = data_model_with_inflation,
  correlation = corCAR1(form = ~ year | isoalpha3),
  method = "ML"
)
summary(model_inflation_re_twoway_ar1)

## With Clustered SEs
coef_test(
  model_main_re_twoway_ar1,
  vcov = "CR2",
  cluster = data_model_main$isoalpha3
)

coef_test(
  model_inflation_re_twoway_ar1,
  vcov = "CR2",
  cluster = data_model_with_inflation$isoalpha3
)

## ACF plots for normalized residuals
acf(resid(model_main_re_twoway_ar1, type = "normalized"),
    main = "ACF: Main Two-way RE + AR(1) Normalized Residuals")
acf(resid(model_inflation_re_twoway_ar1, type = "normalized"),
    main = "ACF: Inflation Two-way RE + AR(1) Normalized Residuals")


