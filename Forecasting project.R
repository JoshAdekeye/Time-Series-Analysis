## Load libraries
library(tidyverse); library(lubridate); library(forecast); library(tseries)
library(ggplot2); library(vars); library(prophet); library(zoo)
library(scales); library(caret); library(tsibble); library(feasts)
library(keras)
library(dplyr)

## Load data & basic prep
file <- "C:/Users/ADMIN/Desktop/Data Science/R Programming/Time Series Analysis/Datasets/medical_time_series_dataset.csv"
df <- read_csv(file, col_types = cols(date = col_date(format = "")))

## Ensure sorted
df <- df %>% arrange(date)

## Inspect
glimpse(df)
summary(df)

## Exploratory Data Analysis (plots + seasonality)
## Convert to ts object for single-variable ts functions (daily -> frequency 7 or 365)
## We'll keep date column in plotting and use ts for modelling where needed.

## Quick time-series plot for each variable
df_long <- df %>%
  pivot_longer(cols = -date, names_to = "series", values_to = "value")

## Basic multi-facet line charts
ggplot(df_long, aes(x = date, y = value, color = series)) +
  geom_line() +
  facet_wrap(~series, scales = "free_y", ncol = 1) +
  theme_minimal() +
  labs(title = "Time Series Trends", x = "Date", y = "Count")

## Smoothed Trends
ggplot(df, aes(x = date, y = flu_cases)) +
  geom_line(color = "steelblue") +
  geom_smooth(method = "loess", span = 0.2, se = FALSE, color = "red") +
  theme_minimal() +
  labs(title = "Flu Cases Over Time", x = "Date", y = "Flu Cases")

ggplot(df, aes(x = date, y = hospital_admissions)) +
  geom_line(color = "steelblue") +
  geom_smooth(method = "loess", span = 0.2, se = FALSE, color = "red") +
  theme_minimal() +
  labs(title = "Hospital Readmissions Over Time", x = "Date", y = "Hospital Readmissions")

ggplot(df, aes(x = date, y = icu_patients)) +
  geom_line(color = "steelblue") +
  geom_smooth(method = "loess", span = 0.2, se = FALSE, color = "red") +
  theme_minimal() +
  labs(title = "ICU Patients Over Time", x = "Date", y = "ICU Patients")

## Epidemic Curves (Epi Curves)
ggplot(df, aes(x = date, y = covid_cases)) +
  geom_col(fill = "tomato", width = 1) +
  theme_minimal() +
  labs(title = "Epi Curve - COVID Cases", x = "Date", y = "Daily Cases")

## Weekly epi curve
df_weekly <- df %>%
  mutate(week = lubridate::floor_date(date, "week")) %>%
  group_by(week) %>%
  summarise(covid_cases = sum(covid_cases), flu_cases = sum(flu_cases))

ggplot(df_weekly, aes(x = week, y = covid_cases)) +
  geom_col(fill = "darkred") +
  theme_minimal() +
  labs(title = "Weekly Epi Curve - COVID Cases", x = "Week", y = "Cases")

## Comparing Epi Curves (COVID vs Flu)
df_weekly_long <- df_weekly %>%
  pivot_longer(cols = -week, names_to = "disease", values_to = "cases")

ggplot(df_weekly_long, aes(x = week, y = cases, fill = disease)) +
  geom_col(position = "dodge") +
  theme_minimal() +
  labs(title = "Weekly Epi Curves - COVID vs Flu", x = "Week", y = "Cases")

## Overlay Hospital Admissions with Cases
ggplot(df, aes(x = date)) +
  geom_line(aes(y = covid_cases, color = "COVID Cases")) +
  geom_line(aes(y = hospital_admissions, color = "Admissions")) +
  scale_y_continuous(sec.axis = sec_axis(~., name = "Admissions")) +
  theme_minimal() +
  labs(title = "COVID Cases vs Hospital Admissions", y = "Counts", color = "Series")

## Seasonal Plots
library(forecast)

ts_flu <- ts(df$flu_cases, frequency = 365, start = c(2020,1))
ggseasonplot(ts_flu, year.labels = TRUE, year.labels.left = TRUE) +
  labs(title = "Seasonal Plot of Flu Cases", x = "Month", y = "Flu Cases")

## Decomposition example (STL) for hospital_admissions (daily seasonality ~ weekly + yearly)
ts_adm <- ts(df$hospital_admissions, frequency = 7, start = decimal_date(min(df$date)))
stl_adm <- stl(ts_adm, s.window = "periodic", robust = TRUE)
plot(stl_adm, main = "STL decomposition - hospital_admissions (weekly freq)")

## Correlation & Cross-Correlation (lags)
## Lagged correlation between flu_cases and hospital_admissions
## Compute cross-correlation function (CCF)
ts_flu  <- ts(df$flu_cases, frequency=7)
ts_adm  <- ts(df$hospital_admissions, frequency=7)
ccf_res <- ccf(ts_flu, ts_adm, lag.max = 30, main = "CCF: flu_cases -> hospital_admissions (lags)")

## Numeric cross-correlation values
ccf_values <- stats::ccf(ts_flu, ts_adm, plot = FALSE)
head(ccf_values)

## CCF tells whether increases in flu_cases at time t are associated with increases in hospital_admissions at t + lag (positive lag means flu leads admissions). Look for peaks at positive lags to identify lead/lag relationships.
# Pairwise correlation matrix (including lag 0)
corr_mat <- df %>% dplyr::select(-date) %>% cor()
round(corr_mat, 3)

## gives contemporaneous correlation across variables; useful baseline for multivariate modelling.

## Univariate Forecasting: ARIMA / SARIMA
## Split train/test
h <- 30  # forecast horizon (days)
train_adm <- head(df, nrow(df)-h)
test_adm  <- tail(df, h)

ts_train_adm <- ts(train_adm$hospital_admissions, frequency=7)

## Auto ARIMA
fit_arima <- auto.arima(ts_train_adm, seasonal = TRUE, stepwise=FALSE, approximation=FALSE)
summary(fit_arima)

## Forecast
f_arima <- forecast(fit_arima, h = h)
autoplot(f_arima) + autolayer(ts(test_adm$hospital_admissions), series="actual")
accuracy(f_arima, test_adm$hospital_admissions)

## auto.arima chooses parsimonious ARIMA/SARIMA. The forecast plot shows predicted vs actual; accuracy outputs RMSE, MAE, MAPE. Use residual diagnostics (checkresiduals(fit_arima)) to assess model fit.

## Residual diagnostics
checkresiduals(fit_arima)

## Prophet (handles multiple seasonalities & holidays)
## Prepare data for prophet
df_prop <- df %>% dplyr::select(ds = date, y = hospital_admissions)

m <- prophet(df_prop, yearly.seasonality = TRUE, weekly.seasonality = TRUE, daily.seasonality = FALSE)
future <- make_future_dataframe(m, periods = h)
fc_prop <- predict(m, future)

## Plot
plot(m, fc_prop) + ggtitle("Prophet forecast - hospital_admissions")
prophet_plot_components(m, fc_prop)

## Merge with test
pred_prop <- tail(fc_prop$yhat, h)
metrics_prop <- postResample(pred = pred_prop, obs = test_adm$hospital_admissions)
metrics_prop

## Multivariate Forecasting: VAR
## Use a subset of variables, e.g. admissions, icu, flu, covid
vars_df <- df %>% dplyr::select(date, hospital_admissions, icu_patients, flu_cases, covid_cases) %>% 
  mutate(across(-date, ~ts(.x, frequency=7)))

## Build ts matrix (use weekly frequency)
mat_ts <- ts(df %>% dplyr::select(hospital_admissions, icu_patients, flu_cases, covid_cases), frequency=7)

## Stationarity check (ADF)
apply(mat_ts, 2, function(x) adf.test(x)$p.value)

## If non-stationary, take differences
dmat_ts <- diff(mat_ts, differences = 1)

## Select lag order
VARselect(dmat_ts, lag.max = 14, type = "both")

## Fit VAR with selected lag p (for example p=7; replace with chosen p)
p <- 7
var_fit <- VAR(dmat_ts, p = p, type = "both")
summary(var_fit)

# Forecast
var_fc <- predict(var_fit, n.ahead = h)

## Extract hospital_admissions forecasts (remember these are for differenced series; need to convert back)
## Reconstruct level forecasts by adding last observed value
last_obs <- tail(df$hospital_admissions, 1)

## Build cumulative sum of diffs for hospital_admissions
fdiff <- var_fc$fcst$hospital_admissions[, "fcst"]
h_var_level <- last_obs + cumsum(fdiff)
h_var_level[1:5]

## VAR models joint dynamics across multiple series. Important steps: stationarity tests (ADF), differencing if needed, selecting lag order, then forecasting. Reconstructing levels from differenced forecasts requires adding cumulative diffs to the last observed value.

## Anomaly Detection (STL residual + z-score)
## Use STL residuals from earlier
resid_adm <- stl_adm$time.series[, "remainder"]  # from earlier STL

## Compute z-score
z <- (resid_adm - mean(resid_adm, na.rm=TRUE)) / sd(resid_adm, na.rm=TRUE)
threshold <- 3
anoms_idx <- which(abs(z) > threshold)
anoms_dates <- df$date[anoms_idx]
anoms <- tibble(date = anoms_dates, value = df$hospital_admissions[anoms_idx], z = z[anoms_idx])
anoms

## Plot anomalies
ggplot(df, aes(x=date, y=hospital_admissions)) +
  geom_line() +
  geom_point(data = anoms, aes(x=date, y=value), color = "red", size=2) +
  labs(title = "Anomaly detection (STL residual z-score)", subtitle = paste("Threshold:", threshold))

## Causal / Lag Regression (Distributed Lag Model)
## Build a distributed-lag model: admissions ~ lagged flu + lagged covid + avg_temp (lags up to 14 days)
max_lag <- 14
df_lag <- df %>% arrange(date)

## Create lagged flu and covid columns
for (l in 0:max_lag) {
  df_lag <- df_lag %>%
    mutate(!!paste0("flu_lag", l) := lag(flu_cases, n = l),
           !!paste0("covid_lag", l) := lag(covid_cases, n = l))
}

## Remove initial NA rows
df_lag2 <- df_lag %>% drop_na()

## Fit linear model with distributed lags (we'll use a subset to avoid multicollinearity)
## Example: include lags 0,3,7,14 for each predictor
lags_use <- c(0,3,7,14)
lm_formula <- as.formula(paste("hospital_admissions ~ avg_temp +",
                               paste(paste0("flu_lag", lags_use), collapse = " + "), "+",
                               paste(paste0("covid_lag", lags_use), collapse = " + ")))
dlm_fit <- lm(lm_formula, data = df_lag2)
summary(dlm_fit)

## Interpret coefficients
coef_summary <- broom::tidy(dlm_fit)
coef_summary

## Evaluation & Rolling-window Cross-validation
## Evaluation functions
rmse <- function(obs, pred) sqrt(mean((obs - pred)^2))
mae  <- function(obs, pred) mean(abs(obs - pred))
mape <- function(obs, pred) mean(abs((obs - pred) / obs)) * 100

## Example: Rolling forecast origin for ARIMA over the last 180 days
library(forecast)
h_roll <- 7
n_total <- nrow(df)
start_point <- n_total - 180 - h_roll + 1
errors <- list()

for (i in start_point:(n_total - h_roll)) {
  train_ts <- ts(df$hospital_admissions[1:i], frequency = 7)
  model_tmp <- auto.arima(train_ts, seasonal = TRUE, stepwise = TRUE, approximation = TRUE)
  f_tmp <- forecast(model_tmp, h = h_roll)
  obs <- df$hospital_admissions[(i+1):(i+h_roll)]
  pred <- as.numeric(f_tmp$mean)
  errors[[length(errors)+1]] <- c(RMSE = rmse(obs, pred), MAE = mae(obs, pred), MAPE = mape(obs, pred))
}
err_mat <- do.call(rbind, errors)
colMeans(err_mat)
