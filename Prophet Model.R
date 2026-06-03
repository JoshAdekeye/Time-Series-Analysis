## Load necessary libraries
library(forecast)
library(tseries)
library(tidyverse)
library(readxl)
library(prophet)

## Load and inspect the dataset
data <- read_excel("C:/Users/ADMIN/Desktop/Data Science/Datasets/Time Series/TB Incidence China.xlsx")
colnames(data) = make.names(colnames(data))
glimpse(data)

## Facebook Prophet
## Prepare data: Prophet needs columns named 'ds' (date) and 'y' (value)
prophet_data <- data %>% 
  select(ds = Time, y = TB.incidence.per.100.000.populations.)  # Rename columns

## Fit Prophet model
prophet_model <- prophet(prophet_data, 
                         weekly.seasonality = FALSE,
                         daily.seasonality = FALSE)

## Create future dataframe (98 months ahead)
future <- make_future_dataframe(prophet_model, periods = 98, freq = "month")

## Predict
forecast_prophet <- predict(prophet_model, future)

## Plot
plot(prophet_model, forecast_prophet) +
  ggtitle("Prophet Forecast")

## Components plot (trend, seasonality)
prophet_plot_components(prophet_model, forecast_prophet)

