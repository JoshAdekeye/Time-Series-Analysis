## Load necessary libraries
library(forecast)
library(tseries)
library(ggplot2)
library(readxl)

## Load and inspect the dataset
diabetes <- read.csv("C:/Users/PC/OneDrive/Desktop/Data Science/Datasets/Datasets/Diabetes.csv")
head(diabetes)
str(diabetes)
min(diabetes$Year)
max(diabetes$Year)

## Convert the data into a time series object
diabetes <- ts(diabetes$Diabetes_prevalence, start = c(2010, 1),
               end = c(2024, 12), frequency = 12)
attributes(diabetes)

## Create a time series plot
plot(diabetes, main = "Diabetes Prevalence in Kenya(2010-2024)",
     xlab = "Time", ylab = "Diabetes Prevalence")
abline(reg = lm(diabetes~time(diabetes)))

## Create a general trend
plot(aggregate(diabetes, FUN = mean), ylab = "Diabetes Prevalence", main = "Prevalence of Diabetes")

## Create a season plot
ggseasonplot(diabetes, main = "Seasonal Plot of Diabetes Prevalence",
             ylab = "Diabetes Prevalence")

## Decomposition of the Time series
decomposition <- decompose(diabetes)
plot(decomposition)

## Check for Stationarity
# Plot the ACF plot
ggAcf(diabetes)

# Plot the PACF plot
ggPacf(diabetes)

## Perform ADF test
adf.test(diabetes, k = 15)

## Perform KPSS test
kpss.test(diabetes)

## Model building
arima_model <- auto.arima(diabetes)
summary(arima_model)

## Perform residual diagnostic analysis
acf(ts(arima_model$residuals))
pacf(ts(arima_model$residuals))

## Plot a histogram of residuals
residuals <- residuals(arima_model)
hist(residuals, main="Histogram of Residuals", 
     xlab="Residuals", col="skyblue", border="black", 
     breaks=20, probability=TRUE)

# Add a normal density curve
lines(density(residuals), col="red", lwd=2)

## Forecasting
forecast_future <- forecast(arima_model, level = c(95), h = 96)
forecast_future

## Visualize your Predictions
plot(forecast_future)
forecast_df <- data.frame(
  Date = time(forecast_future$mean),
  Forecast = as.numeric(forecast_future$mean),
  Lower = as.numeric(forecast_future$lower[, 1]),
  Upper = as.numeric(forecast_future$upper[, 1]))

# Plot the forecast using ggplot2
ggplot(forecast_df, aes(x = Date, y = Forecast)) +
  geom_line(color = "red") +
  theme_classic()+
  geom_ribbon(aes(ymin = Lower, ymax = Upper), alpha = 0.2) +
  labs(title = "Incidence of Diabetes Forecast", x = "Year", y = "TB Incidence")

## Goodness of fit of the model
#Ljung-Box test
Box.test(forecast_future$residuals, type = "Ljung-Box")

