## Load necessary libraries
library(forecast)
library(tseries)
library(tidyverse)
library(readxl)

## Load and inspect the dataset
data <- read_excel("C:/Users/ADMIN/Desktop/Data Science/Datasets/Time Series/TB Incidence China.xlsx")
colnames(data) = make.names(colnames(data))
glimpse(data)

## Linear Trend Model
## Simple Linear Regression for Trend
# Create time index
data$time_index <- 1:nrow(data)

## Fit linear regression model
linear_model <- lm(TB.incidence.per.100.000.populations. ~ time_index, data = data)
summary(linear_model)

## Predict
data$linear_pred <- predict(linear_model)

## Plot
ggplot(data, aes(x = Time)) +
  geom_line(aes(y = TB.incidence.per.100.000.populations.), color = "black") +
  geom_line(aes(y = linear_pred), color = "blue", linetype = "dashed") +
  ggtitle("Linear Trend Model: TB Incidence Over Time") +
  ylab("TB Incidence") + xlab("Date") +
  theme_minimal()
