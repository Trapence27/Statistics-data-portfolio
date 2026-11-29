setwd("C:/Users/TRAPENCE/Documents/GitHub/Statistics-data-portifolio/projects/malawi-gdp-growth-forecasting")

library(readxl)
library(tidyverse)

data <- read_xlsx("Data/Mydata27.xlsx")
data <- read_xlsx("Data/Mydata27.xlsx")

long27 <- data %>%
  pivot_longer(
    cols = -Year,
    names_to = "Years",
    values_to = "GDP_Growth"
  )

print(long27)
long27<-long27[, c (2,3)]
view(long27)
ggplot (long27, aes(Years, GDP_Growth))+geom_line(aes(group = 1))
library(vars)
class(long27)
library(forecast)
library(tseries)
gdptime <- ts(
  long27$GDP_Growth,
  start = 1961,
  frequency = 1
)
# Convert Years to numeric
long27$Years <- as.numeric(long27$Years)

# Plot Malawi GDP Growth
ggplot(long27, aes(x = Years, y = GDP_Growth)) +
  geom_line(aes(group = 1), color = "blue") +
  scale_x_continuous(breaks = seq(1960, 2025, by = 10)) +
  labs(
    title = "Malawi GDP Growth (1961–2024)",
    x = "Year",
    y = "GDP Growth (%)"
  ) +
  theme_minimal()
ggplot(long27, aes(Years, GDP_Growth)) +
geom_line(aes(group = 1), color = "blue") +
scale_x_continuous(breaks = seq(1960, 2025, by = 10)) +
labs(title = "Malawi GDP Growth (1961–2024)",
x = "Year",
y = "GDP Growth (%)") +
theme_minimal()
class(long27)
class(gdptime)
plot(gdptime)
plot.ts(gdptime)
plot.ts(gdptime, main = "Quarterly GDP",
col = "blue", lwd = 2)
acf(gdptime)
pacf(gdptime)
adf.test(gdptime)
gdp_model<-auto.arima(gdptime, ic="aic", trace = TRUE)
gdp_model
auto.arima(gdptime)
estimates<-coef(gdp_model)
acf(ts(gdp_model$residuals))
pacf(ts(gdp_model$residuals))
adf.test(gdp_model$residuals)
Box.test(gdp_model$residuals, lag = 5,type = "Ljung-Box")
checkresiduals(gdp_model)
shapiro.test(residuals(gdp_model))
qqnorm(residuals(gdp_model))
# Fit Exponential Smoothing model
ets_model <- ets(gdptime)

# Display ETS model summary
summary(ets_model)

# Normal Q-Q plot for ARIMA residuals
qqline(residuals(gdp_model), col = "red")
Box.test(residuals(ets_model), lag = 5, type = "Ljung-Box")

mygdp_forecast<- forecast(gdp_model, level = c(95), h=5)
print(mygdp_forecast)
plot(
  mygdp_forecast,
  main = "Malawian Quarterly GDP Growth Rate Forecast (5-Year Horizon)",
  xlab = "Year",
  ylab = "GDP Growth Rate (%)",
  col = "red",
  shadecols = c("gray80", "gray90")
)

Box.test(mygdp_forecast$residuals, lag = 5, type = "Ljung-Box")
