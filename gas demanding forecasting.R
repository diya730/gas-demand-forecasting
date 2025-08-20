# Load necessary libraries
library(tidyverse)
library(forecast)
library(tseries)
library(shiny)
library(shinydashboard)

# Load dataset
data <- read.csv("C:/Users/Diya/Downloads/gasdemand - Sheet1.csv")
ts_data <- ts(data$Gasoline, frequency = 12)  # Assuming monthly data

# Plot time series
autoplot(ts_data) + ggtitle("Gasoline Demand Over Time") + ylab("Demand") + xlab("Time")
summary(ts_data)

# Additive decomposition
decomp_add <- decompose(ts_data, type = "additive")
autoplot(decomp_add)

# Multiplicative decomposition
decomp_mult <- decompose(ts_data, type = "multiplicative")
autoplot(decomp_mult)
acf(ts_data, main="ACF of Original Series")
pacf(ts_data, main="PACF of Original Series")
# Check for stationarity
adf.test(ts_data)

# If non-stationary, difference the data
diff_data <- diff(ts_data)
adf.test(diff_data)

# Plot ACF and PACF after differencing
acf(diff_data)
pacf(diff_data)
# Fit ARIMA model
auto_fit <- auto.arima(ts_data)
summary(auto_fit)
checkresiduals(auto_fit)
sarima_fit <- auto.arima(ts_data, seasonal = TRUE)
summary(sarima_fit)
library(rugarch)

# Check for heteroscedasticity
Box.test(auto_fit$residuals^2, type = "Ljung-Box")

# GARCH Model
spec <- ugarchspec(variance.model = list(model = "sGARCH"),
                   mean.model = list(armaOrder = c(1,1)))
fit_garch <- ugarchfit(spec = spec, data = ts_data)
show(fit_garch)
library(rugarch)


# Check for heteroscedasticity
Box.test(auto_fit$residuals^2, type = "Ljung-Box")

# GARCH Model
spec <- ugarchspec(variance.model = list(model = "sGARCH"),
                   mean.model = list(armaOrder = c(1,1)))
fit_garch <- ugarchfit(spec = spec, data = ts_data)
show(fit_garch)
forecast_values <- forecast(auto_fit, h=10)
autoplot(forecast_values)
accuracy(forecast_values)
server <- function(input, output) {
  data <- read.csv("gasdemand - Sheet1.csv")
  ts_data <- ts(data$Gasoline, frequency = 12)
  model <- auto.arima(ts_data)
  forecasted <- forecast(model, h = 10)
  
  output$plot <- renderPlot({ autoplot(forecasted) })
  output$table <- renderTable({ data.frame(forecasted) })
}
ui <- dashboardPage(
  dashboardHeader(title = "Gas Demand Forecasting"),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    fluidRow(
      box(plotOutput("plot")),
      box(tableOutput("table"))
    )
  )
)
