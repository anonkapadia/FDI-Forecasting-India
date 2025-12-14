# Forecasting Foreign Direct Investment (FDI) in India

# 1. Load Libraries
library(tidyverse)
library(forecast)
library(vars)
library(tseries)
library(zoo)
library(lubridate)


# 2. DOWNLOAD DATA (OFFICIAL SOURCES)


# Exchange Rate (INR/USD) – FRED
ex_url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=DEXINUS"
ex_data <- read.csv(ex_url)
ex_data$date <- as.Date(ex_data$DATE)
ex_data$EXRATE <- as.numeric(ex_data$DEXINUS)

# Convert to quarterly average
ex_q <- ex_data %>%
  mutate(qtr = as.yearqtr(date)) %>%
  group_by(qtr) %>%
  summarise(EXRATE = mean(EXRATE, na.rm = TRUE))

# Industrial Production Index (India) – FRED (Quarterly)
ipi_url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=INDPROINDQ"
ipi_data <- read.csv(ipi_url)
ipi_data$qtr <- as.yearqtr(ipi_data$DATE)
ipi_data$IPI <- as.numeric(ipi_data$INDPROINDQ)

ipi_q <- ipi_data %>%
  select(qtr, IPI)

# FDI Data – RBI (prepared CSV version)
fdi_data <- read.csv("india_fdi_rbi_quarterly.csv")

fdi_data$qtr <- as.yearqtr(fdi_data$DATE)
fdi_data$FDI <- as.numeric(fdi_data$FDI)

fdi_q <- fdi_data %>%
  select(qtr, FDI)


# 3. MERGE DATASETS


data <- fdi_q %>%
  left_join(ex_q, by = "qtr") %>%
  left_join(ipi_q, by = "qtr") %>%
  drop_na()


# 4. CREATE TIME SERIES OBJECTS


start_year <- year(min(data$qtr))
start_qtr  <- quarter(min(data$qtr))

fdi_ts <- ts(data$FDI, start = c(start_year, start_qtr), frequency = 4)
ex_ts  <- ts(data$EXRATE, start = c(start_year, start_qtr), frequency = 4)
ipi_ts <- ts(data$IPI, start = c(start_year, start_qtr), frequency = 4)


# 5. STATIONARITY TESTS


adf.test(fdi_ts)
adf.test(ex_ts)
adf.test(ipi_ts)

# Log-differencing
dfdi <- diff(log(fdi_ts))
dex  <- diff(log(ex_ts))
dipi <- diff(log(ipi_ts))

# ADF on differenced series
adf.test(na.omit(dfdi))
adf.test(na.omit(dex))
adf.test(na.omit(dipi))


# 6. FIGURE A1: ACF & PACF


par(mfrow = c(2,1))

acf(dfdi, main = "Figure A1: ACF of Differenced Log FDI")
pacf(dfdi, main = "Figure A1: PACF of Differenced Log FDI")

par(mfrow = c(1,1))


# 7. SARIMA MODEL


sarima_model <- auto.arima(
  fdi_ts,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE
)

summary(sarima_model)


# 8. SARIMA FORECAST


sarima_fc <- forecast(sarima_model, h = 4)

autoplot(sarima_fc) +
  ggtitle("Figure 1: SARIMA Forecast of India's FDI") +
  ylab("FDI (USD Millions)") +
  xlab("Year")


# 9. VAR DATASET


var_data <- na.omit(cbind(dfdi, dex, dipi))
colnames(var_data) <- c("FDI", "EXRATE", "IPI")


# 10. LAG SELECTION

VARselect(var_data, lag.max = 8, type = "const")


# 11. ESTIMATE VAR(2)

var_model <- VAR(var_data, p = 2, type = "const")
summary(var_model)


# 12. VAR DIAGNOSTICS

serial.test(var_model, lags.pt = 16, type = "PT.asymptotic")
plot(stability(var_model))


# 13. VAR FORECAST

var_fc <- predict(var_model, n.ahead = 4)

fdi_fc <- var_fc$fcst$FDI[,1]
ex_fc  <- var_fc$fcst$EXRATE[,1]
ipi_fc <- var_fc$fcst$IPI[,1]


# 14. FIGURE A2: VAR FORECAST PLOTS

par(mfrow = c(3,1))

plot(fdi_fc, type = "l",
     main = "Figure A2: VAR Forecast of FDI",
     ylab = "Δ Log FDI")

plot(ex_fc, type = "l",
     main = "Figure A2: VAR Forecast of Exchange Rate",
     ylab = "Δ Log EXRATE")

plot(ipi_fc, type = "l",
     main = "Figure A2: VAR Forecast of IPI",
     ylab = "Δ Log IPI")

par(mfrow = c(1,1))

# 15. FORECAST TABLE (PAPER-READY)

forecast_table <- data.frame(
  Quarter = c("2025 Q1", "2025 Q2", "2025 Q3", "2025 Q4"),
  dFDI = round(fdi_fc, 2),
  dEXRATE = round(ex_fc, 2),
  dIPI = round(ipi_fc, 2)
)

print(forecast_table)

