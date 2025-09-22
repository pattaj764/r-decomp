library(quantmod)
library(tsibble)

getSymbols("ORCL", src = "yahoo", from = "2020-01-01", to = "2025-01-01")
orcl_close <- Cl(ORCL)

# daily time series
orcl_daily <- to.daily(orcl_close, indexAt = "lastof", OHLC = FALSE)
orcl_dts <- ts(as.numeric(orcl_daily), start = c(2020,1), frequency = 365)

# monthly time series
orcl_monthly <- to.monthly(orcl_close, indexAt = "lastof", OHLC = FALSE)
orcl_mts <- ts(as.numeric(orcl_monthly), start = c(2020,1), frequency = 12)


daily_classical <- decompose(orcl_dts)
monthly_classical <- decompose(orcl_mts)


library(mFilter)

# --- STL Decomposition ---
fit <-stl(orcl_dts, s.window = "periodic")
Tt <- fit$time.series[, "trend"]
St <- fit$time.series[, "seasonal"]
Rt <- fit$time.series[, "remainder"]
# --- HP Filter to extract cycle ---
hp <- hpfilter(orcl_dts - St, freq = 129600)
Ct <- hp$cycle

d_cycle <- orcl_dts - daily_classical$trend - daily_classical$seasonal #cycle line

par(mfrow=c(6,2), mar=c(4,4,2,1)) # 3 rows, 2 cols
plot(orcl_dts, main="Observed ORCL Monthly Close", ylab="Value", xlab="Time")
plot(daily_classical$trend, main="Trend (Classical)", ylab="Value", xlab="Time")
plot(monthly_classical$seasonal, main="Seasonal (Classical)", ylab="Value", xlab="Time")
plot(orcl_dts - daily_classical$trend - daily_classical$seasonal, main="Remainder, Cycle (Classical)", ylab="Value", xlab="Time")

plot(Tt, main= "Trend T_t (STL)", ylab="Value", xlab="Time")
plot(St, main="Seasonality S_t (STL)" ,  ylab="Value", xlab="Time")
plot(Ct, main="Cycle C_t (HP Filter)" , ylab="Value", xlab="Time")