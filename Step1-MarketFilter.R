########## Final Project: Market Timing and Stock Selection in A-Share Market
#### CAUTION: Investing involves RISK. This strategy is for reference only.
#### Part One: Market Filter for the Operable Market Conditions (OMC)

# 1. Load Libraries
library(rugarch)
library(mFilter)
library(forecast)
library(xts)
library(vars)     # For VAR model and Granger Causality
library(tseries)  # For some time series utility

# ==============================================================================
#### Part 1: Market Filter
# ==============================================================================

## Read market data(the hs300index)
data <- read.csv("market_data_2005_2025.csv") 
data$date <- as.Date(data$date)
hs300 <- xts(data$hs300_close, order.by=data$date)

## Split Training and Test set Since I will use the 2015-2025 stock price and
# volume for strategy test,the traning set is set to be 2005-2014
train_end_date <- as.Date("2014-12-31")
train_data <- window(hs300, end=train_end_date)
test_data  <- window(hs300, start=as.Date("2015-01-01"), end=as.Date("2025-12-31"))

# --- Training Phase (Determine Parameters) ---
train_ret <- diff(log(train_data))[-1]

# GARCH Fit on Training Data
spec <- ugarchspec(variance.model=list(model="sGARCH", garchOrder=c(1,1)),
                   mean.model=list(armaOrder=c(0,0)))
fit_train <- ugarchfit(spec, train_ret)
train_sigma <- sigma(fit_train)

# Determine Volatility Threshold (95th percentile)
vol_threshold <- quantile(train_sigma, 0.95)
print(paste("The volatility threshold (from Train Set):", round(vol_threshold, 4)))




# --- Test Phase (Generate Signals for 2015~2025) ---
# 1. Calculate Test Set Volatility
# Option A: Refit rolling (Slow) / Option B: Use fixed spec (Fast). 
# We use 'ugarchfilter' with fixed coefficients from training for strict out-of-sample testing
spec_fixed <- spec
setfixed(spec_fixed) <- as.list(coef(fit_train))
test_ret <- diff(log(test_data))[-1]
filter_test <- ugarchfilter(spec_fixed, test_ret)
test_sigma <- sigma(filter_test)

clean_test_data <- na.omit(test_data)
log_price_vector <- as.numeric(coredata(log(clean_test_data)))

# 2. Use the Smoothing Spline as an alternative for HP to extract trend
fit_spline <- smooth.spline(log_price_vector, spar = 0.7)
# Extract the trend component
trend_values <- fit_spline$y
test_trend <- xts(trend_values, order.by=index(clean_test_data))
# Calculate the trend
test_trend_slope <- diff(test_trend)
# Visually check whether the trend is reasonable.
plot(clean_test_data, main="Price vs Trend (Spline)")
lines(exp(test_trend), col="red", lwd=2)

# 3. Combine to generate Market Safe Signal
common_index <- index(test_ret)
market_safe <- rep(FALSE, length(common_index))

# Loop to determine daily market status
slope_xts <- xts(as.numeric(test_trend_slope), order.by=index(test_trend))
sigma_xts <- xts(as.numeric(test_sigma), order.by=index(test_ret))
aligned_slope <- slope_xts[common_index]
aligned_sigma <- sigma_xts[common_index]
market_safe <- rep(FALSE, length(common_index))

# Counter introduced
count_total <- 0
count_mkt <- 0
count_step1 <- 0
count_step2 <- 0
count_step3 <- 0
count_step4 <- 0

# Day-to Day inspection of OMC
for(i in 1:length(common_index)) {
  
  # extract today's volatality and trend component
  val_slope <- as.numeric(aligned_slope[i])
  val_sigma <- as.numeric(aligned_sigma[i])
  
  # Check whether the OMC is satisfied
  if (!is.na(val_slope) && !is.na(val_sigma) && 
      val_slope > 0 && val_sigma < vol_threshold) {
    
    market_safe[i] <- TRUE
    count_total <- count_total + 1
  }
}

market_safe_xts <- xts(market_safe, order.by=common_index)
print("Market Filter execution completed!")






