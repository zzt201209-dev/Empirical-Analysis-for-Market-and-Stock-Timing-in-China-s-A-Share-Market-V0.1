

# ==============================================================================
# Part 2: Stock Selection Strategy (The 4 Steps)
# ==============================================================================

# Read Stock Data from csv
stock_list <- read.csv("stock_file_list.csv")
stock_list_code <- stock_list$file_name



stock_df <- read.csv("sz_002050.csv")
stock_df$date <- as.Date(stock_df$date)
# Create xts object for easier handling
stock_xts <- xts(stock_df[,c("open","high","low","close","volume")], order.by=stock_df$date)
# Filter stock data to match Test Period
stock_xts <- window(stock_xts, start=as.Date("2015-01-01"), end=as.Date("2025-12-31"))

# Storage for results
buy_signals <- c()
returns_100d <- c()
returns_60d <- c()

# Parameters
# Need at least 1 year of history for "Historical High" calculation
min_history_req <- 250

# --- Main Loop: Iterate through each trading day in Test Set ---
# Start from 101 because we need 100 days for Step 3 rolling window
valid_dates <- index(stock_xts)

for (i in 101:(length(valid_dates)-100)) { # Stop 100 days early to allow calculation of holding return
  
  curr_date <- valid_dates[i]
  
  # 0. Check Market Filter (OMC)
  # Find the market status for this date
  is_mkt_safe <- coredata(market_safe_xts[curr_date])
  
  # If market is not safe or data missing, skip
  if (length(is_mkt_safe) == 0 || !is_mkt_safe) {
    next 

  }
  
  # Extract Data Slices
  # Data up to today (t)
  count_mkt <- count_mkt + 1 # Count the vaild days passing the OMC
  hist_price <- stock_xts[1:i, "close"]
  hist_vol   <- stock_xts[1:i, "volume"]
  hist_high  <- stock_xts[1:i, "high"]
  hist_low   <- stock_xts[1:i, "low"]
  
  P_t <- as.numeric(coredata(hist_price[i]))
  
  # -----------------------------------------------------------------
  # Step 1: Validate Upward Trend (Strong Performance)
  # -----------------------------------------------------------------
  # A. Current price >= 0.75 * Historical High (Assume 250-day high)
  lookback_hist <- max(1, i - 250)
  historical_high <- max(hist_high[lookback_hist:i])
  cond_1a <- P_t >= 0.75 * historical_high
  
  # B. Highest price in past 90 days formed by uptrend <= 60 days with >50% gain
  window_90 <- max(1, i - 90):i
  high_90_val <- max(hist_high[window_90])
  # Find which day index had this high
  # Note: logic implies finding the specific peak and checking the rally leading to it
  idx_peak <- window_90[which.max(hist_high[window_90])]
  
  # Look back 60 days from the peak
  window_rally <- max(1, idx_peak - 60):idx_peak
  low_rally_val <- min(hist_low[window_rally])
  
  # Calculate gain
  rally_gain <- (high_90_val - low_rally_val) / low_rally_val
  cond_1b <- rally_gain >= 0.30
  
  if (!cond_1a || !cond_1b) next# Skip if Step 1 fails
  count_step1 <- count_step1 + 1 # Count the trading days which passed Step 1
  
  # -----------------------------------------------------------------
  # Step 2: Characterize Cup Bottom (Shrinking Vol & Volume)
  # -----------------------------------------------------------------
  # Calculate returns
  returns <- diff(log(hist_price))[-1]
  
  # A. Volatility Convergence: SD(15) < 0.8 * SD(60)
  if (i < 61) next
  sd_15 <- sd(returns[(length(returns)-14):length(returns)])
  sd_60 <- sd(returns[(length(returns)-59):length(returns)])
  cond_2a <- sd_15 < (0.8 * sd_60)
  
  # B. Shrinking Volume: Mean(Vol, 10) < 0.9 * Mean(Vol, 50)
  vol_vec <- as.numeric(coredata(hist_vol))
  mean_vol_10 <- mean(vol_vec[(i-9):i])
  mean_vol_50 <- mean(vol_vec[(i-49):i])
  cond_2b <- mean_vol_10 < (0.9 * mean_vol_50)
  
  if (!cond_2a || !cond_2b) next # Skip if Step 2 fails
  count_step2 <- count_step2 + 1  # Count the trading days which passed Step 2
  
  # -----------------------------------------------------------------
  # Step 3: Identify the Buying Point (Momentum via ARIMA)
  # -----------------------------------------------------------------
  # Rolling window 1 to 100 days (past 100 days)
  train_start <- i - 100
  train_end <- i - 1 # Use data up to yesterday to forecast today
  
  train_series <- hist_price[train_start:train_end]
  
  # Auto ARIMA (Suppress warnings for speed)
  fit_arima <- tryCatch(auto.arima(train_series), error=function(e) NULL)
  if (is.null(fit_arima)) next
  
  # Forecast today (h=1)
  fc <- forecast(fit_arima, h=1, level=80) # 80% CI
  upper_bound <- fc$upper[1]
  
  # Condition: Actual Close > Predicted Upper Bound (Breakout)
  cond_3 <- P_t > upper_bound
  
  if (!cond_3) next # Skip if Step 3 fails
  count_step3 <- count_step3 + 1 # Count the trading days which passed Step 3
  
  # -----------------------------------------------------------------
  # Step 4: Volume Confirmation (VAR & Granger Causality)
  # -----------------------------------------------------------------
  # Prepare data for VAR: Returns and Log-Volume Changes
  # Use recent window (e.g., past 20 days) for local causality
  var_window_start <- i - 20
  var_window_end <- i
  
  sub_ret <- diff(log(hist_price[var_window_start:var_window_end]))
  sub_vol <- diff(log(hist_vol[var_window_start:var_window_end]))
  
  # Remove NAs/Infs
  var_data <- cbind(sub_ret, sub_vol)
  var_data <- var_data[complete.cases(var_data),]
  colnames(var_data) <- c("ret", "vol")
  
  # Check if enough data
  if (nrow(var_data) < 20) next
  
  # Fit VAR model (Lag selection 2 or AIC)
  # We use p=2 as a standard assumption for daily data short interaction
  fit_var <- tryCatch(VAR(var_data, p=2, type="const"), error=function(e) NULL)
  
  if (is.null(fit_var)) next
  
  # Granger Causality Test: Does Volume cause Returns?
  granger_test <- causality(fit_var, cause = "vol")
  p_val <- granger_test$Granger$p.value
  
  cond_4 <- p_val < 0.95
  
  if (!cond_4) next # Skip if Step 4 fails
  count_step4 <- count_step4 + 1
  
  # =================================================================
  # EXECUTION: BUY SIGNAL TRIGGERED
  # =================================================================
  buy_date <- curr_date
  buy_price <- P_t
  
  # Calculate Return over holding period (100 days)
  # We checked i < length - 100 in loop condition, so safe to access
  sell_price <- as.numeric(coredata(stock_xts[i + 100, "close"]))
  sell_price2 <- as.numeric(coredata(stock_xts[i + 60, "close"]))
  holding_ret <- (sell_price - buy_price) / buy_price
  holding_ret2 <- (sell_price2 - buy_price) / buy_price
  
  # Record
  buy_signals <- c(buy_signals, as.character(buy_date))
  returns_100d <- c(returns_100d, holding_ret)
  returns_60d <- c(returns_60d, holding_ret2)
  
  print(paste("BUY SIGNAL @", buy_date, "| Price:", buy_price, "| 100-Day Return:", round(holding_ret*100, 2), "%"))
  print(paste("BUY SIGNAL @", buy_date, "| Price:", buy_price, "| 60-Day Return:", round(holding_ret2*100, 2), "%"))
}



