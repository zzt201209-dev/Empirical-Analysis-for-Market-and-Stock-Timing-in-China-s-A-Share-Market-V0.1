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
library(ggplot2)  # For advanced plotting like boxplots

# ==============================================================================
#### Part 1: Market Filter 
# ==============================================================================

## Read market data(the hs300index)
data <- read.csv("market_data_2005_2025.csv") 
data$date <- as.Date(data$date)
hs300 <- xts(data$hs300_close, order.by=data$date)

## Split Training and Test set
train_end_date <- as.Date("2014-12-31")
train_data <- window(hs300, end=train_end_date)
test_data  <- window(hs300, start=as.Date("2015-01-01"), end=as.Date("2025-12-31"))

# --- Training Phase (Determine Parameters) ---
train_ret <- diff(log(train_data))[-1]
spec <- ugarchspec(variance.model=list(model="sGARCH", garchOrder=c(1,1)),
                   mean.model=list(armaOrder=c(0,0)))
fit_train <- ugarchfit(spec, train_ret)
train_sigma <- sigma(fit_train)
vol_threshold <- quantile(train_sigma, 0.95)
print(paste("The volatility threshold (from Train Set):", round(vol_threshold, 4)))

# --- Test Phase (Generate Market Signals for 2015~2025) ---
spec_fixed <- spec
setfixed(spec_fixed) <- as.list(coef(fit_train))
test_ret <- diff(log(test_data))[-1]
filter_test <- ugarchfilter(spec_fixed, test_ret)
test_sigma <- sigma(filter_test)
clean_test_data <- na.omit(test_data)
log_price_vector <- as.numeric(coredata(log(clean_test_data)))
fit_spline <- smooth.spline(log_price_vector, spar = 0.7)
trend_values <- fit_spline$y
test_trend <- xts(trend_values, order.by=index(clean_test_data))
test_trend_slope <- diff(test_trend)

# Combine to generate Market Safe Signal
common_index <- index(test_ret)
market_safe <- rep(FALSE, length(common_index))
slope_xts <- xts(as.numeric(test_trend_slope), order.by=index(test_trend))
sigma_xts <- xts(as.numeric(test_sigma), order.by=index(test_ret))
aligned_slope <- slope_xts[common_index]
aligned_sigma <- sigma_xts[common_index]

for(i in 1:length(common_index)) {
  val_slope <- as.numeric(aligned_slope[i])
  val_sigma <- as.numeric(aligned_sigma[i])
  if (!is.na(val_slope) && !is.na(val_sigma) && 
      val_slope > 0 && val_sigma < vol_threshold) {
    market_safe[i] <- TRUE
  }
}

market_safe_xts <- xts(market_safe, order.by=common_index)
print("Market Filter execution completed!")


# ==============================================================================
# Part 2: Stock Selection Strategy (Looping through all stocks)
# ==============================================================================

# Read the list of stock files
stock_file_list <- read.csv("stock_file_list.csv")
stock_files <- stock_file_list$file_name

# Create a master data frame to store all trades from all stocks
all_trades_df <- data.frame(StockID = character(),
                            Date = as.Date(character()),
                            BuyPrice = numeric(),
                            Return_100d = numeric(),
                            Return_60d = numeric(),
                            stringsAsFactors = FALSE)

# Outer loop to iterate through each stock file
for (stock_file in stock_files) {
  
  print(paste("================== Processing Stock:", stock_file, "=================="))
  
  # Read individual stock data
  stock_df <- read.csv(stock_file)
  stock_df$date <- as.Date(stock_df$date)
  # Create xts object for easier handling
  stock_xts <- xts(stock_df[,c("open","high","low","close","volume")], order.by=stock_df$date)
  # Filter stock data to match Test Period
  stock_xts <- window(stock_xts, start=as.Date("2015-01-01"), end=as.Date("2025-12-31"))
  
  # Check if there is enough data to proceed
  if(nrow(stock_xts) < 250) { # Min history + holding period
    print(paste("Skipping", stock_file, "due to insufficient data."))
    next
  }
  
  # Storage for results (for this stock only, can be removed but useful for debug)
  buy_signals <- c()
  returns_100d <- c()
  returns_60d <- c()
  
  # Parameters
  min_history_req <- 250
  
  # --- Main Loop: Iterate through each trading day in Test Set ---
  valid_dates <- index(stock_xts)
  
  for (i in 101:(length(valid_dates)-100)) {
    curr_date <- valid_dates[i]
    
    # 0. Check Market Filter (OMC)
    is_mkt_safe_val <- market_safe_xts[curr_date]
    if (length(is_mkt_safe_val) == 0 || !coredata(is_mkt_safe_val)) {
      next
    }
    
    # Extract Data Slices
    hist_price <- stock_xts[1:i, "close"]
    hist_vol   <- stock_xts[1:i, "volume"]
    hist_high  <- stock_xts[1:i, "high"]
    hist_low   <- stock_xts[1:i, "low"]
    P_t <- as.numeric(coredata(hist_price[i]))
    
    # Step 1: Validate Upward Trend
    lookback_hist <- max(1, i - 250)
    historical_high <- max(hist_high[lookback_hist:i])
    cond_1a <- P_t >= 0.75 * historical_high
    window_90 <- max(1, i - 90):i
    high_90_val <- max(hist_high[window_90])
    idx_peak <- window_90[which.max(hist_high[window_90])]
    window_rally <- max(1, idx_peak - 60):idx_peak
    low_rally_val <- min(hist_low[window_rally])
    rally_gain <- (high_90_val - low_rally_val) / low_rally_val
    cond_1b <- rally_gain >= 0.30
    if (!cond_1a || !cond_1b) next
    
    # Step 2: Characterize Cup Bottom (Shrinking Vol & Volume)
    # Calculate returns
    returns <- diff(log(hist_price))[-1]
    
    # Volatility Convergence: SD(15) < 0.8 * SD(60)
    if (i < 61) next
    sd_15 <- sd(returns[(length(returns)-14):length(returns)])
    sd_60 <- sd(returns[(length(returns)-59):length(returns)])
    
    # Shrinking Volume: Mean(Vol, 10) < 0.9 * Mean(Vol, 50)
    vol_vec <- as.numeric(coredata(hist_vol))
    mean_vol_10 <- mean(vol_vec[(i-9):i])
    mean_vol_50 <- mean(vol_vec[(i-49):i])
    
    # Check for NA values that can result from data issues (e.g., trading halts)
    if (is.na(sd_15) || is.na(sd_60) || is.na(mean_vol_10) || is.na(mean_vol_50)) {
      next # If any calculation is invalid, skip this day
    }
    
    cond_2a <- sd_15 < (0.8 * sd_60)
    cond_2b <- mean_vol_10 < (0.9 * mean_vol_50)
    
    if (!cond_2a || !cond_2b) next # Skip if Step 2 fails
    
    # Step 3: Identify the Buying Point (Momentum via ARIMA)
    train_start <- i - 100
    train_end <- i - 1
    train_series <- hist_price[train_start:train_end]
    fit_arima <- tryCatch(auto.arima(train_series), error=function(e) NULL)
    if (is.null(fit_arima)) next
    fc <- forecast(fit_arima, h=1, level=80)
    upper_bound <- fc$upper[1]
    cond_3 <- P_t > upper_bound
    if (!cond_3) next
    
    # Step 4: Volume Confirmation
    var_window_start <- i - 20
    var_window_end <- i
    sub_ret <- diff(log(hist_price[var_window_start:var_window_end]))
    sub_vol <- diff(log(hist_vol[var_window_start:var_window_end]))
    var_data <- cbind(sub_ret, sub_vol)
    var_data <- var_data[complete.cases(var_data),]
    colnames(var_data) <- c("ret", "vol")
    if (nrow(var_data) < 20) next
    fit_var <- tryCatch(VAR(var_data, p=2, type="const"), error=function(e) NULL)
    if (is.null(fit_var)) next
    granger_test <- causality(fit_var, cause = "vol")
    p_val <- granger_test$Granger$p.value
    cond_4 <- p_val < 0.95
    if (!cond_4) next
    
    # EXECUTION: BUY SIGNAL TRIGGERED
    buy_date <- curr_date
    buy_price <- P_t
    sell_price_100d <- as.numeric(coredata(stock_xts[i + 100, "close"]))
    sell_price_60d <- as.numeric(coredata(stock_xts[i + 60, "close"]))
    holding_ret_100d <- (sell_price_100d - buy_price) / buy_price
    holding_ret_60d <- (sell_price_60d - buy_price) / buy_price
    
    # Add the trade to the master data frame
    new_trade <- data.frame(StockID = stock_file,
                            Date = as.Date(buy_date),
                            BuyPrice = buy_price,
                            Return_100d = holding_ret_100d,
                            Return_60d = holding_ret_60d)
    all_trades_df <- rbind(all_trades_df, new_trade)
    
    print(paste("BUY SIGNAL for", stock_file, "@", buy_date, "| 100-Day Return:", round(holding_ret_100d*100, 2), "%"))
  }
}



# ==============================================================================
# Part 3: Portfolio Evaluation Summary
# ==============================================================================
if (nrow(all_trades_df) > 0) {
  
  print("============== OVERALL PORTFOLIO STRATEGY REPORT ==============")
  print(paste("Total Number of Trades across all stocks:", nrow(all_trades_df)))
  
  # --- Summary for 100-day holding ---
  avg_return_100d <- mean(all_trades_df$Return_100d)
  win_rate_100d <- sum(all_trades_df$Return_100d > 0) / nrow(all_trades_df)
  print("--- 100-day Holding Period ---")
  print(paste("Average Return per Trade:", round(avg_return_100d * 100, 2), "%"))
  print(paste("Win Rate:", round(win_rate_100d * 100, 2), "%"))
  
  # --- Summary for 60-day holding ---
  avg_return_60d <- mean(all_trades_df$Return_60d)
  win_rate_60d <- sum(all_trades_df$Return_60d > 0) / nrow(all_trades_df)
  print("--- 60-day Holding Period ---")
  print(paste("Average Return per Trade:", round(avg_return_60d * 100, 2), "%"))
  print(paste("Win Rate:", round(win_rate_60d * 100, 2), "%"))
  
  
  # --- Chart 1: Boxplot of Average Returns per Stock ---
  # This chart shows the distribution of performance across different stocks.
  
  # Calculate average return for each stock that had at least one trade
  avg_returns_per_stock <- aggregate(Return_100d ~ StockID, data = all_trades_df, FUN = mean)
  
  print("--- Generating Summary Plots ---")
  
  # Using ggplot2 for a clearer plot
  p1 <- ggplot(avg_returns_per_stock, aes(x = "", y = Return_100d)) +
    geom_boxplot(fill = "skyblue", alpha = 0.7) +
    geom_jitter(width = 0.1, alpha = 0.5) + # Show individual stock points
    scale_y_continuous(labels = scales::percent) +
    labs(title = "Distribution of Average Trade Returns per Stock",
         subtitle = "Each point represents the average 100-day return for one stock",
         x = "All Stocks with Signals",
         y = "Average Return per Trade") +
    theme_minimal()
  
  print(p1) # Display the plot
  
  
  # --- Chart 2: Cumulative Return of the Combined Portfolio ---
  # This chart simulates the growth of a portfolio taking all signals over time.
  
  # Sort trades chronologically
  portfolio_chronological <- all_trades_df[order(all_trades_df$Date), ]
  
  # Calculate cumulative returns
  portfolio_chronological$Cum_Return_100d <- cumsum(portfolio_chronological$Return_100d)
  portfolio_chronological$Cum_Return_60d <- cumsum(portfolio_chronological$Return_60d)
  portfolio_chronological$Trade_Number <- 1:nrow(portfolio_chronological)
  
  # Determine Y-axis range to fit both lines
  y_range <- range(c(portfolio_chronological$Cum_Return_100d, portfolio_chronological$Cum_Return_60d), na.rm = TRUE)
  
  # Plot using base R plot for consistency with original code
  plot(x = portfolio_chronological$Trade_Number, 
       y = portfolio_chronological$Cum_Return_100d,
       type = 'l', # Line plot
       col = 'blue',
       lwd = 2,
       ylim = y_range,
       main = "Portfolio Cumulative Returns Over Time (by Trade Sequence)",
       xlab = "Trade Sequence Number",
       ylab = "Cumulative Sum of Returns")
  
  # Add the 60-day holding period line
  lines(x = portfolio_chronological$Trade_Number, 
        y = portfolio_chronological$Cum_Return_60d,
        col = 'red',
        lwd = 2)
  
  # Add a legend
  legend("topleft",
         legend = c("100-day Holding", "60-day Holding"),
         col = c("blue", "red"),
         lty = 1,
         lwd = 2,
         bty = "n")
  
} else {
  print("No buy signals were triggered across any stocks during the test period.")
}