# ==============================================================================
# Part 3: Evaluation Summary
# ==============================================================================

if (length(buy_signals) > 0) {
  ###holding for 100days
  result_df <- data.frame(Date = buy_signals, Return_100d = returns_100d)
  avg_return <- mean(result_df$Return_100d)
  win_rate <- sum(result_df$Return_100d > 0) / nrow(result_df)
  ###holding for 60days
  result_df2 <- data.frame(Date = buy_signals, Return_60d = returns_60d)
  avg_return2 <- mean(result_df2$Return_60d)
  win_rate2 <- sum(result_df2$Return_60d > 0) / nrow(result_df2)
  
  print("============== STRATEGY REPORT 100d==============")
  print(result_df)
  print(paste("Total Trades:", nrow(result_df)))
  print(paste("Average Return per Trade:", round(avg_return * 100, 2), "%"))
  print(paste("Win Rate:", round(win_rate * 100, 2), "%"))
  
  print("============== STRATEGY REPORT 60d==============")
  print(result_df2)
  print(paste("Total Trades:", nrow(result_df2)))
  print(paste("Average Return per Trade:", round(avg_return2 * 100, 2), "%"))
  print(paste("Win Rate:", round(win_rate2 * 100, 2), "%"))
  
  # Plot Cumulative Return of the Strategy (Simple Sum for illustration)
  # ==============================================================================
  
  # Ensure data exists
  if (exists("result_df") && nrow(result_df) > 0 && 
      exists("result_df2") && nrow(result_df2) > 0) {
    
    # sum the cumulative return
    cum_ret_100d <- cumsum(result_df$Return_100d)
    cum_ret_60d  <- cumsum(result_df2$Return_60d)
    
    # identify the range of y-axis
    y_range <- range(c(cum_ret_100d, cum_ret_60d), na.rm = TRUE)
    
    # The 100-Day Holding Strategy Line
    plot(cum_ret_100d,
         type = 'b',
         col = 'blue',
         ylim = y_range,
         lwd = 2,
         xlab = "Trade Sequence Number",
         ylab = "Cumulative Sum of Returns",
         main = "Cumulative Returns: 100-day vs 60-day Holding")
    
    # Add the 60-day holding period line
    lines(cum_ret_60d,
          type = 'b',
          col = 'red',
          pch = 22,
          lwd = 2)
    
    # 5.Add a legend
    legend("topleft",
           legend = c("100-day Holding", "60-day Holding"),
           col = c("blue", "red"),
           lty = 1, # line type
           pch = c(21, 22), # point character
           bty = "n") # no box around legend
    
  } else {
    print("One or both result dataframes are empty. Cannot plot comparison.")
  }
} else {
  print("No buy signals triggered during the test period.")
  
}

print(paste("Total Days:", count_total))
print(paste("Passed Market Filter:", count_mkt))
print(paste("Passed Step 1 (Trend):", count_step1))
print(paste("Passed Step 2 (Cup):", count_step2))
print(paste("Passed Step 3 (Breakout):", count_step3))
print(paste("Passed Step 4 (Volume):", count_step4))