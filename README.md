# Empirical-Analysis-for-Market-and-Stock-Timing-in-China-s-A-Share-Market-V0.1
My first venture into the field of quantitative research, started as my final project for the TSA course, using purely TSA methods. 
This project investigates the effectiveness of technical analysis in the Chinese A-share market
by quantifying the technical components of William O'Neil’s CAN SLIM principle. Focusing
specifically on the "Cup-with-a-Handle" pattern, the study constructs a two-stage quantitative
timing strategy using time-series analysis. First, a Market Filter is developed using the HP filter and
GARCH(1,1) models to identify Operable Market Conditions (OMP) by detecting trends and
volatility regimes. Second, a pattern recognition algorithm is implemented using rolling window
statistics, ARIMA models, and Granger Causality tests to identify valid breakouts characterized by
price-volume convergence and momentum. Empirical backtesting on the ChiNext50 Index
components from 2015 to 2025 demonstrates that the strategy yields significant excess returns,
achieving a cumulative return exceeding 4000% and a winning rate of over 60% for a 100-day
holding period. However, the analysis also reveals inherent risks, including false breakouts and
substantial drawdowns during regime shifts (e.g., 2015-2016). These findings suggest that while
O'Neil’s classic patterns remain effective in the volatile A-share market, they are best utilized as
part of a comprehensive system rather than a standalone mechanical rule.
