# Assignment 6 - Stock Portfolio Dashboard (R Shiny)

Author: Gurpinder Singh - BDA400 Data Science Tools and Techniques

## How to run
1. Open `app.R` in RStudio.
2. Click **Run App** (or run `shiny::runApp("Assignment6")`). Missing packages (shiny, ggplot2, quantmod) are installed on the first run.
3. Choose **Yahoo Finance** (internet needed) or **Demo data (offline)** as the data source.

## Features
- **Step 1 - data:** prices from Yahoo Finance through quantmod; the watchlist is read from `portfolio.txt` (NVDA, JPM, KO, NFLX, DIS) and any other symbol can be typed in; offline demo data as a fallback.
- **Step 2 - visualization:** "Select Date Range" and "Select Time Frame" (Daily / Weekly / Monthly) widgets; candlestick, Heikin-Ashi and line charts.
- **Step 3 - indicators:** Moving Averages (SMA/EMA), Bollinger Bands, RSI and MACD, calculated with my Assignment 5 base-R functions.
- **Step 4 - trading rules:** three rules (price vs long MA with a confirmation band, Bollinger bounce, MACD histogram turns) give a Buy / Sell / Hold signal for every bar, marked on the chart with triangles. The **Trades** tab runs a simple long-only backtest (trade list, win rate, compounded return versus buy and hold) and exports it to CSV.
- **Compare tab:** every watchlist stock rebased to 100 over the chosen date range, with its current signal.

## Files
- `app.R` - the dashboard
- `portfolio.txt` - watchlist symbols, one per line
