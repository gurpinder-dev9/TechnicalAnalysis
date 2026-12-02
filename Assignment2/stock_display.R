# stock_display.R
# BDA400 Assignment 2 - showing the imported data, the statistics and charts.
# Author: Gurpinder Singh. Load stock_functions.R first.

# One-block summary of the latest trading day.
latest_day <- function(df, ticker) {
  n <- nrow(df); now <- df[n, ]; prev <- df[n - 1, ]
  move <- now$Close - prev$Close
  cat("\n---", ticker, "on", format(now$Date, "%Y-%m-%d"), "---\n")
  cat("Open", format(now$Open, nsmall = 2), "| High", format(now$High, nsmall = 2),
      "| Low", format(now$Low, nsmall = 2), "| Close", format(now$Close, nsmall = 2), "\n")
  cat("Change vs previous day:", sprintf("%+.2f (%+.2f%%)", move, 100 * move / prev$Close), "\n")
  cat("Volume:", format(now$Volume, big.mark = ","), "\n")
}

# Head, tail and summary of one stock.
preview_stock <- function(df, ticker, n = 5) {
  cat("\nFirst rows of", ticker, "\n"); print(head(df, n), row.names = FALSE)
  cat("\nLast rows of", ticker, "\n");  print(tail(df, n), row.names = FALSE)
  cat("\nSummary of", ticker, "\n");    print(summary(df[, -1]))
}

# Do both for every stock in the list.
show_portfolio <- function(stocks, n = 5) {
  for (tk in names(stocks)) { latest_day(stocks[[tk]], tk); preview_stock(stocks[[tk]], tk, n) }
  invisible(stocks)
}

# Close price and exponential moving average for each stock.
plot_price_ema <- function(series, ema_days = 30) {
  label <- paste0(ema_days, "-day EMA")
  ggplot(series, aes(Date)) +
    geom_line(aes(y = Close, colour = "Close"), linewidth = 0.4) +
    geom_line(aes(y = EMA, colour = label), linewidth = 1, na.rm = TRUE) +
    facet_wrap(~ Ticker, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = setNames(c("#334155", "#e11d48"), c("Close", label))) +
    labs(title = "Close price with exponential moving average", x = NULL, y = "USD", colour = NULL) +
    theme_bw() + theme(legend.position = "bottom")
}

# Trading volume in millions of shares.
plot_volume <- function(series) {
  ggplot(series, aes(Date, Volume / 1e6)) +
    geom_col(fill = "#0ea5e9", width = 1) +
    facet_wrap(~ Ticker, scales = "free_y", ncol = 2) +
    labs(title = "Daily trading volume", x = NULL, y = "Million shares") +
    theme_bw()
}

# Spread of the daily returns.
plot_returns <- function(series) {
  ggplot(series[!is.na(series$Return), ], aes(Ticker, Return, fill = Ticker)) +
    geom_boxplot(show.legend = FALSE, outlier.size = 0.8) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(title = "Daily returns (%)", x = NULL, y = "Return (%)") +
    theme_bw()
}

# Correlation of the daily returns between the stocks.
plot_correlation <- function(series) {
  wide <- reshape(series[, c("Ticker", "Date", "Return")], idvar = "Date",
                  timevar = "Ticker", direction = "wide")
  names(wide) <- sub("^Return\\.", "", names(wide))
  cors <- cor(wide[, -1], use = "pairwise.complete.obs")
  long <- data.frame(A = rep(rownames(cors), ncol(cors)),
                     B = rep(colnames(cors), each = nrow(cors)),
                     r = as.vector(cors))
  ggplot(long, aes(A, B, fill = r)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f", r))) +
    scale_fill_gradient2(low = "#2563eb", mid = "white", high = "#dc2626", limits = c(-1, 1)) +
    labs(title = "Correlation of daily returns", x = NULL, y = NULL, fill = "r") +
    theme_minimal()
}
