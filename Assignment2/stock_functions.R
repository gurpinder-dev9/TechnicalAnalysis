# stock_functions.R
# BDA400 Assignment 2 - Technical Analysis using R (Preliminary Stage)
# Author: Gurpinder Singh
# Imports the stocks listed in portfolio.txt from Yahoo Finance and calculates
# descriptive statistics for each of them.

required_packages <- c("quantmod", "TTR", "ggplot2")

# Install what is missing, then load everything.
prepare_packages <- function() {
  to_install <- required_packages[!required_packages %in% rownames(installed.packages())]
  if (length(to_install) > 0) install.packages(to_install)
  invisible(lapply(required_packages, function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))
}

# ---- Importing ----------------------------------------------------------------

# Read the ticker symbols (one per line). Empty lines and lines starting with # are ignored.
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) stop("Portfolio file not found: ", file, call. = FALSE)
  tickers <- trimws(readLines(file, warn = FALSE))
  tickers <- toupper(tickers[nzchar(tickers) & substr(tickers, 1, 1) != "#"])
  if (length(tickers) == 0) stop("No ticker symbols found in ", file, call. = FALSE)
  unique(tickers)
}

# Download one symbol and return a tidy data frame (Date, Open, High, Low, Close, Volume, Adjusted).
download_one <- function(ticker, start, end) {
  raw <- getSymbols(ticker, src = "yahoo", from = start, to = end, auto.assign = FALSE)
  out <- data.frame(Date = as.Date(zoo::index(raw)), zoo::coredata(raw))
  names(out) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
  out[complete.cases(out), ]
}

# Download every symbol of the portfolio file. Returns a named list of data frames.
# With make_variables = TRUE each data frame is also stored as a variable named
# after its ticker (NVDA, JPM, ...) in the global environment.
import_portfolio <- function(file = "portfolio.txt", start = "2024-01-01",
                             end = Sys.Date(), make_variables = TRUE) {
  tickers <- read_portfolio(file)
  result <- setNames(vector("list", length(tickers)), tickers)
  for (tk in tickers) {
    got <- tryCatch(download_one(tk, start, end), error = function(e) NULL)
    if (is.null(got)) { message("Could not download ", tk, " - skipped."); next }
    result[[tk]] <- got
    if (make_variables) assign(tk, got, envir = globalenv())
  }
  result <- Filter(Negate(is.null), result)
  if (length(result) == 0) stop("No data could be downloaded. Check the internet connection.", call. = FALSE)
  result
}

# ---- Statistics ---------------------------------------------------------------

# Most frequent value after rounding to whole dollars (exact repeats are rare in prices).
mode_of <- function(x) {
  r <- round(x)
  counts <- table(r)
  as.numeric(names(counts)[which.max(counts)])
}

# Daily percentage return of a price vector (first day is NA).
daily_return <- function(price) c(NA, diff(price) / price[-length(price)] * 100)

# Statistics for one stock. Uses the Close price.
describe_stock <- function(df, ema_days = 30) {
  ema <- EMA(df$Close, n = ema_days)
  ret <- daily_return(df$Close)
  data.frame(
    Days       = nrow(df),
    Mean       = mean(df$Close),
    Median     = median(df$Close),
    Mode       = mode_of(df$Close),
    Std_Dev    = sd(df$Close),
    Min        = min(df$Close),
    Max        = max(df$Close),
    Latest_EMA = tail(ema, 1),
    Avg_Return = mean(ret, na.rm = TRUE),
    Volatility = sd(ret, na.rm = TRUE)
  )
}

# Table with one row per stock, plus a long table of Close, EMA and daily return.
describe_portfolio <- function(stocks, ema_days = 30) {
  stats <- do.call(rbind, lapply(names(stocks), function(tk)
    cbind(Ticker = tk, describe_stock(stocks[[tk]], ema_days))))
  series <- do.call(rbind, lapply(names(stocks), function(tk) {
    d <- stocks[[tk]]
    data.frame(Ticker = tk, Date = d$Date, Close = d$Close, Volume = d$Volume,
               EMA = EMA(d$Close, n = ema_days), Return = daily_return(d$Close))
  }))
  list(stats = stats, series = series)
}
