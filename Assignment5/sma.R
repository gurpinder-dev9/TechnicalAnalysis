# sma.R - Simple Moving Average (base R only, no libraries)
# Author: Gurpinder Singh | BDA400 Assignment 5
#
# sma(data, period)
# Returns length(data) - period + 1 values: the mean of every run of `period`
# consecutive points. The result is not padded, as in the pseudocode.
# Method: stats::filter() (a moving weighted sum with equal weights).

sma <- function(data, period) {
  if (!is.numeric(data)) stop("data must be a numeric vector", call. = FALSE)
  if (length(period) != 1 || !is.numeric(period) || is.na(period) || period < 1 || period %% 1 != 0) {
    stop("period must be a single positive whole number", call. = FALSE)
  }

  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period", call. = FALSE)
  }

  # stats::filter() with equal weights 1/period gives the mean of each window ending
  # at every position; the first period - 1 positions have no full window (NA) and are dropped
  window_means <- as.numeric(stats::filter(data, rep(1 / period, period), sides = 1))
  window_sums <- window_means[period:length(data)] * period

  return(window_sums / period)
}
