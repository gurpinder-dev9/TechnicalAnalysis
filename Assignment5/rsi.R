# rsi.R - Relative Strength Index (base R only, no libraries)
# Author: Gurpinder Singh | BDA400 Assignment 5
#
# rsi(data, period)
# Returns a vector as long as `data`; the first `period` values are NA.
# Wilder smoothing starts at position period + 1:
#   average = (previous average * (period - 1) + latest move) / period
# RSI = 100 - 100 / (1 + average gain / average loss).
# No losses -> 100; no gains and no losses -> 50. With fewer than period + 1
# points the result is all NA, with a warning.

rsi <- function(data, period) {
  if (!is.numeric(data)) stop("data must be a numeric vector", call. = FALSE)
  if (length(period) != 1 || !is.numeric(period) || is.na(period) || period < 1 || period %% 1 != 0) {
    stop("period must be a single positive whole number", call. = FALSE)
  }

  n <- length(data)
  if (n < period + 1) {
    warning("Need at least period + 1 data points; returning NA", call. = FALSE)
    return(rep(NA_real_, n))
  }

  change <- diff(data)                             # n - 1 price changes
  up   <- pmax(change, 0)
  down <- pmax(-change, 0)

  # Wilder smoothing: start with the plain average of the first `period` moves, then
  # average = (previous average * (period - 1) + latest move) / period
  # The first update uses move number `period` again, as in the pseudocode loop.
  wilder <- function(moves) {
    steps <- Reduce(function(avg, m) (avg * (period - 1) + m) / period,
                    moves[period:length(moves)], accumulate = TRUE,
                    mean(moves[1:period]))
    steps[-1]                                      # drop the starting average itself
  }
  gain_avg <- wilder(up)                           # first value belongs to position period + 1
  loss_avg <- wilder(down)

  strength <- ifelse(gain_avg == 0 & loss_avg == 0, 50,
              ifelse(loss_avg == 0, 100, 100 - 100 / (1 + gain_avg / loss_avg)))
  out <- c(rep(NA_real_, period), strength)

  return(out)
}
