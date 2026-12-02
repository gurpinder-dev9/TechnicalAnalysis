# crossover.R - Crossover signals (base R only, no libraries)
# Author: Gurpinder Singh | BDA400 Assignment 5
#
# crossover(arr1, arr2)
# Character vector as long as the inputs: "Up" when arr1 crosses above arr2
# (arr1[i] > arr2[i] and arr1[i-1] <= arr2[i-1]), "Down" when it crosses below
# (arr1[i] < arr2[i] and arr1[i-1] >= arr2[i-1]), otherwise "None". The first
# position is always "None". Missing values never create a signal.

crossover <- function(arr1, arr2) {
  # Check that both arrays have the same length
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length", call. = FALSE)
  }

  n <- length(arr1)
  if (n < 2) return(rep("None", n))

  # Compare every position with the previous one using shifted copies
  before1 <- c(NA, arr1[-n]); before2 <- c(NA, arr2[-n])
  went_up   <- arr1 > arr2 & before1 <= before2
  went_down <- arr1 < arr2 & before1 >= before2

  signal <- ifelse(!is.na(went_up) & went_up, "Up",
            ifelse(!is.na(went_down) & went_down, "Down", "None"))

  return(signal)
}
