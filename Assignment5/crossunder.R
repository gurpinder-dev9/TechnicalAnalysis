# crossunder.R - Crossunder signals (base R only, no libraries)
# Author: Gurpinder Singh | BDA400 Assignment 5
#
# crossunder(arr1, arr2)
# Character vector as long as the inputs. The first element is "None". Each
# later element is "True" when arr1 crosses under arr2
# (arr1[i] < arr2[i] and arr1[i-1] >= arr2[i-1]) and "False" otherwise.
# Missing values never create a signal.

crossunder <- function(arr1, arr2) {
  # Check that both arrays have the same length
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length", call. = FALSE)
  }

  n <- length(arr1)
  if (n < 2) return(rep("None", n))

  # Compare every position with the previous one using shifted copies
  before1 <- c(NA, arr1[-n]); before2 <- c(NA, arr2[-n])
  crossed <- arr1 < arr2 & before1 >= before2

  signal <- ifelse(!is.na(crossed) & crossed, "True", "False")
  signal[1] <- "None"

  return(signal)
}
