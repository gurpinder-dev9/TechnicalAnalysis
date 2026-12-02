# stdev.R - Standard Deviation (base R only, no libraries)
# Author: Gurpinder Singh | BDA400 Assignment 5
#
# stdev(data)
# Returns the POPULATION standard deviation (divides by n, not n - 1), so
# stdev(x) = sd(x) * sqrt((n - 1) / n).
# Steps: mean, squared distance of each point from the mean, average of those (the variance), square root.

stdev <- function(data) {
  if (!is.numeric(data)) stop("data must be a numeric vector", call. = FALSE)
  n <- length(data)
  if (n == 0) stop("data must contain at least one value", call. = FALSE)

  variance <- mean((data - mean(data))^2)       # average squared distance from the mean

  return(sqrt(variance))
}
