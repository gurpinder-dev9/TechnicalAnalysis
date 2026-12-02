# run_all_tests.R - tests for all Assignment 5 indicator functions
# Author: Gurpinder Singh | BDA400 Assignment 5
#
# HOW TO RUN
#   1. Keep this file and the nine indicator scripts in one folder.
#   2. In RStudio: Session > Set Working Directory > To Source File Location.
#   3. Click Source (or run source("run_all_tests.R")).
# Expected values were calculated independently in Python from the assignment
# pseudocode. Base R helpers (sd, mean) appear only in this test file as
# cross-checks; the indicator scripts themselves use no libraries.

for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi", "stoch_rsi",
            "crossover", "crossunder")) source(paste0(f, ".R"))

passed <- 0; failed <- 0
check <- function(label, ok) {
  ok <- isTRUE(ok)
  if (ok) passed <<- passed + 1 else failed <<- failed + 1
  cat(sprintf("%-64s %s\n", label, if (ok) "PASS" else "FAIL"))
}
same <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-8))
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# My own price series (15 closing prices) and two short series for the crossovers
prices <- c(64, 66, 63, 69, 72, 70, 75, 78, 76, 82, 79, 85, 83, 88, 91)
a <- c(2, 4, 3, 5, 7, 6, 4, 3, 5, 8, 9)
b <- c(3, 3, 4, 4, 5, 5, 6, 5, 5, 6, 7)

cat("\n--- SMA ---\n"); print(sma(prices, 5))
check("sma: period 5 on my series", same(sma(prices, 5), c(66.8, 68.0, 69.8, 72.8, 74.2, 76.2, 78.0, 80.0, 81.0, 83.4, 85.2)))
check("sma: 11 values for 15 points and period 5", length(sma(prices, 5)) == 11)
check("sma: first value = mean of first 5 points", same(sma(prices, 5)[1], mean(prices[1:5])))
check("sma: period 1 returns the data", same(sma(prices, 1), prices))
check("sma: period = length gives the mean", same(sma(prices, 15), mean(prices)))
check("sma: hand calculation c(2, 4, 6, 8), period 2", same(sma(c(2, 4, 6, 8), 2), c(3, 5, 7)))
check("sma: error if data is shorter than the period", fails(sma(c(1, 2), 3)))
check("sma: error for text data", fails(sma("a", 1)))
check("sma: error for period 0", fails(sma(prices, 0)))

cat("\n--- EMA ---\n"); print(ema(prices, 4))
check("ema: period 4 on my series", same(ema(prices, 4), c(64, 64.8, 64.08, 66.048, 68.4288, 69.05728, 71.434368, 74.0606208, 74.83637248, 77.701823488, 78.2210940928, 80.9326564557, 81.7595938734, 84.255756324, 86.9534537944)))
check("ema: first value is the first data point", ema(prices, 4)[1] == prices[1])
check("ema: same length as the data", length(ema(prices, 4)) == length(prices))
check("ema: hand calculation c(10, 20), period 3 gives 10, 15", same(ema(c(10, 20), 3), c(10, 15)))
check("ema: period 1 returns the data", same(ema(prices, 1), prices))
check("ema: empty data gives an empty vector", length(ema(numeric(0), 3)) == 0)
check("ema: error for period 1.5", fails(ema(prices, 1.5)))

cat("\n--- MACD ---\n"); m <- macd(prices, 3, 6, 3); print(m$macd_line)
check("macd: MACD line (3, 6, 3)", same(m$macd_line, c(0, 0.4285714286, -0.1224489796, 0.9839650146, 1.8814035818, 1.504573987, 2.2264814193, 2.8090938709, 2.1872991935, 2.9384726382, 2.1441099202, 2.839821818, 2.2540300932, 2.7942430353, 3.2308557953)))
check("macd: signal line (3, 6, 3)", same(m$signal_line, c(0, 0.2142857143, 0.0459183673, 0.514941691, 1.1981726364, 1.3513733117, 1.7889273655, 2.2990106182, 2.2431549059, 2.5908137721, 2.3674618461, 2.603641832, 2.4288359626, 2.611539499, 2.9211976471)))
check("macd: histogram = MACD line - signal line", same(m$histogram, m$macd_line - m$signal_line))
check("macd: MACD line = short EMA - long EMA", same(m$macd_line, ema(prices, 3) - ema(prices, 6)))
check("macd: three named vectors", identical(names(m), c("macd_line", "signal_line", "histogram")))
check("macd: every vector as long as the data", all(lengths(m) == length(prices)))
check("macd: error for a negative period", fails(macd(prices, -3, 6, 3)))

cat("\n--- Standard deviation ---\n"); print(stdev(prices))
check("stdev: my series", same(stdev(prices), 8.4179701961))
check("stdev: textbook example 2,4,4,4,5,5,7,9 gives 2", same(stdev(c(2, 4, 4, 4, 5, 5, 7, 9)), 2))
check("stdev: equals sd() * sqrt((n-1)/n)", same(stdev(prices), sd(prices) * sqrt(14 / 15)))
check("stdev: constant data gives 0", stdev(rep(3, 6)) == 0)
check("stdev: single value gives 0", stdev(42) == 0)
check("stdev: error for empty data", fails(stdev(numeric(0))))

cat("\n--- Linear regression ---\n")
l1 <- linreg(prices, 7, 0); print(c(l1$slope, l1$intercept))
check("linreg: (7, 0) slope", same(l1$slope, 1.9047619048))
check("linreg: (7, 0) intercept", same(l1$intercept, 74.1785714286))
check("linreg: (7, 0) predicted values", same(l1$predicted_values, c(76.0833333333, 77.9880952381, 79.8928571429, 81.7976190476, 83.7023809524, 85.6071428571, 87.5119047619, 89.4166666667)))
l2 <- linreg(prices, 9, 3)
check("linreg: (9, 3) predicted values", same(l2$predicted_values, c(76.9, 79.3, 81.7, 84.1)))
check("linreg: perfect line y = 3x + 1 gives slope 3 and intercept 1",
      same(unname(unlist(linreg(3 * (1:9) + 1, 9, 1)[c("slope", "intercept")])), c(3, 1)))
check("linreg: error if length is more than the data", fails(linreg(1:5, 6, 0)))
check("linreg: error if offset >= length", fails(linreg(1:5, 3, 3)))
check("linreg: error for text data", fails(linreg(c("a", "b", "c"), 2, 0)))

cat("\n--- RSI ---\n"); r <- rsi(prices, 5); print(r)
check("rsi: period 5, positions 6 to 15", same(r[6:15], c(59.4594594595, 71.4964370546, 76.6877124818, 66.5823318575, 77.6343175645, 64.3359607675, 75.0293279705, 66.6967841828, 75.2769930601, 79.2805899063)))
check("rsi: first 5 values are NA, the rest are not", all(is.na(r[1:5])) && !anyNA(r[6:15]))
check("rsi: always between 0 and 100", all(r[6:15] >= 0 & r[6:15] <= 100))
check("rsi: only rises gives 100", all(rsi(1:12, 5)[6:12] == 100))
check("rsi: only falls gives 0", all(rsi(12:1, 5)[6:12] == 0))
check("rsi: flat prices give 50", all(rsi(rep(8, 12), 5)[6:12] == 50))
check("rsi: too little data gives NA and a warning",
      all(is.na(suppressWarnings(rsi(1:3, 5)))) && inherits(tryCatch(rsi(1:3, 5), warning = function(w) w), "warning"))

cat("\n--- Stochastic RSI ---\n"); s <- stoch_rsi(prices, 5, 3, 3); print(s$k_line)
check("stoch_rsi: %K line from position 6", same(s$k_line[6:13], c(0.4921554247, 0.6119412666, 0.7151624313, 0.5074421612, 0.649495884, 0.4655586222, 0.6495547254, 0.7210484939)))
check("stoch_rsi: %D line from position 6", same(s$d_line[6:11], c(0.6064197075, 0.6115152864, 0.6240334922, 0.5408322224, 0.5882030772, 0.6120539472)))
check("stoch_rsi: lengths are 13 and 11", length(s$k_line) == 13 && length(s$d_line) == 11)
ok_vals <- c(s$k_line, s$d_line); ok_vals <- ok_vals[!is.na(ok_vals)]
check("stoch_rsi: values stay between 0 and 1", all(ok_vals >= 0 & ok_vals <= 1))
check("stoch_rsi: flat prices give only NA", all(is.na(unlist(stoch_rsi(rep(8, 20), 5, 3, 3)))))

cat("\n--- Crossover and crossunder ---\n"); print(crossover(a, b)); print(crossunder(a, b))
check("crossover: my arrays", identical(crossover(a, b), c("None", "Up", "Down", "Up", "None", "None", "Down", "None", "None", "Up", "None")))
check("crossunder: my arrays", identical(crossunder(a, b), c("None", "False", "True", "False", "False", "False", "True", "False", "False", "False", "False")))
check("crossover: first position is always None", crossover(a, b)[1] == "None")
check("crossover: equal arrays never cross", all(crossover(1:6, 1:6) == "None"))
check("crossover: NA values give no signal", all(crossover(c(1, NA, 3), c(2, 2, 2)) == "None"))
check("crossunder: NA values give no signal", all(crossunder(c(1, NA, 3), c(2, 2, 2))[-1] == "False"))
check("crossover: error for different lengths", fails(crossover(1:3, 1:2)))
check("crossunder: error for different lengths", fails(crossunder(1:3, 1:2)))

cat(sprintf("\nTests passed: %d | failed: %d\n", passed, failed))
if (failed == 0) cat("All tests passed.\n") else stop("Some tests failed.")
