# BDA400 Assignment 5
# Comprehensive Technical Indicator Tests

# Load all custom functions
source("sma.R")
source("ema.R")
source("macd.R")
source("stdev.R")
source("linreg.R")
source("rsi.R")
source("stoch_rsi.R")
source("crossover.R")
source("crossunder.R")

# Test SMA
stopifnot(all.equal(
  sma(c(10, 12, 14, 16, 18), 3),
  c(12, 14, 16)
))
print("SMA: PASSED")

# Test EMA
stopifnot(all.equal(
  ema(c(10, 12, 14, 16, 18), 3),
  c(10, 11, 12.5, 14.25, 16.125)
))
print("EMA: PASSED")

# Test MACD
m <- macd(c(10, 16, 22), 1, 3, 2)

stopifnot(all.equal(m$macd_line, c(0, 3, 4.5)))
stopifnot(all.equal(m$signal_line, c(0, 2, 11/3)))
stopifnot(all.equal(m$histogram, c(0, 1, 5/6)))

print("MACD: PASSED")

# Test Standard Deviation
stopifnot(all.equal(
  stdev(c(10, 12, 14, 16, 18)), sqrt(8)
))
print("Standard Deviation: PASSED")

# Test Linear Regression
lr <- linreg(c(10, 12, 14, 16, 18), 3, 0)

stopifnot(all.equal(lr$slope, 2))
stopifnot(all.equal(lr$intercept, 10))
stopifnot(all.equal(lr$predicted_values,
                    c(12, 14, 16, 18)))

print("Linear Regression: PASSED")

# Test RSI
stopifnot(all.equal(
  rsi(c(10, 12, 11, 13, 12), 2),
  c(NA, NA, 200/3, 600/7, 600/11)
))
print("RSI: PASSED")

# Test Stochastic RSI
sr <- stoch_rsi(c(10, 12, 11, 13, 12), 2, 2, 2)

stopifnot(all.equal(sr$k_line,
                    c(NA, NA, 25/36, 0.5)))

stopifnot(all.equal(sr$d_line,
                    c(NA, NA, 43/72)))

print("Stochastic RSI: PASSED")

# Test Crossover
arr1 <- c(1, 2, 4, 3, 1, 3)
arr2 <- rep(2, 6)

stopifnot(identical(
  crossover(arr1, arr2),
  c("None", "None", "Up", "None", "Down", "Up")
))
print("Crossover: PASSED")

# Test Crossunder
stopifnot(identical(
  crossunder(arr1, arr2),
  c("None", "False", "False", "False", "True", "False")
))
print("Crossunder: PASSED")

# Additional edge-case tests
stopifnot(stdev(c(5, 5, 5)) == 0)
stopifnot(all.equal(rsi(c(5, 5, 5), 2),
                    c(NA, NA, 50)))

stopifnot(inherits(
  try(sma(c(1, 2), 5), silent = TRUE),
  "try-error"
))

stopifnot(inherits(
  try(crossover(c(1, 2), c(1)), silent = TRUE),
  "try-error"
))

print("Edge-case tests: PASSED")

print("ALL TESTS PASSED SUCCESSFULLY")