# Tests for the trailing roll_med() and for flag_anomalies()

test_that("roll_med is trailing: median of the bar and the bars before it", {
  x <- c(1, 5, 2, 8, 3, 9, 4, 7)
  out <- roll_med(x, 3)

  expect_true(all(is.na(out[1:2])))
  expect_equal(out[3], median(x[1:3]))
  expect_equal(out[8], median(x[6:8]))
})

test_that("roll_med reacts to a jump LATE (trailing), not early (centred)", {
  # The centred runmed() turned to 10 at position 7. A trailing median must
  # wait until position 9.
  x <- c(rep(0, 6), rep(10, 6))
  out <- roll_med(x, 5)

  expect_equal(which(out == 10)[1], 9L)
})

test_that("changing future values never changes earlier results", {
  set.seed(1)
  x <- rnorm(50)
  y <- x
  y[31:50] <- y[31:50] + 100

  expect_equal(roll_med(x, 7)[1:30], roll_med(y, 7)[1:30])
})

test_that("roll_med gives all NA when the data is too short or window too small", {
  expect_true(all(is.na(roll_med(c(1, 2), 5))))
  expect_true(all(is.na(roll_med(c(1, 2, 3, 4, 5), 1))))
})

test_that("flag_anomalies runs and returns one TRUE/FALSE per bar", {
  set.seed(2)
  n <- 120
  close <- 100 * exp(cumsum(rnorm(n, 0, 0.002)))
  open <- c(close[1], close[-n])
  high <- pmax(open, close) * (1 + runif(n, 0, 0.001))
  low <- pmin(open, close) * (1 - runif(n, 0, 0.001))
  dt <- data.table::data.table(
    ticker = "eurusd",
    open = open,
    high = high,
    low = low,
    close = close,
    volatility = log(high / low) * 100,
    flat_bar = FALSE
  )

  flags <- flag_anomalies(dt, time_frame = "daily", lookback = 21L)

  expect_type(flags, "logical")
  expect_length(flags, n)
  expect_false(any(is.na(flags)))
})
