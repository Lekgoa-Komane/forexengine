# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for find_aggressive_close()   (Reversal Watch, Step 3)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Rule being tested:
#   swing high -> first H1 close BELOW the zone bottom
#   swing low  -> first H1 close ABOVE the zone top
#   counted from the swing bar until the alarm ends (zone_alive_until)

hr <- function(h) as.POSIXct("2024-03-04 00:00:00", tz = "UTC") + h * 3600

# One alarm row, built by hand (zone 1.10 - 1.12 by default)
make_alarm <- function(
  type = "high",
  swing_hour = 30,
  bot = 1.10,
  top = 1.12,
  alive_until = 100000,
  ticker = "eurusd"
) {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    swing_time = hr(swing_hour),
    confirm_time = hr(swing_hour + 12),
    swing_type = type,
    swing_price = (bot + top) / 2,
    zone_bot = bot,
    zone_top = top,
    zone_alive_until = hr(alive_until)
  )
}

# H1 closes: hours and closes given as two vectors
make_closes <- function(hours, closes, ticker = "eurusd") {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    date_time = hr(hours),
    close = closes
  )
}

# ---- 1. The basic rule ----------------------------------------------------------

test_that("swing high: the first close below the zone bottom is the aggressive close", {
  alarm <- make_alarm("high")
  bars <- make_closes(31:34, c(1.115, 1.105, 1.095, 1.090))

  res <- find_aggressive_close(alarm, bars)

  expect_equal(res$aggressive_close_time, hr(33))
  expect_equal(res$aggressive_close_price, 1.095)
})

test_that("swing low: the first close above the zone top is the aggressive close", {
  alarm <- make_alarm("low")
  bars <- make_closes(31:34, c(1.105, 1.115, 1.125, 1.130))

  res <- find_aggressive_close(alarm, bars)

  expect_equal(res$aggressive_close_time, hr(33))
  expect_equal(res$aggressive_close_price, 1.125)
})

test_that("a close exactly on the zone edge does not count", {
  alarm <- make_alarm("high")
  bars <- make_closes(31:33, c(1.105, 1.10, 1.099))

  res <- find_aggressive_close(alarm, bars)

  # 1.10 is exactly the bottom, so the first real break is hour 33
  expect_equal(res$aggressive_close_time, hr(33))
})

# ---- 2. Where counting starts ---------------------------------------------------

test_that("the close of the swing bar itself counts", {
  alarm <- make_alarm("high", swing_hour = 30)
  bars <- make_closes(30:32, c(1.090, 1.105, 1.105))

  res <- find_aggressive_close(alarm, bars)

  expect_equal(res$aggressive_close_time, hr(30))
})

test_that("closes before the swing bar never count", {
  alarm <- make_alarm("high", swing_hour = 30)
  bars <- make_closes(c(29, 31, 32), c(1.050, 1.105, 1.110))

  res <- find_aggressive_close(alarm, bars)

  expect_true(is.na(res$aggressive_close_time))
  expect_true(is.na(res$aggressive_close_price))
})

# ---- 3. No aggressive close -----------------------------------------------------

test_that("no close beyond the zone gives NA", {
  alarm <- make_alarm("high")
  bars <- make_closes(31:34, c(1.105, 1.110, 1.115, 1.108))

  res <- find_aggressive_close(alarm, bars)

  expect_true(is.na(res$aggressive_close_time))
  expect_true(is.na(res$aggressive_close_price))
})

# ---- 4. The alarm ends when the zone breaks -------------------------------------

test_that("a close beyond the zone after the alarm ended does not count", {
  # zone breaks at hour 32 (close above the top), alarm ends there
  alarm <- make_alarm("high", alive_until = 32)
  bars <- make_closes(c(31, 32, 34), c(1.105, 1.125, 1.090))

  res <- find_aggressive_close(alarm, bars)

  expect_true(is.na(res$aggressive_close_time))
})

test_that("a close beyond the zone before the alarm ended still counts", {
  alarm <- make_alarm("high", alive_until = 32)
  bars <- make_closes(c(31, 32, 34), c(1.095, 1.125, 1.090))

  res <- find_aggressive_close(alarm, bars)

  expect_equal(res$aggressive_close_time, hr(31))
})

test_that("the bar that breaks the zone does not count", {
  alarm <- make_alarm("high", alive_until = 32)
  bars <- make_closes(c(31, 32), c(1.105, 1.090))

  res <- find_aggressive_close(alarm, bars)

  expect_true(is.na(res$aggressive_close_time))
})

# ---- 5. Several alarms, several tickers -----------------------------------------

test_that("closes of another ticker never count", {
  alarm <- make_alarm("high", ticker = "eurusd")
  bars <- make_closes(31:33, c(1.090, 1.090, 1.090), ticker = "usdjpy")

  res <- find_aggressive_close(alarm, bars)

  expect_true(is.na(res$aggressive_close_time))
})

test_that("a swing high alarm and a swing low alarm are handled separately", {
  alarms <- data.table::rbindlist(list(
    make_alarm("high", swing_hour = 30),
    make_alarm("low", swing_hour = 50)
  ))
  bars <- make_closes(
    c(31, 32, 51, 52),
    c(1.105, 1.095, 1.115, 1.125)
  )

  res <- find_aggressive_close(alarms, bars)
  data.table::setorder(res, swing_time)

  expect_equal(res$aggressive_close_time, c(hr(32), hr(52)))
  expect_equal(res$aggressive_close_price, c(1.095, 1.125))
})

# ---- 6. Shape of the result -----------------------------------------------------

test_that("every alarm stays in the result, with or without an aggressive close", {
  alarms <- data.table::rbindlist(list(
    make_alarm("high", swing_hour = 30),
    make_alarm("high", swing_hour = 60)
  ))
  bars <- make_closes(c(31, 61), c(1.090, 1.110))

  res <- find_aggressive_close(alarms, bars)
  data.table::setorder(res, swing_time)

  expect_equal(nrow(res), 2L)
  expect_equal(res$aggressive_close_time[1], hr(31))
  expect_true(is.na(res$aggressive_close_time[2]))
})

test_that("the input table is not changed", {
  alarm <- make_alarm("high")
  bars <- make_closes(31:32, c(1.090, 1.090))

  find_aggressive_close(alarm, bars)

  expect_false("aggressive_close_time" %in% names(alarm))
})

test_that("no alarms gives an empty table with the new columns", {
  alarm <- make_alarm("high")[0]
  bars <- make_closes(31:32, c(1.090, 1.090))

  res <- find_aggressive_close(alarm, bars)

  expect_equal(nrow(res), 0L)
  expect_true(all(
    c("aggressive_close_time", "aggressive_close_price") %in% names(res)
  ))
})

test_that("a missing column stops the function with an error", {
  alarm <- make_alarm("high")
  alarm[, zone_alive_until := NULL]
  bars <- make_closes(31:32, c(1.090, 1.090))

  expect_error(find_aggressive_close(alarm, bars))
})
