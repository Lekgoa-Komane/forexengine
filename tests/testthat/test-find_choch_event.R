# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for find_choch_event()   (Reversal Watch, Step 4)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Rule being tested:
#   swing high -> first bearish event (bear_choch or bear_range_bos)
#   swing low  -> first bullish event (bull_choch or bull_range_bos)
#   on or after the aggressive close bar, before the alarm ends
#   ready_time = the later of the confirmation and the event

hr <- function(h) as.POSIXct("2024-03-04 00:00:00", tz = "UTC") + h * 3600

# One alarm that already has an aggressive close.
# The H1 confirmation comes 12 hours after the swing.
make_alarm <- function(
  type = "high",
  swing_hour = 30,
  ac_hour = 33,
  alive_until = 100000,
  ticker = "eurusd"
) {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    swing_time = hr(swing_hour),
    confirm_time = hr(swing_hour + 12),
    swing_type = type,
    zone_alive_until = hr(alive_until),
    aggressive_close_time = hr(ac_hour)
  )
}

# H1 rows that carry an event. Give the hours, and either choch types,
# bos types, or both (use NA where there is none), plus the broken levels.
make_h1 <- function(
  hours,
  choch = NA_character_,
  bos = NA_character_,
  level = 1.08,
  ticker = "eurusd"
) {
  n <- length(hours)
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    date_time = hr(hours),
    h1_choch_type = rep(choch, length.out = n),
    h1_bos_type = rep(bos, length.out = n),
    h1_choch_level = rep(level, length.out = n)
  )
}

# ---- 1. The basic rule ----------------------------------------------------------

test_that("swing high: the first bearish CHoCH is the event, bullish ones are ignored", {
  alarm <- make_alarm("high", ac_hour = 33)
  h1 <- make_h1(
    hours = c(34, 36),
    choch = c("bull_choch", "bear_choch"),
    level = c(1.13, 1.08)
  )

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(36))
  expect_equal(res$choch_type, "bear_choch")
  expect_equal(res$choch_price, 1.08)
})

test_that("swing low: the first bullish CHoCH is the event, bearish ones are ignored", {
  alarm <- make_alarm("low", ac_hour = 33)
  h1 <- make_h1(
    hours = c(34, 36),
    choch = c("bear_choch", "bull_choch"),
    level = c(1.07, 1.13)
  )

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(36))
  expect_equal(res$choch_type, "bull_choch")
  expect_equal(res$choch_price, 1.13)
})

test_that("the first event wins when there are several", {
  alarm <- make_alarm("high", ac_hour = 33)
  h1 <- make_h1(
    hours = c(35, 38),
    choch = c("bear_choch", "bear_choch"),
    level = c(1.08, 1.06)
  )

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(35))
  expect_equal(res$choch_price, 1.08)
})

# ---- 2. Where counting starts ---------------------------------------------------

test_that("a CHoCH on the same bar as the aggressive close counts", {
  alarm <- make_alarm("high", ac_hour = 33)
  h1 <- make_h1(hours = 33, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(33))
})

test_that("a CHoCH before the aggressive close never counts", {
  alarm <- make_alarm("high", ac_hour = 33)
  h1 <- make_h1(hours = 32, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_true(is.na(res$choch_time))
  expect_true(is.na(res$ready_time))
})

test_that("an alarm without an aggressive close has no event", {
  alarm <- make_alarm("high")
  alarm[, aggressive_close_time := as.POSIXct(NA_character_, tz = "UTC")]
  h1 <- make_h1(hours = 36, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_true(is.na(res$choch_time))
  expect_true(is.na(res$ready_time))
})

# ---- 3. Range breakouts count, a normal BOS does not ----------------------------

test_that("a range breakout in the warning direction counts as the event", {
  alarm <- make_alarm("high", ac_hour = 33)
  h1 <- make_h1(
    hours = c(34, 36),
    bos = c("bull_range_bos", "bear_range_bos"),
    level = c(1.13, 1.09)
  )

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(36))
  expect_equal(res$choch_type, "bear_range_bos")
  expect_equal(res$choch_price, 1.09)
})

test_that("a normal BOS is not an event", {
  alarm <- make_alarm("high", ac_hour = 33)
  h1 <- make_h1(hours = 36, bos = "bear_bos")

  res <- find_choch_event(alarm, h1)

  expect_true(is.na(res$choch_time))
})

# ---- 4. The alarm ends when the zone breaks -------------------------------------

test_that("an event after the alarm ended does not count", {
  alarm <- make_alarm("high", ac_hour = 33, alive_until = 34)
  h1 <- make_h1(hours = 35, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_true(is.na(res$choch_time))
})

test_that("an event on the bar that breaks the zone does not count", {
  alarm <- make_alarm("high", ac_hour = 33, alive_until = 34)
  h1 <- make_h1(hours = 34, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_true(is.na(res$choch_time))
})

test_that("an event before the alarm ended still counts", {
  alarm <- make_alarm("high", ac_hour = 33, alive_until = 34)
  h1 <- make_h1(hours = 33, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(33))
})

# ---- 5. The ready time ----------------------------------------------------------

test_that("case A: the CHoCH comes after the confirmation, so it is the ready time", {
  # swing hour 30 -> confirmed at hour 42
  alarm <- make_alarm("high", swing_hour = 30, ac_hour = 35)
  h1 <- make_h1(hours = 50, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(50))
  expect_equal(res$ready_time, hr(50))
})

test_that("case B: everything before the confirmation, so the confirmation is ready", {
  alarm <- make_alarm("high", swing_hour = 30, ac_hour = 33)
  h1 <- make_h1(hours = 36, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_equal(res$choch_time, hr(36))
  expect_equal(res$ready_time, hr(42))
})

# ---- 6. Several alarms, several tickers -----------------------------------------

test_that("events of another ticker never count", {
  alarm <- make_alarm("high", ticker = "eurusd")
  h1 <- make_h1(hours = 36, choch = "bear_choch", ticker = "usdjpy")

  res <- find_choch_event(alarm, h1)

  expect_true(is.na(res$choch_time))
})

test_that("a swing high alarm and a swing low alarm are handled separately", {
  alarms <- data.table::rbindlist(list(
    make_alarm("high", swing_hour = 30, ac_hour = 33),
    make_alarm("low", swing_hour = 60, ac_hour = 63)
  ))
  h1 <- make_h1(
    hours = c(36, 66),
    choch = c("bear_choch", "bull_choch"),
    level = c(1.08, 1.13)
  )

  res <- find_choch_event(alarms, h1)
  data.table::setorder(res, swing_time)

  expect_equal(res$choch_time, c(hr(36), hr(66)))
  expect_equal(res$choch_type, c("bear_choch", "bull_choch"))
})

# ---- 7. Shape of the result -----------------------------------------------------

test_that("every alarm stays in the result, with or without an event", {
  alarms <- data.table::rbindlist(list(
    make_alarm("high", swing_hour = 30, ac_hour = 33),
    make_alarm("high", swing_hour = 90, ac_hour = 93)
  ))
  h1 <- make_h1(hours = 36, choch = "bear_choch")

  res <- find_choch_event(alarms, h1)
  data.table::setorder(res, swing_time)

  expect_equal(nrow(res), 2L)
  expect_equal(res$choch_time[1], hr(36))
  expect_true(is.na(res$choch_time[2]))
})

test_that("the input table is not changed", {
  alarm <- make_alarm("high")
  h1 <- make_h1(hours = 36, choch = "bear_choch")

  find_choch_event(alarm, h1)

  expect_false("choch_time" %in% names(alarm))
})

test_that("no alarms gives an empty table with the new columns", {
  alarm <- make_alarm("high")[0]
  h1 <- make_h1(hours = 36, choch = "bear_choch")

  res <- find_choch_event(alarm, h1)

  expect_equal(nrow(res), 0L)
  expect_true(all(
    c("choch_time", "choch_price", "choch_type", "ready_time") %in% names(res)
  ))
})

test_that("a missing column stops the function with an error", {
  alarm <- make_alarm("high")
  alarm[, confirm_time := NULL]
  h1 <- make_h1(hours = 36, choch = "bear_choch")

  expect_error(find_choch_event(alarm, h1))
})
