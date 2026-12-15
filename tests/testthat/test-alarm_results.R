# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for tag_alarm_results() and find_missed_swings()   (Reversal Watch, Step 5)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# A short lookback (2 bars) keeps the fixtures small. In the real run it is
# 13 weeks (weekly) and 21 days (daily).
#
# Rule being tested:
#   * the result is decided only `lookback` bars after the swing period
#   * "yes": that period became a swing of the same kind AND this alarm is its
#     highest H1 swing high (lowest H1 swing low)
#   * "no": anything else once decided
#   * "not yet known": the deciding bar does not exist yet

LB <- 2L

wk <- function(i) {
  as.POSIXct("2024-03-04 00:00:00", tz = "UTC") + (i - 1) * 7 * 86400
}
dy <- function(i) {
  as.POSIXct("2024-03-04 00:00:00", tz = "UTC") + (i - 1) * 86400
}
hrs <- function(t, h) t + h * 3600

# Weekly (or daily) table. `swings` has: period (1-based), type, price.
# As in the real data, a swing is written on its CONFIRMATION bar
# (`lookback` bars later) and carries the real swing time.
make_period_data <- function(
  tf = "weekly",
  n = 8,
  swings = NULL,
  ticker = "eurusd"
) {
  start <- if (tf == "weekly") wk else dy
  dt <- data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    date_time = start(seq_len(n)),
    sh = NA_real_,
    sl = NA_real_,
    st = as.POSIXct(NA_character_, tz = "UTC")
  )
  if (!is.null(swings)) {
    for (k in seq_len(nrow(swings))) {
      row <- swings$period[k] + LB
      if (row <= n) {
        if (swings$type[k] == "high") {
          dt$sh[row] <- swings$price[k]
        } else {
          dt$sl[row] <- swings$price[k]
        }
        dt$st[row] <- start(swings$period[k])
      }
    }
  }
  data.table::setnames(
    dt,
    c("sh", "sl", "st"),
    paste0(tf, c("_swing_high", "_swing_low", "_swing_time"))
  )
  dt
}

# H1 swings. `swings` has: time, type, price. Rows sit on the confirmation
# bar (12 hours later); the real swing time is in h1_swing_time.
make_h1 <- function(swings, ticker = "eurusd") {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    date_time = swings$time + 12 * 3600,
    h1_swing_time = swings$time,
    h1_swing_high = ifelse(swings$type == "high", swings$price, NA_real_),
    h1_swing_low = ifelse(swings$type == "low", swings$price, NA_real_)
  )
}

make_alarms <- function(times, types, ticker = "eurusd") {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    swing_time = times,
    swing_type = types
  )
}

df <- function(...) data.frame(..., stringsAsFactors = FALSE)

# ---- 1. yes / no ----------------------------------------------------------------

test_that("the highest H1 swing high of a weekly swing week gets yes, the others no", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 3, type = "high", price = 1.2005)
  )
  top <- hrs(wk(3), 10)
  lower <- hrs(wk(3), 30)
  h1 <- make_h1(df(time = c(top, lower), type = "high", price = c(1.20, 1.15)))
  alarms <- make_alarms(c(top, lower), "high")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)
  data.table::setorder(res, swing_time)

  expect_equal(res$weekly_result, c("yes", "no"))
  # decided when the confirmation bar (2 weeks later) arrives
  expect_equal(res$weekly_result_date, c(wk(5), wk(5)))
})

test_that("an alarm in a week that did not become a swing gets no", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 3, type = "high", price = 1.2005)
  )
  t <- hrs(wk(2), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.18))
  alarms <- make_alarms(t, "high")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_equal(res$weekly_result, "no")
  expect_equal(res$weekly_result_date, wk(4))
})

test_that("a swing low alarm is tagged against swing LOW weeks", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 4, type = "low", price = 1.0495)
  )
  bottom <- hrs(wk(4), 10)
  higher <- hrs(wk(4), 20)
  h1 <- make_h1(df(
    time = c(bottom, higher),
    type = "low",
    price = c(1.05, 1.08)
  ))
  alarms <- make_alarms(c(bottom, higher), "low")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)
  data.table::setorder(res, swing_time)

  expect_equal(res$weekly_result, c("yes", "no"))
})

test_that("a swing high alarm in a swing LOW week gets no", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 4, type = "low", price = 1.0495)
  )
  t <- hrs(wk(4), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.12))
  alarms <- make_alarms(t, "high")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_equal(res$weekly_result, "no")
})

# ---- 2. Not yet known -----------------------------------------------------------

test_that("an alarm in one of the last weeks is not yet known", {
  weekly <- make_period_data("weekly", n = 8)
  t <- hrs(wk(7), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.20))
  alarms <- make_alarms(t, "high")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_equal(res$weekly_result, "not yet known")
  expect_true(is.na(res$weekly_result_date))
})

# ---- 3. Outside every period ----------------------------------------------------

test_that("an alarm outside every weekly bar gets NA", {
  weekly <- make_period_data("weekly")
  # Saturday noon of week 3, after the Friday 23:59 end of the weekly bar
  t <- hrs(wk(3), 5 * 24 + 12)
  h1 <- make_h1(df(time = t, type = "high", price = 1.20))
  alarms <- make_alarms(t, "high")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_true(is.na(res$weekly_result))
  expect_true(is.na(res$weekly_result_date))
})

# ---- 4. Daily works the same way, with its own column names ---------------------

test_that("daily results use daily column names and daily periods", {
  daily <- make_period_data(
    "daily",
    swings = df(period = 3, type = "high", price = 1.2005)
  )
  t <- hrs(dy(3), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.20))
  alarms <- make_alarms(t, "high")

  res <- tag_alarm_results(alarms, h1, daily, "daily", LB)

  expect_true(all(c("daily_result", "daily_result_date") %in% names(res)))
  expect_false("weekly_result" %in% names(res))
  expect_equal(res$daily_result, "yes")
  expect_equal(res$daily_result_date, dy(5))
})

# ---- 5. Tickers stay apart ------------------------------------------------------

test_that("a swing week of another ticker does not count", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 3, type = "high", price = 1.2005),
    ticker = "usdjpy"
  )
  weekly <- data.table::rbindlist(list(
    weekly,
    make_period_data("weekly", ticker = "eurusd")
  ))
  t <- hrs(wk(3), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.20))
  alarms <- make_alarms(t, "high", ticker = "eurusd")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_equal(res$weekly_result, "no")
})

# ---- 6. Shape of the result -----------------------------------------------------

test_that("every alarm stays in the result and the input is not changed", {
  weekly <- make_period_data("weekly")
  t <- c(hrs(wk(2), 10), hrs(wk(7), 10))
  h1 <- make_h1(df(time = t, type = "high", price = c(1.1, 1.2)))
  alarms <- make_alarms(t, "high")

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_equal(nrow(res), 2L)
  expect_false("weekly_result" %in% names(alarms))
})

test_that("no alarms gives an empty table with the result columns", {
  weekly <- make_period_data("weekly")
  t <- hrs(wk(2), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.1))
  alarms <- make_alarms(t, "high")[0]

  res <- tag_alarm_results(alarms, h1, weekly, "weekly", LB)

  expect_equal(nrow(res), 0L)
  expect_true(all(c("weekly_result", "weekly_result_date") %in% names(res)))
})

test_that("a missing column stops tag_alarm_results with an error", {
  weekly <- make_period_data("weekly")
  weekly[, weekly_swing_time := NULL]
  t <- hrs(wk(2), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.1))

  expect_error(tag_alarm_results(
    make_alarms(t, "high"),
    h1,
    weekly,
    "weekly",
    LB
  ))
})

# ---- 7. Missed swings -----------------------------------------------------------

test_that("a swing whose H1 extreme is an alarm is not missed", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 3, type = "high", price = 1.2005)
  )
  top <- hrs(wk(3), 10)
  h1 <- make_h1(df(time = top, type = "high", price = 1.20))
  alarms <- make_alarms(top, "high")

  res <- find_missed_swings(alarms, h1, weekly, "weekly", LB)

  expect_equal(nrow(res), 0L)
})

test_that("a swing whose H1 extreme is not an alarm is listed as missed", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 3, type = "high", price = 1.2005)
  )
  top <- hrs(wk(3), 10)
  lower <- hrs(wk(3), 30)
  h1 <- make_h1(df(time = c(top, lower), type = "high", price = c(1.20, 1.15)))
  # only the lower swing was an alarm
  alarms <- make_alarms(lower, "high")

  res <- find_missed_swings(alarms, h1, weekly, "weekly", LB)

  expect_equal(nrow(res), 1L)
  expect_equal(res$timeframe, "weekly")
  expect_equal(res$swing_time, wk(3))
  expect_equal(res$swing_type, "high")
  expect_equal(res$swing_price, 1.2005)
  expect_equal(res$h1_swing_time, top)
  expect_equal(res$h1_swing_price, 1.20)
  expect_equal(res$confirm_time, wk(5))
})

test_that("a missed swing low works as the mirror", {
  weekly <- make_period_data(
    "weekly",
    swings = df(period = 4, type = "low", price = 1.0495)
  )
  bottom <- hrs(wk(4), 10)
  h1 <- make_h1(df(time = bottom, type = "low", price = 1.05))
  alarms <- make_alarms(hrs(wk(1), 5), "low")

  res <- find_missed_swings(alarms, h1, weekly, "weekly", LB)

  expect_equal(nrow(res), 1L)
  expect_equal(res$swing_type, "low")
  expect_equal(res$h1_swing_time, bottom)
})

test_that("no confirmed swings gives an empty missed table with the columns", {
  weekly <- make_period_data("weekly")
  t <- hrs(wk(2), 10)
  h1 <- make_h1(df(time = t, type = "high", price = 1.1))

  res <- find_missed_swings(make_alarms(t, "high"), h1, weekly, "weekly", LB)

  expect_equal(nrow(res), 0L)
  expect_true(all(
    c(
      "ticker",
      "asset_class",
      "timeframe",
      "swing_time",
      "swing_type",
      "swing_price",
      "h1_swing_time",
      "h1_swing_price",
      "confirm_time"
    ) %in%
      names(res)
  ))
})
