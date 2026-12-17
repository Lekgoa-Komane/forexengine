# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for compute_reversal_alarms()   (all steps together, plus no lookahead)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# One small story, built by hand:
#   * a bearish daily zone 1.10 - 1.12, never broken
#   * an H1 swing high of 1.11 at hour 30, confirmed at hour 42
#   * an aggressive close at hour 35 (close 1.095, below the zone)
#   * a bearish CHoCH at hour 50
#   * that H1 swing is also the daily swing high of day 2

LB <- 2L

hr <- function(h) as.POSIXct("2024-03-04 00:00:00", tz = "UTC") + h * 3600
wk <- function(i) hr((i - 1) * 7 * 24)
dy <- function(i) hr((i - 1) * 24)

df <- function(...) data.frame(..., stringsAsFactors = FALSE)

make_period_data <- function(tf, n = 8, swings = NULL) {
  start <- if (tf == "weekly") wk else dy
  dt <- data.table::data.table(
    ticker = "eurusd",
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

make_registry <- function(zone_type = NULL) {
  reg <- data.table::data.table(
    ticker = character(),
    asset_class = character(),
    type = character(),
    type_zone_bot_value = numeric(),
    type_zone_top_value = numeric(),
    formed_at = as.POSIXct(character(), tz = "UTC"),
    invalidated_at = as.POSIXct(character(), tz = "UTC")
  )
  if (!is.null(zone_type)) {
    reg <- data.table::rbindlist(list(
      reg,
      data.table::data.table(
        ticker = "eurusd",
        asset_class = "forex",
        type = zone_type,
        type_zone_bot_value = 1.10,
        type_zone_top_value = 1.12,
        formed_at = hr(0),
        invalidated_at = as.POSIXct(NA_character_, tz = "UTC")
      )
    ))
  }
  reg
}

make_h1_data <- function(extra = NULL) {
  base <- data.table::data.table(
    ticker = "eurusd",
    asset_class = "forex",
    date_time = hr(c(0, 30, 35, 42, 50)),
    close = c(1.105, 1.110, 1.095, 1.090, 1.085),
    h1_swing_high = c(NA, NA, NA, 1.11, NA),
    h1_swing_low = NA_real_,
    h1_swing_time = as.POSIXct(
      c(NA, NA, NA, as.numeric(hr(30)), NA),
      origin = "1970-01-01",
      tz = "UTC"
    ),
    h1_choch_type = c(NA, NA, NA, NA, "bear_choch"),
    h1_bos_type = NA_character_,
    h1_choch_level = c(NA, NA, NA, NA, 1.09)
  )
  if (is.null(extra)) base else data.table::rbindlist(list(base, extra))
}

# Rows AFTER the ready time (hour 50): wild prices, another CHoCH, a far swing
make_later <- function() {
  data.table::data.table(
    ticker = "eurusd",
    asset_class = "forex",
    date_time = hr(c(60, 70, 80)),
    close = c(1.30, 0.90, 1.50),
    h1_swing_high = c(1.31, NA, NA),
    h1_swing_low = NA_real_,
    h1_swing_time = as.POSIXct(
      c(as.numeric(hr(48)), NA, NA),
      origin = "1970-01-01",
      tz = "UTC"
    ),
    h1_choch_type = c("bear_choch", NA, NA),
    h1_bos_type = NA_character_,
    h1_choch_level = c(1.2, NA, NA)
  )
}

make_story <- function(
  daily_swings = df(period = 2, type = "high", price = 1.1105)
) {
  list(
    weekly_smc = list(
      weekly_data = make_period_data("weekly"),
      weekly_registry = make_registry()
    ),
    daily_smc = list(
      daily_data = make_period_data("daily", swings = daily_swings),
      daily_registry = make_registry("bear_ob")
    ),
    h1_smc = list(h1_data = make_h1_data())
  )
}

run_story <- function(story) {
  compute_reversal_alarms(
    story$weekly_smc,
    story$daily_smc,
    story$h1_smc,
    weekly_lookback = LB,
    daily_lookback = LB
  )
}

# The columns that describe what happened, without any later knowledge
DECISION_COLS <- c(
  "swing_time",
  "confirm_time",
  "swing_type",
  "aggressive_close_time",
  "aggressive_close_price",
  "choch_time",
  "choch_price",
  "choch_type",
  "ready_time"
)

decision <- function(a) as.data.frame(a[, ..DECISION_COLS])

# ---- 1. The whole story ---------------------------------------------------------

test_that("the story gives one alarm with every step filled in", {
  res <- run_story(make_story())
  a <- res$alarms

  expect_equal(nrow(a), 1L)
  expect_equal(a$swing_time, hr(30))
  expect_equal(a$confirm_time, hr(42))
  expect_equal(a$swing_type, "high")
  expect_equal(a$swing_price, 1.11)
  expect_equal(a$zone_timeframes, "daily")
  expect_equal(a$confluence, "daily(bear_ob)")
  expect_equal(a$aggressive_close_time, hr(35))
  expect_equal(a$aggressive_close_price, 1.095)
  expect_equal(a$choch_time, hr(50))
  expect_equal(a$choch_type, "bear_choch")
  expect_equal(a$choch_price, 1.09)
  expect_equal(a$ready_time, hr(50))
})

test_that("the result tags are filled in for weekly and daily", {
  a <- run_story(make_story())$alarms

  # the daily swing high of day 2 is this H1 swing; decided 2 days later
  expect_equal(a$daily_result, "yes")
  expect_equal(a$daily_result_date, dy(4))
  # no weekly swing; decided 2 weeks later
  expect_equal(a$weekly_result, "no")
  expect_equal(a$weekly_result_date, wk(3))
})

test_that("the result is a list with alarms and missed", {
  res <- run_story(make_story())

  expect_named(res, c("alarms", "missed"))
  expect_equal(nrow(res$missed), 0L)
})

# ---- 2. Missed swings -----------------------------------------------------------

test_that("a daily swing with no H1 alarm shows in the missed list", {
  swings <- df(
    period = c(2, 4),
    type = c("high", "high"),
    price = c(1.1105, 1.2)
  )
  res <- run_story(make_story(swings))

  expect_equal(nrow(res$alarms), 1L)
  expect_equal(nrow(res$missed), 1L)
  expect_equal(res$missed$timeframe, "daily")
  expect_equal(res$missed$swing_time, dy(4))
})

# ---- 3. No lookahead ------------------------------------------------------------

test_that("changing every price after the ready time does not change the alarm", {
  base <- run_story(make_story())$alarms

  story <- make_story()
  story$h1_smc$h1_data <- make_h1_data(make_later())
  changed <- run_story(story)$alarms

  expect_equal(decision(changed[swing_time == hr(30)]), decision(base))
})

test_that("cutting all data after the ready time gives the same alarm", {
  story <- make_story()
  story$h1_smc$h1_data <- make_h1_data(make_later())
  full <- run_story(story)$alarms

  story$h1_smc$h1_data <- story$h1_smc$h1_data[date_time <= hr(50)]
  cut <- run_story(story)$alarms

  expect_equal(decision(cut), decision(full[swing_time == hr(30)]))
})

test_that("a zone break after the CHoCH does not change when the alarm was ready", {
  base <- run_story(make_story())$alarms

  story <- make_story()
  # the zone breaks at hour 60, after the CHoCH at hour 50
  story$daily_smc$daily_registry[, invalidated_at := hr(60)]
  changed <- run_story(story)$alarms

  expect_equal(decision(changed), decision(base))
})

test_that("a zone break before the CHoCH stops the alarm from getting ready", {
  story <- make_story()
  # the zone breaks at hour 40, before the CHoCH at hour 50
  story$daily_smc$daily_registry[, invalidated_at := hr(40)]
  a <- run_story(story)$alarms

  expect_equal(a$aggressive_close_time, hr(35))
  expect_true(is.na(a$choch_time))
  expect_true(is.na(a$ready_time))
})

# ---- 4. Small helpers -----------------------------------------------------------

test_that("prepare_alarm_zones keeps only the four zone types and labels timeframes", {
  weekly <- make_registry("bear_ob")
  daily <- make_registry("bull_fvg")
  daily <- data.table::rbindlist(list(
    daily,
    data.table::copy(daily)[, type := "bear_other"]
  ))

  z <- prepare_alarm_zones(weekly, daily)

  expect_equal(nrow(z), 2L)
  expect_setequal(z$zone_timeframe, c("weekly", "daily"))
  expect_setequal(z$zone_type, c("bear_ob", "bull_fvg"))
})

test_that("prepare_alarm_zones gives a never broken zone a far future end", {
  z <- prepare_alarm_zones(make_registry(), make_registry("bear_ob"))

  expect_equal(z$invalidated_at, as.POSIXct("2099-01-01", tz = "UTC"))
})

test_that("restrict_to_h1_era drops bars that end before the H1 history starts", {
  daily <- make_period_data("daily", n = 8)
  h1 <- data.table::data.table(
    ticker = "eurusd",
    date_time = hr(60)
  )

  res <- restrict_to_h1_era(daily, h1, "daily")

  # day 3 runs from hour 48 to 71:59 and still holds hour 60
  expect_equal(min(res$date_time), dy(3))
  expect_equal(nrow(res), 6L)
})

test_that("alarms carry timeframe h1 so they can be saved", {
  a <- run_story(make_story())$alarms

  expect_equal(a$timeframe, "h1")
  expect_equal(names(a)[1:3], c("ticker", "asset_class", "timeframe"))
})
