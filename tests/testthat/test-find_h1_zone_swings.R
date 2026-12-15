# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for find_h1_zone_swings()   (Reversal Watch, Step 1: the starting list)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Rule being tested:
#   Every confirmed H1 swing that sits inside a weekly or daily zone that was
#   alive at the swing time becomes one alarm row.
#   * swing high  -> bearish zone (bear_fvg, bear_ob)
#   * swing low   -> bullish zone (bull_fvg, bull_ob)

# ---- Small helpers (only used in this file) -----------------------------------

hr <- function(h) as.POSIXct("2024-03-04 00:00:00", tz = "UTC") + h * 3600

# One H1 row on the CONFIRMATION bar (12 hours after the real swing).
# The real swing time travels in h1_swing_time.
make_h1 <- function(
  swing_hour,
  type = "high",
  price = 1.11,
  ticker = "eurusd"
) {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    date_time = hr(swing_hour + 12),
    h1_swing_time = hr(swing_hour),
    h1_swing_high = if (type == "high") price else NA_real_,
    h1_swing_low = if (type == "low") price else NA_real_
  )
}

make_zones <- function(
  zone_type = "bear_ob",
  bot = 1.10,
  top = 1.12,
  formed = 0,
  invalid = 1000,
  tf = "daily",
  ticker = "eurusd"
) {
  data.table::data.table(
    ticker = ticker,
    asset_class = "forex",
    zone_timeframe = tf,
    zone_type = zone_type,
    zone_bot = bot,
    zone_top = top,
    formed_at = hr(formed),
    invalidated_at = hr(invalid)
  )
}

# ---- 1. No alarm when there is no valid zone ------------------------------------

test_that("a swing outside every zone gives no alarm", {
  h1 <- make_h1(swing_hour = 30, type = "high", price = 1.20)
  zones <- make_zones(bot = 1.10, top = 1.12)

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 0L)
})

test_that("a swing in a zone that had not formed yet gives no alarm", {
  h1 <- make_h1(swing_hour = 30)
  zones <- make_zones(formed = 40)

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 0L)
})

test_that("a swing in a zone that was already broken gives no alarm", {
  h1 <- make_h1(swing_hour = 30)
  zones <- make_zones(formed = 0, invalid = 25)

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 0L)
})

# ---- 2. Direction rule ----------------------------------------------------------

test_that("a swing high only matches a bearish zone", {
  h1 <- make_h1(swing_hour = 30, type = "high")

  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bull_ob"))), 0L)
  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bull_fvg"))), 0L)
  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bear_ob"))), 1L)
  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bear_fvg"))), 1L)
})

test_that("a swing low only matches a bullish zone", {
  h1 <- make_h1(swing_hour = 30, type = "low")

  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bear_ob"))), 0L)
  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bear_fvg"))), 0L)
  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bull_ob"))), 1L)
  expect_equal(nrow(find_h1_zone_swings(h1, make_zones("bull_fvg"))), 1L)
})

# ---- 3. Zone edges count as inside ----------------------------------------------

test_that("a swing exactly on the zone bottom or top counts as inside", {
  h1 <- data.table::rbindlist(list(
    make_h1(swing_hour = 30, price = 1.10),
    make_h1(swing_hour = 60, price = 1.12)
  ))
  zones <- make_zones(bot = 1.10, top = 1.12)

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 2L)
})

# ---- 4. Two zones, one alarm ----------------------------------------------------

test_that("a swing in a weekly and a daily zone is one row with both listed", {
  h1 <- make_h1(swing_hour = 30, price = 1.11)
  zones <- data.table::rbindlist(list(
    make_zones("bear_ob", bot = 1.10, top = 1.12, tf = "weekly", invalid = 800),
    make_zones("bear_fvg", bot = 1.105, top = 1.115, tf = "daily", invalid = 500)
  ))

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 1L)
  expect_equal(res$zone_timeframes, "weekly, daily")
  expect_equal(res$zone_types, "bear_ob, bear_fvg")
  expect_equal(res$confluence, "weekly(bear_ob), daily(bear_fvg)")
  expect_equal(res$zone_bot, 1.10)
  expect_equal(res$zone_top, 1.12)
  # the alarm lives until the LAST zone breaks
  expect_equal(res$zone_alive_until, hr(800))
})

test_that("with one zone, zone_alive_until is the time that zone breaks", {
  h1 <- make_h1(swing_hour = 30)
  zones <- make_zones(invalid = 500)

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(res$zone_alive_until, hr(500))
})

# ---- 5. Times -------------------------------------------------------------------

test_that("the row keeps the real swing time and the confirmation time", {
  h1 <- make_h1(swing_hour = 30)
  zones <- make_zones()

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(res$swing_time, hr(30))
  expect_equal(res$confirm_time, hr(42))
  expect_true(res$confirm_time > res$swing_time)
})

# ---- 6. Tickers stay apart ------------------------------------------------------

test_that("a swing never matches a zone of another ticker", {
  h1 <- make_h1(swing_hour = 30, ticker = "eurusd")
  zones <- make_zones(ticker = "usdjpy")

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 0L)
})

# ---- 7. Empty input -------------------------------------------------------------

test_that("no swings at all gives an empty table with the right columns", {
  h1 <- make_h1(swing_hour = 30)
  h1[, h1_swing_high := NA_real_]
  zones <- make_zones()

  res <- find_h1_zone_swings(h1, zones)

  expect_equal(nrow(res), 0L)
  expect_true(all(
    c(
      "ticker",
      "asset_class",
      "swing_time",
      "confirm_time",
      "swing_type",
      "swing_price",
      "zone_timeframes",
      "zone_types",
      "zone_bot",
      "zone_top",
      "zone_alive_until",
      "confluence"
    ) %in%
      names(res)
  ))
})

test_that("a missing column stops the function with an error", {
  h1 <- make_h1(swing_hour = 30)
  h1[, h1_swing_time := NULL]

  expect_error(find_h1_zone_swings(h1, make_zones()))
})
