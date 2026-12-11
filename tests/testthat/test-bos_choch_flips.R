# tests/testthat/test-bos_choch_flips.R

# A small price series for the BOS/CHoCH state machine.
# `volatility` is the same on every bar, so with choch_quant = 0.5 a close has
# to move more than 0.5 % beyond a level to count as a breach.
make_bars <- function(
  close,
  bias,
  sh = NULL,
  sl = NULL,
  high = NULL,
  low = NULL,
  volatility = 0.5
) {
  n <- length(close)
  data.table::data.table(
    high = if (is.null(high)) close + 0.001 else high,
    low = if (is.null(low)) close - 0.001 else low,
    close = close,
    swing_high = if (is.null(sh)) rep(NA_real_, n) else sh,
    swing_low = if (is.null(sl)) rep(NA_real_, n) else sl,
    bias = rep_len(bias, n),
    volatility = rep_len(volatility, n)
  )
}

NO_CHOCH <- "no_choch"
NO_BOS <- "no_bos"

# ---- The shape of the result --------------------------------------------------

test_that("the result has the nine documented vectors, one value per bar", {
  bars <- make_bars(
    c(1.09, 1.095, 1.11, 1.12),
    "bearish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_setequal(
    names(res),
    c(
      "prev_sh",
      "prev_sl",
      "bull_level",
      "bear_level",
      "choch_level",
      "choch_type",
      "bos_type",
      "sweep_type",
      "trend_state"
    )
  )
  for (nm in names(res)) {
    expect_length(res[[nm]], 4L)
  }
})

# ---- CHoCH: the trend flips ---------------------------------------------------

test_that("a break above the swing high in a bearish trend is a bull CHoCH", {
  bars <- make_bars(
    c(1.0900, 1.0950, 1.1100, 1.1200),
    "bearish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  # the event is on the breach bar only
  expect_equal(res$choch_type, c(NO_CHOCH, NO_CHOCH, "bull_choch", NO_CHOCH))
  expect_equal(res$bos_type, rep(NO_BOS, 4))
  # the level that was broken is reported on the breach bar
  expect_equal(res$choch_level, c(1.10, 1.10, 1.10, 1.08))
  # the broken level is cleared afterwards
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, NA))
  expect_equal(res$bear_level, rep(1.08, 4))
})

test_that("on the bull CHoCH bar itself the trend is already bullish", {
  bars <- make_bars(
    c(1.0900, 1.0950, 1.1100, 1.1200),
    "bearish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  # the flip is shown on the CHoCH bar (bar 3), not one bar later
  expect_equal(res$trend_state, c("bearish", "bearish", "bullish", "bullish"))
})

test_that("a break below the swing low in a bullish trend is a bear CHoCH", {
  bars <- make_bars(
    c(1.0900, 1.0850, 1.0700, 1.0600),
    "bullish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res$choch_type, c(NO_CHOCH, NO_CHOCH, "bear_choch", NO_CHOCH))
  expect_equal(res$bos_type, rep(NO_BOS, 4))
  expect_equal(res$choch_level, c(1.08, 1.08, 1.08, 1.10))
  expect_equal(res$bear_level, c(1.08, 1.08, 1.08, NA))
  expect_equal(res$bull_level, rep(1.10, 4))
})

test_that("on the bear CHoCH bar itself the trend is already bearish", {
  bars <- make_bars(
    c(1.0900, 1.0850, 1.0700, 1.0600),
    "bullish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  # the flip is shown on the CHoCH bar (bar 3), not one bar later
  expect_equal(res$trend_state, c("bullish", "bullish", "bearish", "bearish"))
})

# ---- BOS: the trend continues, nothing flips --------------------------------

test_that("a break in the direction of the trend is a BOS and does not flip it", {
  up <- make_bars(
    c(1.0900, 1.0950, 1.1100, 1.1200),
    "bullish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )
  down <- make_bars(
    c(1.0900, 1.0850, 1.0700, 1.0600),
    "bearish",
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res_up <- compute_dynamic_bos_choch(
    up,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )
  res_down <- compute_dynamic_bos_choch(
    down,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res_up$bos_type, c(NO_BOS, NO_BOS, "bull_bos", NO_BOS))
  expect_equal(res_up$choch_type, rep(NO_CHOCH, 4))
  expect_equal(res_up$trend_state, rep("bullish", 4))
  expect_equal(res_up$choch_level, c(1.08, 1.08, 1.10, 1.08))

  expect_equal(res_down$bos_type, c(NO_BOS, NO_BOS, "bear_bos", NO_BOS))
  expect_equal(res_down$choch_type, rep(NO_CHOCH, 4))
  expect_equal(res_down$trend_state, rep("bearish", 4))
  expect_equal(res_down$choch_level, c(1.10, 1.10, 1.08, 1.10))
})

# ---- After a CHoCH --------------------------------------------------------------

test_that("after a CHoCH a fresh swing re-arms the level and the next break is a BOS", {
  # the bias column keeps saying "bearish"; the labels must follow the
  # internal trend state, which flipped at bar 3
  bars <- make_bars(
    close = c(1.09, 1.095, 1.11, 1.12, 1.125, 1.17),
    bias = "bearish",
    sh = c(1.10, NA, NA, NA, 1.15, NA),
    sl = c(1.08, NA, NA, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(
    res$choch_type,
    c(NO_CHOCH, NO_CHOCH, "bull_choch", NO_CHOCH, NO_CHOCH, NO_CHOCH)
  )
  expect_equal(
    res$bos_type,
    c(NO_BOS, NO_BOS, NO_BOS, NO_BOS, NO_BOS, "bull_bos")
  )
  expect_equal(
    res$trend_state,
    c("bearish", "bearish", "bullish", "bullish", "bullish", "bullish")
  )
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, NA, 1.15, 1.15))
  expect_equal(res$choch_level, c(1.10, 1.10, 1.10, 1.08, 1.08, 1.15))
})

test_that("a level is used once: more bars beyond it do not fire again", {
  bars <- make_bars(
    c(1.09, 1.095, 1.11, 1.12, 1.13, 1.14),
    "bearish",
    sh = c(1.10, NA, NA, NA, NA, NA),
    sl = c(1.08, NA, NA, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(sum(res$choch_type != NO_CHOCH), 1L)
  expect_equal(sum(res$bos_type != NO_BOS), 0L)
})

test_that("a newly confirmed swing replaces the previous one", {
  bars <- make_bars(
    rep(1.09, 4),
    "bullish",
    sh = c(1.10, NA, NA, 1.12),
    sl = c(1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res$prev_sh, c(1.10, 1.10, 1.10, 1.12))
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, 1.12))
  expect_equal(res$prev_sl, rep(1.08, 4))
})

# ---- How big a move counts -----------------------------------------------------

test_that("a move smaller than the volatility threshold is not a breach", {
  # 1.103 is only 0.27 % above 1.10, below the 0.5 % threshold
  bars <- make_bars(
    c(1.0900, 1.1030, 1.1030),
    "bearish",
    sh = c(1.10, NA, NA),
    sl = c(1.08, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res$choch_type, rep(NO_CHOCH, 3))
  expect_equal(res$bos_type, rep(NO_BOS, 3))
  expect_equal(res$bull_level, rep(1.10, 3))
  expect_equal(res$trend_state, rep("bearish", 3))
})

test_that("the size needed comes from the choch_quant quantile of volatility", {
  bars <- make_bars(
    close = c(1.09, 1.095, 1.105, 1.12, 1.13),
    bias = "bearish",
    sh = c(1.10, NA, NA, NA, NA),
    sl = c(1.08, NA, NA, NA, NA),
    volatility = c(0.2, 0.4, 0.6, 0.8, 1.0)
  )

  # the median is 0.6: the 0.9 % move at bar 3 counts
  middle <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )
  # the top value is 1.0: bar 3 is too small, bar 4 (1.8 %) counts
  strict <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 1.0,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(which(middle$choch_type != NO_CHOCH), 3L)
  expect_equal(which(strict$choch_type != NO_CHOCH), 4L)
})

# ---- Where the trend state comes from ------------------------------------------

test_that("trend_state is set once, from the first bullish or bearish bias", {
  bars <- make_bars(rep(1.09, 4), bias = c(NA, "range", "bullish", "bearish"))

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  # NA and "range" do not seed it, and a later "bearish" does not change it
  expect_equal(res$trend_state, c(NA, NA, "bullish", "bullish"))
})

# ---- Used levels stay used (a broken level never comes back) -------------------

test_that("a level broken before a range is not used again when the trend resumes", {
  # bars 1-4 trend, bars 5-6 range, bars 7-8 trend again.
  # Bar 4 breaks the swing high 1.10 (BOS). The old code put that same high
  # back as an active level when the trend resumed, so bar 7 (1.12) fired a
  # second BOS on a level that was already broken.
  bars <- make_bars(
    close = c(1.09, 1.09, 1.09, 1.11, 1.105, 1.105, 1.12, 1.125),
    bias = c(rep("bullish", 4), "range", "range", "bullish", "bullish"),
    sh = c(1.10, rep(NA, 7)),
    sl = c(NA, 1.08, rep(NA, 6))
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  # one BOS only, on bar 4
  expect_equal(which(res$bos_type != NO_BOS), 4L)
  expect_equal(res$bos_type[4], "bull_bos")
  expect_equal(res$choch_type, rep(NO_CHOCH, 8))
  # the broken high stays cleared through the range and after it
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, 1.10, NA, NA, NA, NA))
  # the swing low was never broken, so it is still active
  expect_equal(res$bear_level, c(NA, rep(1.08, 7)))
})

# ---- A range breakout gets one label, and sets the trend -----------------------

test_that("an upward range breakout sets the trend to bullish with no extra CHoCH", {
  # bars 1-3 bearish trend, bars 4-6 range, bars 7-10 bullish trend.
  # Bar 6 breaks out of the range upward. The old code kept the trend as
  # "bearish", so bar 7 labelled the same move again as a bull CHoCH.
  bars <- make_bars(
    close = c(1.09, 1.09, 1.09, 1.09, 1.09, 1.12, 1.13, 1.14, 1.15, 1.16),
    bias = c(rep("bearish", 3), rep("range", 3), rep("bullish", 4)),
    sh = c(1.10, rep(NA, 9)),
    sl = c(NA, 1.08, rep(NA, 8))
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res$bos_type[6], "bull_range_bos")
  expect_equal(sum(res$bos_type != NO_BOS), 1L)
  # no CHoCH anywhere: the same move is not labelled a second time
  expect_equal(res$choch_type, rep(NO_CHOCH, 10))
  # the trend is bullish on the breakout bar itself
  expect_equal(res$trend_state, c(rep("bearish", 5), rep("bullish", 5)))
})

test_that("a downward range breakout sets the trend to bearish with no extra CHoCH", {
  bars <- make_bars(
    close = c(1.09, 1.09, 1.09, 1.09, 1.09, 1.07, 1.06, 1.05, 1.04, 1.03),
    bias = c(rep("bullish", 3), rep("range", 3), rep("bearish", 4)),
    sh = c(1.10, rep(NA, 9)),
    sl = c(NA, 1.08, rep(NA, 8))
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res$bos_type[6], "bear_range_bos")
  expect_equal(sum(res$bos_type != NO_BOS), 1L)
  expect_equal(res$choch_type, rep(NO_CHOCH, 10))
  expect_equal(res$trend_state, c(rep("bullish", 5), rep("bearish", 5)))
})

# ---- Swings with exactly the same price ----------------------------------------

test_that("a new swing at exactly the same price still counts as a new swing", {
  # Bar 3 breaks the swing high 1.10 (BOS) and clears the level. On bar 4 a
  # new swing high is confirmed at exactly 1.10. The old code compared its
  # price with the last swing, saw no difference, and ignored it, so the level
  # stayed cleared and bar 5 (1.12) could not fire. A confirmed swing is
  # always a new swing, whatever its price.
  bars <- make_bars(
    close = c(1.09, 1.09, 1.11, 1.09, 1.12),
    bias = "bullish",
    sh = c(1.10, NA, NA, 1.10, NA),
    sl = c(NA, 1.08, NA, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  # the level is armed again on bar 4
  expect_equal(res$bull_level, rep(1.10, 5))
  expect_equal(
    res$bos_type,
    c(NO_BOS, NO_BOS, "bull_bos", NO_BOS, "bull_bos")
  )
  expect_equal(res$choch_type, rep(NO_CHOCH, 5))
})

# ---- Liquidity sweeps -------------------------------------------------------------

test_that("a wick beyond a swing that closes back inside is a liquidity sweep", {
  bars <- make_bars(
    close = c(1.090, 1.095, 1.085),
    bias = "bullish",
    high = c(1.095, 1.105, 1.095),
    low = c(1.085, 1.090, 1.075),
    sh = c(1.10, NA, NA),
    sl = c(1.08, NA, NA)
  )

  res <- compute_dynamic_bos_choch(
    bars,
    choch_quant = 0.5,
    vol_window = 20L,
    vol_min_obs = 1L
  )

  expect_equal(res$sweep_type, c(NA, "bull_liq_sweep", "bear_liq_sweep"))
})
