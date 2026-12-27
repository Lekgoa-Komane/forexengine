# tests/testthat/test-trend_structure.R
#
# Replaces test-bos_choch_flips.R. Same ideas, now for compute_trend_structure().
#
# What is different from the old tests (on purpose):
#   * There is no `bias` input. The trend starts at the FIRST REAL BREAK, so
#     most tests first "seed" a trend with two extra bars (see seed_rows()).
#     The seed bars are cut off again before you compare anything.
#   * The first break of a ticker gets no BOS / CHoCH label.
#   * trend_state can also be "range". A range needs 4 swings with no break,
#     the last 3 swings QUIET and not all one way.
#   * A range breakout is a BOS if it follows the trend from before the range
#     and a CHoCH if it goes against it. There is no label if there was no
#     trend before.

NO_CHOCH <- "no_choch"
NO_BOS <- "no_bos"

# ---- helpers -------------------------------------------------------------------

# Two bars that start a trend. After them trend_state is "bullish" or "bearish".
# The seed prices are far away from the test prices, so the test starts clean.
seed_rows <- function(trend) {
  if (is.null(trend)) {
    return(NULL)
  }
  close <- if (trend == "bullish") c(0.85, 0.95) else c(1.25, 1.15)
  sh <- if (trend == "bullish") c(0.90, NA) else c(1.30, NA)
  sl <- if (trend == "bullish") c(0.80, NA) else c(1.20, NA)
  data.table::data.table(
    high = close + 0.001,
    low = close - 0.001,
    close = close,
    swing_high = sh,
    swing_low = sl,
    volatility = 0.5,
    sw_gap = NA_real_,
    sw_structure = NA_character_
  )
}

# A small price series.
# `volatility` is the same on every bar, so with choch_quant = 0.5 a close has
# to move more than 0.5 % beyond a level to count as a break.
# `trend` = "bullish" / "bearish" puts a seed in front (cut off by run_walk).
make_bars <- function(
  close,
  sh = NULL,
  sl = NULL,
  high = NULL,
  low = NULL,
  volatility = 0.5,
  sw_gap = NULL,
  sw_structure = NULL,
  trend = NULL
) {
  n <- length(close)
  body <- data.table::data.table(
    high = if (is.null(high)) close + 0.001 else high,
    low = if (is.null(low)) close - 0.001 else low,
    close = close,
    swing_high = if (is.null(sh)) rep(NA_real_, n) else sh,
    swing_low = if (is.null(sl)) rep(NA_real_, n) else sl,
    volatility = rep_len(volatility, n),
    sw_gap = if (is.null(sw_gap)) rep(NA_real_, n) else sw_gap,
    sw_structure = if (is.null(sw_structure)) {
      rep(NA_character_, n)
    } else {
      sw_structure
    }
  )
  seed <- seed_rows(trend)
  out <- data.table::rbindlist(list(seed, body))
  data.table::setattr(out, "seed_n", if (is.null(seed)) 0L else nrow(seed))
  out
}

# Runs the function and cuts the seed bars off every result.
# The range settings are small on purpose: 1 earlier move is enough and the
# 0.5 quantile is used for both limits.
run_walk <- function(
  bars,
  choch_quant = 0.5,
  vol_window = 20L,
  vol_min_obs = 1L,
  sw_quant_bot = 0.5,
  sw_quant_top = 0.5,
  sw_min_obs = 1L
) {
  res <- compute_trend_structure(
    bars,
    choch_quant = choch_quant,
    vol_window = vol_window,
    vol_min_obs = vol_min_obs,
    sw_quant_bot = sw_quant_bot,
    sw_quant_top = sw_quant_top,
    sw_min_obs = sw_min_obs
  )
  k <- attr(bars, "seed_n")
  if (!is.null(k) && k > 0L) {
    res <- lapply(res, function(v) v[-seq_len(k)])
  }
  res
}

# Bars built from a list of swings, one swing per bar.
# types : "high" / "low", prices : swing price, gaps : sw_gap, structs : HH...
# `extra_close` adds bars with no swing after the swings.
swing_bars <- function(
  types,
  prices,
  gaps,
  structs,
  extra_close = numeric(0),
  trend = NULL,
  extra_high = NULL,
  extra_low = NULL
) {
  n <- length(types)
  m <- length(extra_close)
  sh <- c(ifelse(types == "high", prices, NA_real_), rep(NA_real_, m))
  sl <- c(ifelse(types == "low", prices, NA_real_), rep(NA_real_, m))
  close <- c(rep(1.09, n), extra_close)
  make_bars(
    close = close,
    sh = sh,
    sl = sl,
    sw_gap = c(gaps, rep(NA_real_, m)),
    sw_structure = c(structs, rep(NA_character_, m)),
    trend = trend
  )
}

# 7 swings that make a real range: the first two give no gap, swings 3 and 4
# are BIG (+2.0 and -2.0) and give the limits, swings 5 to 7 are small and
# mixed. The range starts on swing 7 (bar 7). Range top 1.1025, bottom 1.077.
RANGE_TYPES <- c("high", "low", "high", "low", "high", "low", "high")
RANGE_PRICES <- c(1.100, 1.080, 1.102, 1.078, 1.103, 1.077, 1.1025)
RANGE_GAPS <- c(NA, NA, 2.0, -2.0, 0.1, -0.1, -0.05)
RANGE_STRUCTS <- c(NA, NA, "HH", "LL", "HH", "LL", "LH")

# ---- The shape of the result ---------------------------------------------------

test_that("the result has the ten documented vectors, one value per bar", {
  bars <- make_bars(
    c(1.09, 1.095, 1.11, 1.12),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- run_walk(bars)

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
      "trend_state",
      "prior_trend"
    )
  )
  for (nm in names(res)) {
    expect_length(res[[nm]], 4L)
  }
})

test_that("a missing input column gives a clear error", {
  bars <- make_bars(c(1.09, 1.10), sh = c(1.10, NA), sl = c(1.08, NA))
  bars[, sw_gap := NULL]

  expect_error(run_walk(bars), "missing columns: sw_gap")
})

# ---- Where the trend state comes from -------------------------------------------

test_that("trend_state is NA until the first real break, then it is set", {
  up <- make_bars(
    c(1.09, 1.095, 1.11, 1.12),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )
  down <- make_bars(
    c(1.09, 1.085, 1.07, 1.06),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res_up <- run_walk(up)
  res_down <- run_walk(down)

  expect_equal(res_up$trend_state, c(NA, NA, "bullish", "bullish"))
  expect_equal(res_down$trend_state, c(NA, NA, "bearish", "bearish"))
  expect_equal(res_up$prior_trend, c(NA, NA, "bullish", "bullish"))
})

test_that("the first break sets the trend but gets no BOS / CHoCH label", {
  bars <- make_bars(
    c(1.09, 1.095, 1.11, 1.12),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  res <- run_walk(bars)

  expect_equal(res$bos_type, rep(NO_BOS, 4))
  expect_equal(res$choch_type, rep(NO_CHOCH, 4))
  # the level that was broken is still reported on the break bar
  expect_equal(res$choch_level, c(1.10, 1.10, 1.10, 1.08))
  # and the broken level is cleared afterwards
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, NA))
  expect_equal(res$bear_level, rep(1.08, 4))
})

test_that("with no swings at all nothing happens", {
  bars <- make_bars(c(1.09, 1.10, 1.12, 1.15))

  res <- run_walk(bars)

  expect_true(all(is.na(res$trend_state)))
  expect_equal(res$bos_type, rep(NO_BOS, 4))
  expect_equal(res$choch_type, rep(NO_CHOCH, 4))
})

test_that("swings that are never broken leave the trend empty", {
  bars <- make_bars(
    rep(1.09, 4),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA)
  )

  expect_true(all(is.na(run_walk(bars)$trend_state)))
})

# ---- CHoCH: the trend flips -------------------------------------------------------

test_that("a break above the swing high in a bearish trend is a bull CHoCH", {
  bars <- make_bars(
    c(1.0900, 1.0950, 1.1100, 1.1200),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA),
    trend = "bearish"
  )

  res <- run_walk(bars)

  expect_equal(res$choch_type, c(NO_CHOCH, NO_CHOCH, "bull_choch", NO_CHOCH))
  expect_equal(res$bos_type, rep(NO_BOS, 4))
  expect_equal(res$choch_level, c(1.10, 1.10, 1.10, 1.08))
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, NA))
  expect_equal(res$bear_level, rep(1.08, 4))
})

test_that("on the bull CHoCH bar itself the trend is already bullish", {
  bars <- make_bars(
    c(1.0900, 1.0950, 1.1100, 1.1200),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA),
    trend = "bearish"
  )

  res <- run_walk(bars)

  expect_equal(res$trend_state, c("bearish", "bearish", "bullish", "bullish"))
})

test_that("a break below the swing low in a bullish trend is a bear CHoCH", {
  bars <- make_bars(
    c(1.0900, 1.0850, 1.0700, 1.0600),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA),
    trend = "bullish"
  )

  res <- run_walk(bars)

  expect_equal(res$choch_type, c(NO_CHOCH, NO_CHOCH, "bear_choch", NO_CHOCH))
  expect_equal(res$bos_type, rep(NO_BOS, 4))
  expect_equal(res$choch_level, c(1.08, 1.08, 1.08, 1.10))
  expect_equal(res$bear_level, c(1.08, 1.08, 1.08, NA))
  expect_equal(res$bull_level, rep(1.10, 4))
  expect_equal(res$trend_state, c("bullish", "bullish", "bearish", "bearish"))
})

# ---- BOS: the trend continues, nothing flips --------------------------------------

test_that("a break in the direction of the trend is a BOS and does not flip it", {
  up <- make_bars(
    c(1.0900, 1.0950, 1.1100, 1.1200),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA),
    trend = "bullish"
  )
  down <- make_bars(
    c(1.0900, 1.0850, 1.0700, 1.0600),
    sh = c(1.10, NA, NA, NA),
    sl = c(1.08, NA, NA, NA),
    trend = "bearish"
  )

  res_up <- run_walk(up)
  res_down <- run_walk(down)

  expect_equal(res_up$bos_type, c(NO_BOS, NO_BOS, "bull_bos", NO_BOS))
  expect_equal(res_up$choch_type, rep(NO_CHOCH, 4))
  expect_equal(res_up$trend_state, rep("bullish", 4))
  expect_equal(res_up$choch_level, c(1.08, 1.08, 1.10, 1.08))

  expect_equal(res_down$bos_type, c(NO_BOS, NO_BOS, "bear_bos", NO_BOS))
  expect_equal(res_down$choch_type, rep(NO_CHOCH, 4))
  expect_equal(res_down$trend_state, rep("bearish", 4))
  expect_equal(res_down$choch_level, c(1.10, 1.10, 1.08, 1.10))
})

# ---- After a CHoCH ----------------------------------------------------------------

test_that("after a CHoCH a fresh swing re-arms the level and the next break is a BOS", {
  bars <- make_bars(
    close = c(1.09, 1.095, 1.11, 1.12, 1.125, 1.17),
    sh = c(1.10, NA, NA, NA, 1.15, NA),
    sl = c(1.08, NA, NA, NA, NA, NA),
    trend = "bearish"
  )

  res <- run_walk(bars)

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
    sh = c(1.10, NA, NA, NA, NA, NA),
    sl = c(1.08, NA, NA, NA, NA, NA),
    trend = "bearish"
  )

  res <- run_walk(bars)

  expect_equal(sum(res$choch_type != NO_CHOCH), 1L)
  expect_equal(sum(res$bos_type != NO_BOS), 0L)
})

test_that("a newly confirmed swing replaces the previous one", {
  bars <- make_bars(
    rep(1.09, 4),
    sh = c(1.10, NA, NA, 1.12),
    sl = c(1.08, NA, NA, NA)
  )

  res <- run_walk(bars)

  expect_equal(res$prev_sh, c(1.10, 1.10, 1.10, 1.12))
  expect_equal(res$bull_level, c(1.10, 1.10, 1.10, 1.12))
  expect_equal(res$prev_sl, rep(1.08, 4))
})

# ---- How big a move counts ---------------------------------------------------------

test_that("a move smaller than the volatility threshold is not a break", {
  # 1.103 is only 0.27 % above 1.10, below the 0.5 % threshold
  bars <- make_bars(
    c(1.0900, 1.1030, 1.1030),
    sh = c(1.10, NA, NA),
    sl = c(1.08, NA, NA),
    trend = "bearish"
  )

  res <- run_walk(bars)

  expect_equal(res$choch_type, rep(NO_CHOCH, 3))
  expect_equal(res$bos_type, rep(NO_BOS, 3))
  expect_equal(res$bull_level, rep(1.10, 3))
  expect_equal(res$trend_state, rep("bearish", 3))
})

test_that("the size needed comes from the choch_quant quantile of volatility", {
  # no seed here: the volatility changes bar by bar
  bars <- make_bars(
    close = c(1.09, 1.095, 1.105, 1.12, 1.13),
    sh = c(1.10, NA, NA, NA, NA),
    sl = c(1.08, NA, NA, NA, NA),
    volatility = c(0.2, 0.4, 0.6, 0.8, 1.0)
  )

  # bar 3 moves 0.45 %. The median of the volatility so far is 0.4: it counts.
  middle <- run_walk(bars, choch_quant = 0.5)
  # the top value so far is 0.6: bar 3 is too small, bar 4 (1.8 %) counts
  strict <- run_walk(bars, choch_quant = 1.0)

  expect_equal(which(!is.na(middle$trend_state))[1], 3L)
  expect_equal(which(!is.na(strict$trend_state))[1], 4L)
})

# ---- Swings with exactly the same price ----------------------------------------------

test_that("a new swing at exactly the same price still counts as a new swing", {
  # Bar 3 breaks the swing high 1.10 (BOS) and clears the level. On bar 4 a new
  # swing high is confirmed at exactly 1.10. A confirmed swing is always a new
  # swing, whatever its price, so the level is armed again and bar 5 can fire.
  bars <- make_bars(
    close = c(1.09, 1.09, 1.11, 1.09, 1.12),
    sh = c(1.10, NA, NA, 1.10, NA),
    sl = c(NA, 1.08, NA, NA, NA),
    trend = "bullish"
  )

  res <- run_walk(bars)

  expect_equal(res$bull_level, rep(1.10, 5))
  expect_equal(res$bos_type, c(NO_BOS, NO_BOS, "bull_bos", NO_BOS, "bull_bos"))
  expect_equal(res$choch_type, rep(NO_CHOCH, 5))
})

# ---- Liquidity sweeps ------------------------------------------------------------------

test_that("a wick beyond a swing that closes back inside is a liquidity sweep", {
  bars <- make_bars(
    close = c(1.090, 1.095, 1.085),
    high = c(1.095, 1.105, 1.095),
    low = c(1.085, 1.090, 1.075),
    sh = c(1.10, NA, NA),
    sl = c(1.08, NA, NA)
  )

  res <- run_walk(bars)

  expect_equal(res$sweep_type, c(NA, "bull_liq_sweep", "bear_liq_sweep"))
})

# ---- Ranges ------------------------------------------------------------------------------

test_that("a range starts when 4+ swings have no break, the last 3 are quiet and mixed", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.09),
    trend = "bullish"
  )

  res <- run_walk(bars)

  # swings 5 and 6 are not enough yet; the range starts on swing 7 (bar 7)
  expect_equal(res$trend_state[1:6], rep("bullish", 6))
  expect_equal(res$trend_state[7:9], rep("range", 3))
  # the trend before the range is remembered
  expect_equal(res$prior_trend[7:9], rep("bullish", 3))
})

test_that("in a range the levels are the range top and bottom", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.09),
    trend = "bullish"
  )

  res <- run_walk(bars)

  expect_equal(res$bull_level[8:9], rep(1.1025, 2))
  expect_equal(res$bear_level[8:9], rep(1.077, 2))
  # on a quiet bar in a range, choch_level is the range top
  expect_equal(res$choch_level[8:9], rep(1.1025, 2))
})

test_that("a new swing beyond the range edge widens the range", {
  # bar 8 is a new swing high above the range top
  types <- c(RANGE_TYPES, "high")
  prices <- c(RANGE_PRICES, 1.105)
  gaps <- c(RANGE_GAPS, 0.1)
  structs <- c(RANGE_STRUCTS, "HH")
  bars <- swing_bars(
    types,
    prices,
    gaps,
    structs,
    extra_close = 1.09,
    trend = "bullish"
  )

  res <- run_walk(bars)

  expect_equal(res$trend_state[8:9], rep("range", 2))
  expect_equal(res$bull_level[8:9], rep(1.105, 2))
  expect_equal(res$bear_level[8:9], rep(1.077, 2))
})

test_that("a slow trend is not called a range, even when its steps are small", {
  # swings 5 to 7 are small, but all one way: HH, HL, HH
  structs <- c(NA, NA, "HH", "LL", "HH", "HL", "HH")
  gaps <- c(NA, NA, 2.0, -2.0, 0.1, 0.1, 0.1)
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    gaps,
    structs,
    extra_close = c(1.09, 1.09),
    trend = "bullish"
  )

  res <- run_walk(bars)

  expect_false("range" %in% res$trend_state)
  expect_equal(res$trend_state, rep("bullish", 9))
})

test_that("a range needs all of the last 3 swings to be quiet", {
  # swing 6 is a BIG move down (-3.0), so it is not quiet
  gaps <- c(NA, NA, 2.0, -2.0, 0.1, -3.0, -0.05)
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    gaps,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.09),
    trend = "bullish"
  )

  expect_false("range" %in% run_walk(bars)$trend_state)
})

test_that("no range can start before enough earlier moves exist for the limits", {
  # the limits need 3 earlier up-moves AND 3 earlier down-moves; there are 2
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.09),
    trend = "bullish"
  )

  res <- run_walk(bars, sw_min_obs = 3L)

  expect_false("range" %in% res$trend_state)
})

test_that("fewer than 4 swings since the last break cannot start a range", {
  # seed break, then only 3 swings: the first three of the range pattern
  bars <- swing_bars(
    RANGE_TYPES[1:3],
    RANGE_PRICES[1:3],
    RANGE_GAPS[1:3],
    RANGE_STRUCTS[1:3],
    extra_close = c(1.09, 1.09),
    trend = "bullish"
  )

  expect_false("range" %in% run_walk(bars)$trend_state)
})

# ---- Range breakouts ---------------------------------------------------------------------

test_that("an upward range breakout in a bullish trend is a BOS and sets the trend", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.12, 1.125),
    trend = "bullish"
  )

  res <- run_walk(bars)

  # bar 8 quiet, bar 9 breaks out upward
  expect_equal(res$bos_type[9], "bull_range_bos")
  expect_equal(sum(res$bos_type != NO_BOS), 1L)
  # no CHoCH anywhere: the same move is not labelled a second time
  expect_equal(res$choch_type, rep(NO_CHOCH, 10))
  expect_equal(res$choch_level[9], 1.1025)
  # the trend is bullish on the breakout bar itself
  expect_equal(res$trend_state[8:10], c("range", "bullish", "bullish"))
})

test_that("a downward range breakout in a bullish trend is a CHoCH", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.06, 1.055),
    trend = "bullish"
  )

  res <- run_walk(bars)

  expect_equal(res$choch_type[9], "bear_range_choch")
  expect_equal(sum(res$choch_type != NO_CHOCH), 1L)
  expect_equal(sum(res$bos_type != NO_BOS), 0L)
  expect_equal(res$choch_level[9], 1.077)
  expect_equal(res$trend_state[8:10], c("range", "bearish", "bearish"))
})

test_that("an upward range breakout in a bearish trend is a CHoCH", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.12, 1.125),
    trend = "bearish"
  )

  res <- run_walk(bars)

  expect_equal(res$choch_type[9], "bull_range_choch")
  expect_equal(sum(res$bos_type != NO_BOS), 0L)
  expect_equal(res$trend_state[8:10], c("range", "bullish", "bullish"))
})

test_that("a downward range breakout in a bearish trend is a BOS", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.06, 1.055),
    trend = "bearish"
  )

  res <- run_walk(bars)

  expect_equal(res$bos_type[9], "bear_range_bos")
  expect_equal(sum(res$choch_type != NO_CHOCH), 0L)
  expect_equal(res$trend_state[8:10], c("range", "bearish", "bearish"))
})

test_that("a range with no trend before it gives a breakout with no label", {
  # no seed: the first thing that happens is the range itself
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.12, 1.125)
  )

  res <- run_walk(bars)

  expect_equal(res$trend_state[7:8], rep("range", 2))
  expect_true(all(is.na(res$prior_trend[1:8])))
  expect_equal(res$bos_type, rep(NO_BOS, 10))
  expect_equal(res$choch_type, rep(NO_CHOCH, 10))
  # but the trend is set on the breakout bar
  expect_equal(res$trend_state[9:10], rep("bullish", 2))
})

test_that("after a range breakout both levels start clean", {
  bars <- swing_bars(
    RANGE_TYPES,
    RANGE_PRICES,
    RANGE_GAPS,
    RANGE_STRUCTS,
    extra_close = c(1.09, 1.12, 1.125, 1.13),
    trend = "bullish"
  )

  res <- run_walk(bars)

  # after the breakout bar (9) neither the broken top nor the old swing low
  # is armed: both wait for a fresh swing
  expect_true(all(is.na(res$bull_level[10:11])))
  expect_true(all(is.na(res$bear_level[10:11])))
  # and further bars beyond the old range top do not fire again
  expect_equal(sum(res$bos_type != NO_BOS), 1L)
})
