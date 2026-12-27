# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# compute_trend_structure()  -  STAGE 1 (merged function, `bias` NOT needed)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Merges compute_dynamic_bos_choch() and track_trend_with_range().
# trend_state is the ONLY source of truth. It can be:
#   "bullish" | "bearish" | "range" | NA (before the first real break)
#
# The old functions stay untouched. This one sits beside them.
#
# Takes ONE ticker's bars (in time order) with these columns:
#   high, low, close, swing_high, swing_low, volatility, sw_gap, sw_structure
# (swing_high / swing_low / sw_gap / sw_structure are NA except on the bar
#  where a swing is confirmed. sw_gap = % step versus the previous swing of
#  the same kind. sw_structure = "HH", "LH", "LL" or "HL".)
#
# Gives back a list, one value per bar:
#   the same 9 columns as compute_dynamic_bos_choch():
#     prev_sh, prev_sl, bull_level, bear_level, choch_level,
#     choch_type, bos_type, sweep_type, trend_state
#   plus one new column:
#     prior_trend  (the trend before the current range, if any)
#
# RULES (all agreed in the design talk)
#   1. Start: trend_state stays NA until the first real break.
#      A real break = a CLOSE past a swing by more than vol_thresh.
#   2. Range can START only when ALL three are true:
#        a. 4 new swings in a row with no break (the 4 is fixed on purpose)
#        b. the last 3 swings are all QUIET: sw_gap sits between the "big
#           down" and "big up" limits, which come from the earlier swings of
#           the same ticker (sw_quant_top / sw_quant_bot, after sw_min_obs
#           swings). Same idea as the old bias rule.
#        c. the last 3 swings are not all one way (not all HH/HL and not all
#           LL/LH). This keeps a slow, steady trend from being called a range.
#      How a range ENDS is unchanged: a close beyond the range top or bottom.
#   3. Range breakout: BOS if it follows the trend from before the range,
#      CHoCH if it goes against it. No label if there was no trend before.
#   4. After a break, that level is cleared until a fresh swing confirms.
#   5. After a range breakout BOTH levels are cleared, so the new trend
#      starts clean (this is the old "FIX 2").
#   6. trend_state on a CHoCH / breakout bar already shows the NEW state.
#   7. Any non-NA swing_high / swing_low counts as a new swing, even if the
#      price equals the last swing.
#
# Two small judgement calls to know about:
#   * bull_level / bear_level show the levels being watched. In a range
#     they show the range top / range bottom (the old function left stale
#     values there).
#   * The very first break of a ticker gets no BOS/CHoCH label (nothing to
#     continue or reverse yet), but choch_level shows the level it broke.
#
#' @noRd
compute_trend_structure <- function(
  dt,
  choch_quant,
  vol_window,
  vol_min_obs,
  sw_quant_bot,
  sw_quant_top,
  sw_min_obs
) {
  needed <- c(
    "high", "low", "close", "swing_high", "swing_low", "volatility",
    "sw_gap", "sw_structure"
  )
  missing_cols <- setdiff(needed, names(dt))
  if (length(missing_cols) > 0L) {
    stop("compute_trend_structure: missing columns: ", paste(missing_cols, collapse = ", "))
  }

  MIN_RANGE_SWINGS <- 4L # rule 2: fixed on purpose

  n <- nrow(dt)

  # ---- outputs (one value per bar) -----------------------------------------
  prev_sh_out <- rep(NA_real_, n)
  prev_sl_out <- rep(NA_real_, n)
  bull_lvl_out <- rep(NA_real_, n)
  bear_lvl_out <- rep(NA_real_, n)
  choch_lvl_out <- rep(NA_real_, n)
  choch_typ_out <- rep("no_choch", n)
  bos_typ_out <- rep("no_bos", n)
  sweep_out <- rep(NA_character_, n)
  trend_state_out <- rep(NA_character_, n)
  prior_trend_out <- rep(NA_character_, n)

  # ---- inputs ---------------------------------------------------------------
  hi <- dt$high
  lo <- dt$low
  cl <- dt$close
  sh <- dt$swing_high
  sl <- dt$swing_low
  gp <- dt$sw_gap
  stc <- as.character(dt$sw_structure)

  vol_thresh <- roll::roll_quantile(
    dt$volatility,
    width = vol_window,
    p = choch_quant,
    min_obs = vol_min_obs
  )

  # ---- running state --------------------------------------------------------
  last_sh <- NA_real_ # latest swing high seen   (shown as prev_sh)
  last_sl <- NA_real_ # latest swing low seen    (shown as prev_sl)
  active_sh <- NA_real_ # swing high still waiting to be broken
  active_sl <- NA_real_ # swing low still waiting to be broken
  range_hi <- NA_real_
  range_lo <- NA_real_
  trend_state <- NA_character_
  prior_trend <- NA_character_
  range_swings <- 0L # new swings since the last break

  # memory for the range rule (rule 2b and 2c)
  pos_hist <- numeric(0) # earlier "up" moves of swing highs (HH)
  neg_hist <- numeric(0) # earlier "down" moves of swing lows (LL)
  recent_quiet <- logical(0) # was each of the last swings quiet?
  recent_struct <- character(0) # HH / LH / LL / HL of the last swings
  range_ok <- FALSE # TRUE when the last 3 swings are quiet AND mixed

  for (i in seq_len(n)) {
    vt <- vol_thresh[i]
    brk_lvl <- NA_real_ # level broken on this bar (if any)

    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    # 1. New swings (rule 7)
    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    new_swing <- FALSE
    in_range <- !is.na(trend_state) && trend_state == "range"

    if (!is.na(sh[i])) {
      last_sh <- sh[i]
      active_sh <- sh[i]
      new_swing <- TRUE
      if (in_range && !is.na(range_hi) && sh[i] > range_hi) {
        range_hi <- sh[i]
      }
    }
    if (!is.na(sl[i])) {
      last_sl <- sl[i]
      active_sl <- sl[i]
      new_swing <- TRUE
      if (in_range && !is.na(range_lo) && sl[i] < range_lo) {
        range_lo <- sl[i]
      }
    }
    if (new_swing && !in_range) {
      range_swings <- range_swings + 1L
    }

    # Remember how big this swing's step was (rule 2b and 2c).
    # The limits use only EARLIER swings, so nothing looks ahead.
    if (new_swing) {
      is_high <- !is.na(sh[i])
      g <- gp[i]

      q_pos <- NA_real_
      q_neg <- NA_real_
      if (length(pos_hist) >= sw_min_obs) {
        q_pos <- stats::quantile(pos_hist, probs = sw_quant_bot, names = FALSE, type = 7)
      }
      if (length(neg_hist) >= sw_min_obs) {
        q_neg <- stats::quantile(neg_hist, probs = sw_quant_top, names = FALSE, type = 7)
      }
      quiet_now <- !is.na(g) && !is.na(q_pos) && !is.na(q_neg) && g > q_neg && g < q_pos

      recent_quiet <- utils::tail(c(recent_quiet, quiet_now), 3L)
      recent_struct <- utils::tail(c(recent_struct, stc[i]), 3L)

      if (!is.na(g)) {
        if (is_high && g > 0) {
          pos_hist <- c(pos_hist, g)
        } else if (!is_high && g < 0) {
          neg_hist <- c(neg_hist, g)
        }
      }

      range_ok <- length(recent_quiet) == 3L &&
        all(recent_quiet) &&
        !anyNA(recent_struct) &&
        !all(recent_struct %in% c("HH", "HL")) &&
        !all(recent_struct %in% c("LL", "LH"))
    }

    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    # 2. Snapshot of what is being watched (before any break on this bar)
    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    prev_sh_out[i] <- last_sh
    prev_sl_out[i] <- last_sl
    if (in_range) {
      bull_lvl_out[i] <- range_hi
      bear_lvl_out[i] <- range_lo
    } else {
      bull_lvl_out[i] <- active_sh
      bear_lvl_out[i] <- active_sl
    }

    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    # 3. Liquidity sweep (wick past the last swing, close back inside)
    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    if (!is.na(last_sh) && hi[i] > last_sh && cl[i] < last_sh) {
      sweep_out[i] <- "bull_liq_sweep"
    } else if (!is.na(last_sl) && lo[i] < last_sl && cl[i] > last_sl) {
      sweep_out[i] <- "bear_liq_sweep"
    }

    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    # 4. Breaks, trend changes and range start (needs a valid vol_thresh)
    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    if (!is.na(vt)) {
      if (is.na(trend_state)) {
        # ---- no trend yet: wait for the first real break (rule 1) ----------
        if (!is.na(active_sh) && !is.na(active_sl)) {
          if (cl[i] > active_sh && log(cl[i] / active_sh) * 100 > vt) {
            brk_lvl <- active_sh
            trend_state <- "bullish"
            prior_trend <- "bullish"
            range_swings <- 0L
            active_sh <- NA_real_
          } else if (cl[i] < active_sl && log(cl[i] / active_sl) * 100 < -vt) {
            brk_lvl <- active_sl
            trend_state <- "bearish"
            prior_trend <- "bearish"
            range_swings <- 0L
            active_sl <- NA_real_
          } else if (range_swings >= MIN_RANGE_SWINGS && range_ok) {
            trend_state <- "range"
            range_hi <- active_sh
            range_lo <- active_sl
            range_swings <- 0L
          }
        }
      } else if (trend_state == "bullish") {
        if (!is.na(active_sh) && cl[i] > active_sh && log(cl[i] / active_sh) * 100 > vt) {
          bos_typ_out[i] <- "bull_bos"
          brk_lvl <- active_sh
          prior_trend <- "bullish"
          range_swings <- 0L
          active_sh <- NA_real_
        } else if (!is.na(active_sl) && cl[i] < active_sl && log(cl[i] / active_sl) * 100 < -vt) {
          choch_typ_out[i] <- "bear_choch"
          brk_lvl <- active_sl
          trend_state <- "bearish"
          prior_trend <- "bearish"
          range_swings <- 0L
          active_sl <- NA_real_
        }
        if (trend_state == "bullish" && range_swings >= MIN_RANGE_SWINGS && range_ok &&
              !is.na(active_sh) && !is.na(active_sl)) {
          prior_trend <- "bullish"
          trend_state <- "range"
          range_hi <- active_sh
          range_lo <- active_sl
          range_swings <- 0L
        }
      } else if (trend_state == "bearish") {
        if (!is.na(active_sl) && cl[i] < active_sl && log(cl[i] / active_sl) * 100 < -vt) {
          bos_typ_out[i] <- "bear_bos"
          brk_lvl <- active_sl
          prior_trend <- "bearish"
          range_swings <- 0L
          active_sl <- NA_real_
        } else if (!is.na(active_sh) && cl[i] > active_sh && log(cl[i] / active_sh) * 100 > vt) {
          choch_typ_out[i] <- "bull_choch"
          brk_lvl <- active_sh
          trend_state <- "bullish"
          prior_trend <- "bullish"
          range_swings <- 0L
          active_sh <- NA_real_
        }
        if (trend_state == "bearish" && range_swings >= MIN_RANGE_SWINGS && range_ok &&
              !is.na(active_sh) && !is.na(active_sl)) {
          prior_trend <- "bearish"
          trend_state <- "range"
          range_hi <- active_sh
          range_lo <- active_sl
          range_swings <- 0L
        }
      } else if (trend_state == "range") {
        # ---- range breakout (rules 3, 5, 6) --------------------------------
        if (!is.na(range_hi) && cl[i] > range_hi && log(cl[i] / range_hi) * 100 > vt) {
          if (!is.na(prior_trend)) {
            if (prior_trend == "bullish") {
              bos_typ_out[i] <- "bull_range_bos"
            } else {
              choch_typ_out[i] <- "bull_range_choch"
            }
          }
          brk_lvl <- range_hi
          trend_state <- "bullish"
          prior_trend <- "bullish"
          active_sh <- NA_real_
          active_sl <- NA_real_
          range_hi <- NA_real_
          range_lo <- NA_real_
          range_swings <- 0L
        } else if (!is.na(range_lo) && cl[i] < range_lo && log(cl[i] / range_lo) * 100 < -vt) {
          if (!is.na(prior_trend)) {
            if (prior_trend == "bearish") {
              bos_typ_out[i] <- "bear_range_bos"
            } else {
              choch_typ_out[i] <- "bear_range_choch"
            }
          }
          brk_lvl <- range_lo
          trend_state <- "bearish"
          prior_trend <- "bearish"
          active_sh <- NA_real_
          active_sl <- NA_real_
          range_hi <- NA_real_
          range_lo <- NA_real_
          range_swings <- 0L
        }
      }
    }

    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    # 5. choch_level: the level broken on this bar, otherwise the
    #    reversal-side level for the current trend_state
    # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
    if (!is.na(brk_lvl)) {
      choch_lvl_out[i] <- brk_lvl
    } else if (!is.na(trend_state) && trend_state == "range") {
      choch_lvl_out[i] <- if (!is.na(range_hi)) range_hi else range_lo
    } else if (!is.na(trend_state) && trend_state == "bullish") {
      choch_lvl_out[i] <- active_sl
    } else if (!is.na(trend_state) && trend_state == "bearish") {
      choch_lvl_out[i] <- active_sh
    } else {
      choch_lvl_out[i] <- if (!is.na(active_sh)) active_sh else active_sl
    }

    trend_state_out[i] <- trend_state
    prior_trend_out[i] <- prior_trend
  }

  list(
    prev_sh = prev_sh_out,
    prev_sl = prev_sl_out,
    bull_level = bull_lvl_out,
    bear_level = bear_lvl_out,
    choch_level = choch_lvl_out,
    choch_type = choch_typ_out,
    bos_type = bos_typ_out,
    sweep_type = sweep_out,
    trend_state = trend_state_out,
    prior_trend = prior_trend_out
  )
}
