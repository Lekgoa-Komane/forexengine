track_trend_with_range <- function(dt, choch_quant, vol_window, vol_min_obs) {
  n <- nrow(dt)
  trend_state_out <- rep(NA_character_, n)
  prior_trend_out <- rep(NA_character_, n)
  bos_type_out <- rep("no_bos", n)
  choch_type_out <- rep("no_choch", n)

  cl <- dt$close
  sh <- dt$swing_high
  sl <- dt$swing_low
  vol <- dt$volatility

  vol_thresh <- roll::roll_quantile(
    vol,
    width = vol_window,
    p = choch_quant,
    min_obs = vol_min_obs
  )

  active_sh <- NA_real_
  active_sl <- NA_real_
  range_hi <- NA_real_
  range_lo <- NA_real_
  trend_state <- NA_character_
  prior_trend <- NA_character_
  swing_count <- 0L
  range_swings <- 0L

  for (i in seq_len(n)) {
    new_swing <- FALSE
    if (!is.na(sh[i])) {
      active_sh <- sh[i]
      new_swing <- TRUE
      if (!is.na(trend_state) && trend_state == "range" && !is.na(range_hi) && sh[i] > range_hi) {
        range_hi <- sh[i]
      }
    }
    if (!is.na(sl[i])) {
      active_sl <- sl[i]
      new_swing <- TRUE
      if (!is.na(trend_state) && trend_state == "range" && !is.na(range_lo) && sl[i] < range_lo) {
        range_lo <- sl[i]
      }
    }

    if (new_swing) {
      swing_count <- swing_count + 1L
      if (is.na(trend_state) || trend_state %in% c("bullish", "bearish")) {
        range_swings <- range_swings + 1L
      }
    }

    if (is.na(trend_state) && !is.na(active_sh) && !is.na(active_sl) && !is.na(vol_thresh[i])) {
      if (cl[i] > active_sh) {
        move <- log(cl[i] / active_sh) * 100
        if (move > vol_thresh[i]) {
          trend_state <- "bullish"
          prior_trend <- "bullish"
          range_swings <- 0L
          active_sh <- NA_real_
        }
      } else if (cl[i] < active_sl) {
        move <- log(cl[i] / active_sl) * 100
        if (move < -vol_thresh[i]) {
          trend_state <- "bearish"
          prior_trend <- "bearish"
          range_swings <- 0L
          active_sl <- NA_real_
        }
      }

      if (is.na(trend_state) && swing_count >= 4L && range_swings >= 4L) {
        trend_state <- "range"
        range_hi <- active_sh
        range_lo <- active_sl
        range_swings <- 0L
      }
    } else if (!is.na(trend_state) && !is.na(vol_thresh[i])) {
      if (trend_state == "bullish") {
        if (!is.na(active_sh) && cl[i] > active_sh) {
          move <- log(cl[i] / active_sh) * 100
          if (move > vol_thresh[i]) {
            bos_type_out[i] <- "bull_bos"
            prior_trend <- "bullish"
            range_swings <- 0L
            active_sh <- NA_real_
          }
        } else if (!is.na(active_sl) && cl[i] < active_sl) {
          move <- log(cl[i] / active_sl) * 100
          if (move < -vol_thresh[i]) {
            choch_type_out[i] <- "bear_choch"
            trend_state <- "bearish"
            prior_trend <- "bearish"
            range_swings <- 0L
            active_sl <- NA_real_
          }
        }

        if (trend_state == "bullish" && range_swings >= 4L && !is.na(active_sh) && !is.na(active_sl)) {
          prior_trend <- "bullish"
          trend_state <- "range"
          range_hi <- active_sh
          range_lo <- active_sl
          range_swings <- 0L
        }
      } else if (trend_state == "bearish") {
        if (!is.na(active_sl) && cl[i] < active_sl) {
          move <- log(cl[i] / active_sl) * 100
          if (move < -vol_thresh[i]) {
            bos_type_out[i] <- "bear_bos"
            prior_trend <- "bearish"
            range_swings <- 0L
            active_sl <- NA_real_
          }
        } else if (!is.na(active_sh) && cl[i] > active_sh) {
          move <- log(cl[i] / active_sh) * 100
          if (move > vol_thresh[i]) {
            choch_type_out[i] <- "bull_choch"
            trend_state <- "bullish"
            prior_trend <- "bullish"
            range_swings <- 0L
            active_sh <- NA_real_
          }
        }

        if (trend_state == "bearish" && range_swings >= 4L && !is.na(active_sh) && !is.na(active_sl)) {
          prior_trend <- "bearish"
          trend_state <- "range"
          range_hi <- active_sh
          range_lo <- active_sl
          range_swings <- 0L
        }
      } else if (trend_state == "range") {
        if (!is.na(range_hi) && cl[i] > range_hi) {
          move <- log(cl[i] / range_hi) * 100
          if (move > vol_thresh[i]) {
            if (!is.na(prior_trend) && prior_trend == "bullish") {
              bos_type_out[i] <- "bull_range_bos"
            } else {
              choch_type_out[i] <- "bull_range_choch"
            }
            trend_state <- "bullish"
            prior_trend <- "bullish"
            active_sh <- NA_real_
            range_hi <- NA_real_
            range_lo <- NA_real_
          }
        } else if (!is.na(range_lo) && cl[i] < range_lo) {
          move <- log(cl[i] / range_lo) * 100
          if (move < -vol_thresh[i]) {
            if (!is.na(prior_trend) && prior_trend == "bearish") {
              bos_type_out[i] <- "bear_range_bos"
            } else {
              choch_type_out[i] <- "bear_range_choch"
            }
            trend_state <- "bearish"
            prior_trend <- "bearish"
            active_sl <- NA_real_
            range_hi <- NA_real_
            range_lo <- NA_real_
          }
        }
      }
    }

    trend_state_out[i] <- trend_state
    prior_trend_out[i] <- prior_trend
  }

  list(
    trend_state = trend_state_out,
    prior_trend = prior_trend_out,
    bos_type = bos_type_out,
    choch_type = choch_type_out
  )
}