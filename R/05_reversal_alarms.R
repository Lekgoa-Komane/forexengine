# find_h1_zone_swings -----------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Reversal Watch, Step 1: THE STARTING LIST
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Suggested place: a new file in R/  (for example R/21_reversal_alarms.R).
# This helper is NOT connected to compute_reversal_watch() yet, so nothing
# that exists today changes.

#' Find H1 swings that sit inside a valid weekly or daily zone
#'
#' Every confirmed H1 swing becomes one alarm row if its price is inside a
#' weekly or daily zone that was alive at the swing time.
#'   * swing high -> bearish zone (bear_fvg, bear_ob)
#'   * swing low  -> bullish zone (bull_fvg, bull_ob)
#' A swing that sits in several zones stays ONE row, with all zones listed.
#' `zone_alive_until` is the time the LAST of those zones breaks (the alarm
#' lives while at least one of its zones is still alive).
#'
#' Nothing from the future is used: the swing is known from `confirm_time`
#' (the H1 confirmation bar), and the zone only has to be alive at the real
#' swing time.
#'
#' @param h1_data H1 table with: ticker, asset_class, date_time (the
#'   confirmation bar), h1_swing_high, h1_swing_low, h1_swing_time (the real
#'   swing time).
#' @param zones Zone table with: ticker, asset_class, zone_timeframe,
#'   zone_type, zone_bot, zone_top, formed_at, invalidated_at.
#'
#' @return A data.table with one row per alarm: ticker, asset_class,
#'   swing_time, confirm_time, swing_type, swing_price, zone_timeframes,
#'   zone_types, zone_bot, zone_top, zone_alive_until, confluence.
#'
#' @import data.table
#' @noRd
find_h1_zone_swings <- function(h1_data, zones) {
  required_h1 <- c(
    "ticker",
    "asset_class",
    "date_time",
    "h1_swing_high",
    "h1_swing_low",
    "h1_swing_time"
  )
  required_zones <- c(
    "ticker",
    "asset_class",
    "zone_timeframe",
    "zone_type",
    "zone_bot",
    "zone_top",
    "formed_at",
    "invalidated_at"
  )
  stopifnot(
    all(required_h1 %in% names(h1_data)),
    all(required_zones %in% names(zones))
  )

  alarm_cols <- c(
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
  )

  empty <- data.table::data.table(
    ticker = character(),
    asset_class = character(),
    swing_time = as.POSIXct(character(), tz = "UTC"),
    confirm_time = as.POSIXct(character(), tz = "UTC"),
    swing_type = character(),
    swing_price = numeric(),
    zone_timeframes = character(),
    zone_types = character(),
    zone_bot = numeric(),
    zone_top = numeric(),
    zone_alive_until = as.POSIXct(character(), tz = "UTC"),
    confluence = character()
  )

  # 1. All confirmed H1 swings (the swing columns are filled on the
  #    confirmation bar only)
  swings <- data.table::rbindlist(
    list(
      h1_data[
        !is.na(h1_swing_high),
        .(
          ticker,
          asset_class,
          swing_time = h1_swing_time,
          confirm_time = date_time,
          swing_type = "high",
          swing_price = h1_swing_high
        )
      ],
      h1_data[
        !is.na(h1_swing_low),
        .(
          ticker,
          asset_class,
          swing_time = h1_swing_time,
          confirm_time = date_time,
          swing_type = "low",
          swing_price = h1_swing_low
        )
      ]
    ),
    use.names = TRUE
  )

  if (nrow(swings) == 0L || nrow(zones) == 0L) {
    return(empty)
  }

  # 2. Zones that were alive at the real swing time
  # (zone_end is a plain copy of invalidated_at, so the break time stays
  # available after the join)
  zones <- data.table::copy(zones)
  zones[, zone_end := invalidated_at]

  matches <- zones[
    swings,
    on = .(
      ticker,
      asset_class,
      formed_at <= swing_time,
      invalidated_at > swing_time
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      confirm_time = i.confirm_time,
      swing_type = i.swing_type,
      swing_price = i.swing_price,
      zone_timeframe = x.zone_timeframe,
      zone_type = x.zone_type,
      zone_bot = x.zone_bot,
      zone_top = x.zone_top,
      zone_end = x.zone_end
    ),
    nomatch = 0L
  ]

  # 3. Price inside the zone, and the right direction
  matches <- matches[swing_price >= zone_bot & swing_price <= zone_top]
  matches <- matches[
    (swing_type == "high" & zone_type %in% c("bear_fvg", "bear_ob")) |
      (swing_type == "low" & zone_type %in% c("bull_fvg", "bull_ob"))
  ]

  if (nrow(matches) == 0L) {
    return(empty)
  }

  # 4. One row per swing, all its zones listed
  alarms <- matches[,
    {
      zu <- unique(.SD[, .(zone_timeframe, zone_type)])
      zu <- zu[order(match(zone_timeframe, c("weekly", "daily")), zone_type)]
      list(
        confirm_time = confirm_time[1],
        swing_price = swing_price[1],
        zone_timeframes = paste(unique(zu$zone_timeframe), collapse = ", "),
        zone_types = paste(unique(zu$zone_type), collapse = ", "),
        zone_bot = min(zone_bot),
        zone_top = max(zone_top),
        zone_alive_until = max(zone_end),
        confluence = paste0(
          zu$zone_timeframe,
          "(",
          zu$zone_type,
          ")",
          collapse = ", "
        )
      )
    },
    by = .(ticker, asset_class, swing_time, swing_type)
  ]

  data.table::setcolorder(alarms, alarm_cols)
  data.table::setorder(alarms, ticker, swing_time, swing_type)
  alarms[]
}

# find_aggressive_close ---------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Reversal Watch, Step 3: THE AGGRESSIVE CLOSE
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Suggested place: the same new file as find_h1_zone_swings()
# (for example R/21_reversal_alarms.R). Not connected to
# compute_reversal_watch() yet.

#' Add the aggressive close to each alarm
#'
#' The aggressive close is the FIRST H1 close beyond the far edge of the zone:
#'   * swing high -> first close BELOW the zone bottom
#'   * swing low  -> first close ABOVE the zone top
#' A close exactly on the edge does not count.
#'
#' Counting starts on the swing bar itself (that bar's close counts) and stops
#' when the alarm ends, which is when the last of its zones breaks
#' (`zone_alive_until`). The bar that breaks the zone does not count.
#'
#' @param alarms Table from `find_h1_zone_swings()`.
#' @param h1_data H1 table with: ticker, asset_class, date_time, close.
#'
#' @return `alarms` with two new columns: `aggressive_close_time` and
#'   `aggressive_close_price` (NA when there is no aggressive close).
#'
#' @import data.table
#' @noRd
find_aggressive_close <- function(alarms, h1_data) {
  required_alarms <- c(
    "ticker",
    "asset_class",
    "swing_time",
    "swing_type",
    "zone_bot",
    "zone_top",
    "zone_alive_until"
  )
  required_h1 <- c("ticker", "asset_class", "date_time", "close")
  stopifnot(
    all(required_alarms %in% names(alarms)),
    all(required_h1 %in% names(h1_data))
  )

  out <- data.table::copy(alarms)

  if (nrow(out) == 0L) {
    out[, `:=`(
      aggressive_close_time = as.POSIXct(character(), tz = "UTC"),
      aggressive_close_price = numeric()
    )]
    return(out[])
  }

  out[, `:=`(
    aggressive_close_time = as.POSIXct(NA_character_, tz = "UTC"),
    aggressive_close_price = NA_real_
  )]

  # H1 bars, with copies of time and close that survive the join
  bars <- h1_data[, .(
    ticker,
    asset_class,
    date_time,
    close,
    bar_time = date_time,
    bar_close = close
  )]
  data.table::setorder(bars, ticker, asset_class, date_time)

  highs <- out[
    swing_type == "high",
    .(ticker, asset_class, swing_time, swing_type, zone_bot, zone_alive_until)
  ]
  lows <- out[
    swing_type == "low",
    .(ticker, asset_class, swing_time, swing_type, zone_top, zone_alive_until)
  ]

  # First close below the zone bottom (swing high), from the swing bar until
  # the alarm ends
  hit_high <- bars[
    highs,
    on = .(
      ticker,
      asset_class,
      date_time >= swing_time,
      date_time < zone_alive_until,
      close < zone_bot
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      swing_type = i.swing_type,
      aggressive_close_time = x.bar_time,
      aggressive_close_price = x.bar_close
    ),
    mult = "first"
  ]

  # First close above the zone top (swing low)
  hit_low <- bars[
    lows,
    on = .(
      ticker,
      asset_class,
      date_time >= swing_time,
      date_time < zone_alive_until,
      close > zone_top
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      swing_type = i.swing_type,
      aggressive_close_time = x.bar_time,
      aggressive_close_price = x.bar_close
    ),
    mult = "first"
  ]

  hits <- data.table::rbindlist(list(hit_high, hit_low), use.names = TRUE)

  out[
    hits,
    on = .(ticker, asset_class, swing_time, swing_type),
    `:=`(
      aggressive_close_time = i.aggressive_close_time,
      aggressive_close_price = i.aggressive_close_price
    )
  ]

  out[]
}

# find_choch_event --------------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Reversal Watch, Step 4: THE CHoCH AND THE READY TIME
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Suggested place: the same file as find_h1_zone_swings() and
# find_aggressive_close() (for example R/21_reversal_alarms.R).
# Not connected to compute_reversal_watch() yet.

#' Add the CHoCH event and the ready time to each alarm
#'
#' For an alarm that already has an aggressive close, find the FIRST H1 event
#' in the warning direction:
#'   * swing high -> bearish event: `bear_choch` or `bear_range_bos`
#'   * swing low  -> bullish event: `bull_choch` or `bull_range_bos`
#' The event must come on or after the aggressive close bar (the same candle
#' counts) and before the alarm ends (`zone_alive_until`). A normal BOS is not
#' an event.
#'
#' The ready time is the latest of the confirmation and the event. The
#' aggressive close can never be later than the event, so it is already
#' covered.
#'
#' @param alarms Table from `find_aggressive_close()`.
#' @param h1_data H1 table with: ticker, asset_class, date_time,
#'   h1_choch_type, h1_bos_type, h1_choch_level.
#'
#' @return `alarms` with four new columns: `choch_time`, `choch_price`
#'   (the level that was broken), `choch_type` (the event type) and
#'   `ready_time`. All are NA when there is no event.
#'
#' @import data.table
#' @noRd
find_choch_event <- function(alarms, h1_data) {
  required_alarms <- c(
    "ticker",
    "asset_class",
    "swing_time",
    "swing_type",
    "confirm_time",
    "aggressive_close_time",
    "zone_alive_until"
  )
  required_h1 <- c(
    "ticker",
    "asset_class",
    "date_time",
    "h1_choch_type",
    "h1_bos_type",
    "h1_choch_level"
  )
  stopifnot(
    all(required_alarms %in% names(alarms)),
    all(required_h1 %in% names(h1_data))
  )

  out <- data.table::copy(alarms)

  if (nrow(out) == 0L) {
    out[, `:=`(
      choch_time = as.POSIXct(character(), tz = "UTC"),
      choch_price = numeric(),
      choch_type = character(),
      ready_time = as.POSIXct(character(), tz = "UTC")
    )]
    return(out[])
  }

  out[, `:=`(
    choch_time = as.POSIXct(NA_character_, tz = "UTC"),
    choch_price = NA_real_,
    choch_type = NA_character_,
    ready_time = as.POSIXct(NA_character_, tz = "UTC")
  )]

  # 1. All H1 events: CHoCH, and range breakouts (they are labelled "range
  #    BOS" by the H1 logic). The broken level sits in h1_choch_level.
  events <- data.table::rbindlist(
    list(
      h1_data[
        h1_choch_type %in%
          c("bull_choch", "bear_choch") &
          !is.na(h1_choch_level),
        .(
          ticker,
          asset_class,
          event_time = date_time,
          ev_time = date_time,
          ev_price = h1_choch_level,
          ev_type = h1_choch_type
        )
      ],
      h1_data[
        h1_bos_type %in%
          c("bull_range_bos", "bear_range_bos") &
          !is.na(h1_choch_level),
        .(
          ticker,
          asset_class,
          event_time = date_time,
          ev_time = date_time,
          ev_price = h1_choch_level,
          ev_type = h1_bos_type
        )
      ]
    ),
    use.names = TRUE
  )
  events[, ev_dir := ifelse(grepl("^bull", ev_type), "bullish", "bearish")]
  data.table::setorder(events, ticker, asset_class, event_time)

  # 2. Only alarms that already have an aggressive close can have an event
  pending <- out[!is.na(aggressive_close_time)]

  highs <- pending[
    swing_type == "high",
    .(
      ticker,
      asset_class,
      swing_time,
      swing_type,
      aggressive_close_time,
      zone_alive_until
    )
  ]
  lows <- pending[
    swing_type == "low",
    .(
      ticker,
      asset_class,
      swing_time,
      swing_type,
      aggressive_close_time,
      zone_alive_until
    )
  ]

  # 3. First event in the warning direction, from the aggressive close bar
  #    until the alarm ends
  hit_high <- events[ev_dir == "bearish"][
    highs,
    on = .(
      ticker,
      asset_class,
      event_time >= aggressive_close_time,
      event_time < zone_alive_until
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      swing_type = i.swing_type,
      choch_time = x.ev_time,
      choch_price = x.ev_price,
      choch_type = x.ev_type
    ),
    mult = "first"
  ]

  hit_low <- events[ev_dir == "bullish"][
    lows,
    on = .(
      ticker,
      asset_class,
      event_time >= aggressive_close_time,
      event_time < zone_alive_until
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      swing_type = i.swing_type,
      choch_time = x.ev_time,
      choch_price = x.ev_price,
      choch_type = x.ev_type
    ),
    mult = "first"
  ]

  hits <- data.table::rbindlist(list(hit_high, hit_low), use.names = TRUE)

  out[
    hits,
    on = .(ticker, asset_class, swing_time, swing_type),
    `:=`(
      choch_time = i.choch_time,
      choch_price = i.choch_price,
      choch_type = i.choch_type
    )
  ]

  # 4. Ready = the latest of the confirmation and the event
  out[!is.na(choch_time), ready_time := pmax(confirm_time, choch_time)]

  out[]
}

# alarm_results -----------------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Reversal Watch, Step 5: THE RESULT TAGS AND THE MISSED SWINGS
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Suggested place: the same file as the other alarm helpers
# (for example R/21_reversal_alarms.R). Not connected to
# compute_reversal_watch() yet.

# ---- Shared preparation (used by both functions below) ------------------------

#' Period tables for one timeframe (weekly or daily)
#'
#' @param period_data The weekly or daily table. It needs: ticker, asset_class,
#'   date_time, `<tf>_swing_high`, `<tf>_swing_low`, `<tf>_swing_time`.
#' @param h1_data H1 table with: ticker, asset_class, h1_swing_high,
#'   h1_swing_low, h1_swing_time.
#' @param tf "weekly" or "daily".
#' @param lookback Bars needed to confirm a swing (13 weekly, 21 daily).
#'
#' @return A list with three tables:
#'   * periods: every weekly (daily) bar with its end and its decision time
#'     (the bar `lookback` bars later, NA when that bar does not exist yet)
#'   * swing_periods: the periods that became a swing, with price and the
#'     confirmation time
#'   * extremes: for each period and swing type, the H1 swing that is the
#'     highest (swing high) or lowest (swing low) inside it
#' @noRd
period_tables <- function(period_data, h1_data, tf, lookback) {
  sh <- paste0(tf, "_swing_high")
  sl <- paste0(tf, "_swing_low")
  st <- paste0(tf, "_swing_time")

  # A weekly bar covers Monday 00:00 to Friday 23:59, a daily bar the day
  period_secs <- if (tf == "weekly") {
    4 * 86400 + 23 * 3600 + 59 * 60
  } else {
    23 * 3600 + 59 * 60
  }

  periods <- period_data[, .(
    ticker,
    asset_class,
    period_start = date_time,
    ps = date_time
  )]
  data.table::setorder(periods, ticker, asset_class, period_start)
  periods[,
    `:=`(
      period_end = period_start + period_secs,
      decision_time = data.table::shift(
        period_start,
        n = lookback,
        type = "lead"
      )
    ),
    by = .(ticker, asset_class)
  ]

  swing_periods <- data.table::rbindlist(
    list(
      period_data[
        !is.na(get(sh)),
        .(
          ticker,
          asset_class,
          ps = get(st),
          swing_type = "high",
          swing_price = get(sh),
          confirm_time = date_time
        )
      ],
      period_data[
        !is.na(get(sl)),
        .(
          ticker,
          asset_class,
          ps = get(st),
          swing_type = "low",
          swing_price = get(sl),
          confirm_time = date_time
        )
      ]
    ),
    use.names = TRUE
  )

  # All H1 swings, placed in the period they happened in
  h1_sw <- data.table::rbindlist(
    list(
      h1_data[
        !is.na(h1_swing_high),
        .(
          ticker,
          asset_class,
          swing_time = h1_swing_time,
          swing_type = "high",
          price = h1_swing_high
        )
      ],
      h1_data[
        !is.na(h1_swing_low),
        .(
          ticker,
          asset_class,
          swing_time = h1_swing_time,
          swing_type = "low",
          price = h1_swing_low
        )
      ]
    ),
    use.names = TRUE
  )

  empty_extremes <- data.table::data.table(
    ticker = character(),
    asset_class = character(),
    ps = as.POSIXct(character(), tz = "UTC"),
    swing_type = character(),
    extreme_time = as.POSIXct(character(), tz = "UTC"),
    extreme_price = numeric()
  )

  if (nrow(h1_sw) == 0L) {
    return(list(
      periods = periods,
      swing_periods = swing_periods,
      extremes = empty_extremes
    ))
  }

  h1_sw <- periods[
    h1_sw,
    on = .(
      ticker,
      asset_class,
      period_start <= swing_time,
      period_end >= swing_time
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      swing_type = i.swing_type,
      price = i.price,
      ps = x.ps
    ),
    nomatch = 0L
  ]

  if (nrow(h1_sw) == 0L) {
    return(list(
      periods = periods,
      swing_periods = swing_periods,
      extremes = empty_extremes
    ))
  }

  extremes <- h1_sw[,
    {
      idx <- if (swing_type[1] == "high") which.max(price) else which.min(price)
      list(extreme_time = swing_time[idx], extreme_price = price[idx])
    },
    by = .(ticker, asset_class, ps, swing_type)
  ]

  list(periods = periods, swing_periods = swing_periods, extremes = extremes)
}

# ---- Result tags ----------------------------------------------------------------

#' Tag each alarm: did it become a weekly (daily) swing?
#'
#' The result is decided only after the swing period is confirmed
#' (`lookback` bars later):
#'   * "not yet known": that bar does not exist yet
#'   * "no": the period did not become a swing of the same kind, or it did but
#'     a different H1 swing was its highest (lowest)
#'   * "yes": the period became a swing and this alarm is its highest H1 swing
#'     high (lowest H1 swing low)
#' NA means the alarm sits outside every period (for example a weekend bar).
#'
#' @param alarms Table with: ticker, asset_class, swing_time, swing_type.
#' @param h1_data H1 table (see `period_tables()`).
#' @param period_data The weekly or daily table (see `period_tables()`).
#' @param tf "weekly" or "daily".
#' @param lookback Bars needed to confirm a swing (13 weekly, 21 daily).
#'
#' @return `alarms` with two new columns, `<tf>_result` and
#'   `<tf>_result_date` (the time the result was decided, NA while not yet
#'   known).
#'
#' @import data.table
#' @noRd
tag_alarm_results <- function(alarms, h1_data, period_data, tf, lookback) {
  stopifnot(length(tf) == 1L, tf %in% c("weekly", "daily"))

  required_alarms <- c("ticker", "asset_class", "swing_time", "swing_type")
  required_h1 <- c(
    "ticker",
    "asset_class",
    "h1_swing_high",
    "h1_swing_low",
    "h1_swing_time"
  )
  required_period <- c(
    "ticker",
    "asset_class",
    "date_time",
    paste0(tf, c("_swing_high", "_swing_low", "_swing_time"))
  )
  stopifnot(
    all(required_alarms %in% names(alarms)),
    all(required_h1 %in% names(h1_data)),
    all(required_period %in% names(period_data))
  )

  res_col <- paste0(tf, "_result")
  date_col <- paste0(tf, "_result_date")

  out <- data.table::copy(alarms)

  if (nrow(out) == 0L) {
    out[, (res_col) := character()]
    out[, (date_col) := as.POSIXct(character(), tz = "UTC")]
    return(out[])
  }

  tabs <- period_tables(period_data, h1_data, tf, lookback)
  periods <- tabs$periods
  swing_periods <- tabs$swing_periods
  extremes <- tabs$extremes

  # The period each alarm belongs to, and when that period is decided
  ap <- periods[
    out,
    on = .(
      ticker,
      asset_class,
      period_start <= swing_time,
      period_end >= swing_time
    ),
    .(
      ticker = i.ticker,
      asset_class = i.asset_class,
      swing_time = i.swing_time,
      swing_type = i.swing_type,
      ps = x.ps,
      decision_time = x.decision_time
    ),
    mult = "first"
  ]

  # Did that period become a swing of the same kind, and which H1 swing is
  # its extreme?
  ap[,
    `:=`(
      is_swing = NA,
      extreme_time = as.POSIXct(NA_character_, tz = "UTC")
    )
  ]
  ap[
    swing_periods,
    is_swing := TRUE,
    on = .(ticker, asset_class, ps, swing_type)
  ]
  ap[
    extremes,
    extreme_time := i.extreme_time,
    on = .(ticker, asset_class, ps, swing_type)
  ]

  ap[,
    result := data.table::fcase(
      is.na(ps),
      NA_character_,
      is.na(decision_time),
      "not yet known",
      is.na(is_swing),
      "no",
      swing_time == extreme_time,
      "yes",
      default = "no"
    )
  ]
  ap[, result_date := decision_time]
  ap[
    !(result %in% c("yes", "no")),
    result_date := as.POSIXct(NA_character_, tz = "UTC")
  ]

  out[
    ap,
    on = .(ticker, asset_class, swing_time, swing_type),
    `:=`(
      tag_tmp = i.result,
      tag_date_tmp = i.result_date
    )
  ]
  data.table::setnames(out, c("tag_tmp", "tag_date_tmp"), c(res_col, date_col))

  out[]
}

# ---- Missed swings --------------------------------------------------------------

#' Weekly (daily) swings that had no alarm
#'
#' For each confirmed weekly (daily) swing, the matching H1 swing is the
#' highest (lowest) H1 swing inside that period. If that H1 swing is not an
#' alarm, the swing was missed by the warning.
#'
#' @inheritParams tag_alarm_results
#'
#' @return A data.table, one row per missed swing: ticker, asset_class,
#'   timeframe, swing_time (the period start), swing_type, swing_price,
#'   h1_swing_time, h1_swing_price, confirm_time.
#'
#' @import data.table
#' @noRd
find_missed_swings <- function(alarms, h1_data, period_data, tf, lookback) {
  stopifnot(length(tf) == 1L, tf %in% c("weekly", "daily"))

  required_alarms <- c("ticker", "asset_class", "swing_time", "swing_type")
  required_h1 <- c(
    "ticker",
    "asset_class",
    "h1_swing_high",
    "h1_swing_low",
    "h1_swing_time"
  )
  required_period <- c(
    "ticker",
    "asset_class",
    "date_time",
    paste0(tf, c("_swing_high", "_swing_low", "_swing_time"))
  )
  stopifnot(
    all(required_alarms %in% names(alarms)),
    all(required_h1 %in% names(h1_data)),
    all(required_period %in% names(period_data))
  )

  empty <- data.table::data.table(
    ticker = character(),
    asset_class = character(),
    timeframe = character(),
    swing_time = as.POSIXct(character(), tz = "UTC"),
    swing_type = character(),
    swing_price = numeric(),
    h1_swing_time = as.POSIXct(character(), tz = "UTC"),
    h1_swing_price = numeric(),
    confirm_time = as.POSIXct(character(), tz = "UTC")
  )

  tabs <- period_tables(period_data, h1_data, tf, lookback)
  swing_periods <- tabs$swing_periods
  extremes <- tabs$extremes

  if (nrow(swing_periods) == 0L) {
    return(empty)
  }

  sp <- data.table::copy(swing_periods)
  sp[,
    `:=`(
      h1_swing_time = as.POSIXct(NA_character_, tz = "UTC"),
      h1_swing_price = NA_real_,
      has_alarm = NA
    )
  ]
  sp[
    extremes,
    `:=`(
      h1_swing_time = i.extreme_time,
      h1_swing_price = i.extreme_price
    ),
    on = .(ticker, asset_class, ps, swing_type)
  ]

  # An alarm exists for this swing if one has the same ticker, kind and H1
  # swing time
  alarm_keys <- unique(alarms[, .(
    ticker,
    asset_class,
    h1_swing_time = swing_time,
    swing_type,
    has_alarm = TRUE
  )])
  sp[
    alarm_keys,
    has_alarm := i.has_alarm,
    on = .(ticker, asset_class, h1_swing_time, swing_type)
  ]

  missed <- sp[is.na(has_alarm)]
  if (nrow(missed) == 0L) {
    return(empty)
  }

  missed[, timeframe := tf]
  missed <- missed[, .(
    ticker,
    asset_class,
    timeframe,
    swing_time = ps,
    swing_type,
    swing_price,
    h1_swing_time,
    h1_swing_price,
    confirm_time
  )]
  data.table::setorder(missed, ticker, swing_time, swing_type)
  missed[]
}

# compute_reversal_alarms -------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Reversal Watch: THE NEW FUNCTION THAT JOINS ALL STEPS
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Suggested place: the same file as the other alarm helpers
# (for example R/21_reversal_alarms.R).
#
# This is a NEW function next to compute_reversal_watch(). The old function is
# not touched, so you can run both and compare before anything switches over.

#' Seconds a weekly or daily bar covers (Monday 00:00 to Friday 23:59, or one
#' day)
#' @noRd
period_seconds <- function(tf) {
  if (tf == "weekly") {
    4 * 86400 + 23 * 3600 + 59 * 60
  } else {
    23 * 3600 + 59 * 60
  }
}

#' Zones from the weekly and daily registries
#'
#' Same zones as the old reversal watch: FVG and OB zones only. A zone that
#' never broke gets an end time far in the future.
#' @noRd
prepare_alarm_zones <- function(weekly_registry, daily_registry) {
  zone_types <- c("bull_fvg", "bear_fvg", "bull_ob", "bear_ob")

  pick <- function(registry, tf) {
    registry[
      type %in% zone_types,
      .(
        ticker,
        asset_class,
        zone_timeframe = tf,
        zone_type = type,
        zone_bot = type_zone_bot_value,
        zone_top = type_zone_top_value,
        formed_at,
        invalidated_at
      )
    ]
  }

  z <- data.table::rbindlist(
    list(pick(weekly_registry, "weekly"), pick(daily_registry, "daily")),
    use.names = TRUE
  )
  z[
    is.na(invalidated_at),
    invalidated_at := as.POSIXct("2099-01-01", tz = "UTC")
  ]
  z[]
}

#' Keep only the weekly (daily) bars that overlap the H1 history
#'
#' A bar that ends before the first H1 bar of its ticker cannot hold any H1
#' swing, so it is dropped. The bar that contains the first H1 bar is kept.
#' @noRd
restrict_to_h1_era <- function(period_data, h1_data, tf) {
  secs <- period_seconds(tf)
  h1_start <- h1_data[, .(h1_start = min(date_time)), by = ticker]

  out <- period_data[h1_start, on = "ticker", nomatch = 0L]
  out <- out[date_time + secs >= h1_start]
  out[, h1_start := NULL]
  data.table::setorder(out, ticker, date_time)
  out[]
}

#' Reversal alarms: H1 swings at weekly and daily zones, tracked as they happen
#'
#' Steps (see the design summary):
#'   1. every H1 swing inside a zone that was alive at the swing time
#'   2. the aggressive close beyond the far edge of the zone
#'   3. the first H1 CHoCH (or range breakout) in the warning direction, and
#'      the ready time
#'   4. result tags: did it become a weekly / daily swing?
#' plus a list of weekly and daily swings that had no alarm.
#'
#' @param weekly_smc List from `institutional_mapping()` for weekly data.
#' @param daily_smc List from `institutional_mapping()` for daily data.
#' @param h1_smc List from `institutional_mapping()` for H1 data.
#' @param weekly_lookback Weekly bars needed to confirm a swing.
#' @param daily_lookback Daily bars needed to confirm a swing.
#'
#' @return A list with:
#'   * alarms: one row per alarm
#'   * missed: weekly and daily swings that had no alarm
#'
#' @import data.table
#' @export
compute_reversal_alarms <- function(
  weekly_smc,
  daily_smc,
  h1_smc,
  weekly_lookback = 13L,
  daily_lookback = 21L
) {
  log_info("Starting reversal alarms computation")

  h1_data <- h1_smc$h1_data
  weekly_data <- restrict_to_h1_era(
    weekly_smc$weekly_data,
    h1_data,
    "weekly"
  )
  daily_data <- restrict_to_h1_era(daily_smc$daily_data, h1_data, "daily")

  zones <- prepare_alarm_zones(
    weekly_smc$weekly_registry,
    daily_smc$daily_registry
  )
  log_info(sprintf("Prepared %d weekly/daily zones", nrow(zones)))

  alarms <- find_h1_zone_swings(h1_data, zones)
  log_info(sprintf("Found %d H1 swings at zones", nrow(alarms)))

  alarms <- find_aggressive_close(alarms, h1_data)
  alarms <- find_choch_event(alarms, h1_data)
  alarms <- tag_alarm_results(
    alarms,
    h1_data,
    weekly_data,
    "weekly",
    weekly_lookback
  )
  alarms <- tag_alarm_results(
    alarms,
    h1_data,
    daily_data,
    "daily",
    daily_lookback
  )

  missed <- data.table::rbindlist(
    list(
      find_missed_swings(
        alarms,
        h1_data,
        weekly_data,
        "weekly",
        weekly_lookback
      ),
      find_missed_swings(alarms, h1_data, daily_data, "daily", daily_lookback)
    ),
    use.names = TRUE
  )

  # Alarms are H1 swings, so they are saved under the h1 timeframe
  alarms[, timeframe := "h1"]

  wanted <- c(
    "ticker",
    "asset_class",
    "timeframe",
    "swing_time",
    "confirm_time",
    "swing_type",
    "swing_price",
    "zone_timeframes",
    "zone_types",
    "zone_bot",
    "zone_top",
    "zone_alive_until",
    "confluence",
    "aggressive_close_time",
    "aggressive_close_price",
    "choch_time",
    "choch_price",
    "choch_type",
    "ready_time",
    "weekly_result",
    "weekly_result_date",
    "daily_result",
    "daily_result_date"
  )
  data.table::setcolorder(alarms, intersect(wanted, names(alarms)))

  log_info(sprintf(
    "Reversal alarms done: %d alarms, %d ready, %d missed swings",
    nrow(alarms),
    sum(!is.na(alarms$ready_time)),
    nrow(missed)
  ))

  list(alarms = alarms, missed = missed)
}

# to_bar_close ------------------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Registry times: move a time to the CLOSE of its bar
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Suggested place: the same file as period_seconds()
# (R/21_reversal_alarms.R), or any file in R/.
# period_seconds() is defined in compute_reversal_alarms.R.

#' Move times to the close of their bar
#'
#' Daily and weekly bars are stamped with their START. Something that happens
#' in a bar is only known when the bar closes:
#'   * h1, h4: already close times, unchanged
#'   * daily:  + 23:59
#'   * weekly: + 4 days 23:59 (Friday 23:59)
#'
#' @param x Times as POSIXct, or as seconds since 1970 (what the C++ returns).
#'   NA stays NA.
#' @param time_frame "h1", "h4", "daily" or "weekly".
#'
#' @return POSIXct in UTC.
#' @noRd
to_bar_close <- function(x, time_frame) {
  x <- as.POSIXct(x, tz = "UTC")

  if (time_frame %in% c("h1", "h4")) {
    x
  } else if (time_frame == "daily") {
    x + period_seconds("daily")
  } else {
    x + period_seconds("weekly")
  }
}
