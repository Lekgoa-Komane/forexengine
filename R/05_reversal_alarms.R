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
