# load_engine_config ------------------------------------------------------

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# LOAD ENGINE CONFIGURATION FILE
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

#' Load and validate the forexengine configuration
#'
#' Reads the forexengine YAML file, checks every section and every known
#' event, and returns the configuration as a list. Errors are caught early,
#' before the pipeline runs, so a typo in the file fails loudly here and not
#' silently inside the labels.
#'
#' @param engine_config_path Character string. Path to the engine
#'   configuration file. Defaults to
#'   `system.file("extdata", "engine_config.yml", package = "forexengine")`.
#'
#' @return A named list holding `known_events` (a data.table with columns
#'   `name`, `start`, `end`, `currencies`, `tickers`, `note`) plus the
#'   validated `paths`, `asset_classes`, `conversion`, `analysis`,
#'   `paper_trading`, `database`, and `pipeline` sub-configs.
#'
#' @importFrom fs file_exists
#' @importFrom yaml read_yaml
#' @importFrom data.table data.table rbindlist setorderv
#' @importFrom logger log_error log_info
#'
#' @examples
#' \dontrun{
#'   engine_config <- load_engine_config()
#'   engine_config$known_events
#' }
#'
#' @export

load_engine_config <- function(
  engine_config_path = system.file(
    "extdata",
    "engine_config.yml",
    package = "forexengine"
  )
) {
  stopifnot(is.character(engine_config_path), length(engine_config_path) == 1)

  if (!file_exists(engine_config_path)) {
    log_error(
      "Engine configuration file not found: {path}",
      path = engine_config_path
    )
    stop("Engine configuration file not found at: ", engine_config_path)
  }

  engine_config <- tryCatch(
    read_yaml(engine_config_path),
    error = function(e) {
      log_error(
        "Failed to parse engine configuration: {error}",
        error = e$message
      )
      stop("Failed to parse engine configuration file: ", e$message)
    }
  )

  # ------------------------------------------------------------------
  # Small internal helpers to keep validation DRY and messages uniform
  # ------------------------------------------------------------------
  .require_keys <- function(obj, keys, label) {
    missing <- setdiff(keys, names(obj))
    if (length(missing) > 0) {
      log_error(
        "Missing required {label} keys: {keys}",
        label = label,
        keys = paste(missing, collapse = ", ")
      )
      stop(sprintf(
        "%s section missing required keys: %s",
        label,
        paste(missing, collapse = ", ")
      ))
    }
  }

  .is_scalar_chr <- function(x) is.character(x) && length(x) == 1 && nzchar(x)

  .fail <- function(msg) {
    log_error("{msg}", msg = msg)
    stop(msg)
  }

  # A single, non-missing number
  .is_num <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)

  # A single whole number that is at least `min_value`
  .is_whole <- function(x, min_value) {
    .is_num(x) && x == round(x) && x >= min_value
  }

  # A single number strictly between 0 and 1 (a quantile)
  .is_quantile <- function(x) .is_num(x) && x > 0 && x < 1

  # "HH:MM:SS" on a 24 hour clock
  .is_clock <- function(x) {
    .is_scalar_chr(x) && grepl("^([01]\\d|2[0-3]):[0-5]\\d:[0-5]\\d$", x)
  }
  .clock_secs <- function(x) {
    p <- as.integer(strsplit(x, ":", fixed = TRUE)[[1]])
    p[1] * 3600L + p[2] * 60L + p[3]
  }

  # Checks a start/end pair of clock times: valid, and start before end
  .check_window <- function(w, label) {
    for (k in c("start", "end")) {
      if (!.is_clock(w[[k]])) {
        .fail(sprintf("%s$%s must be a \"HH:MM:SS\" text", label, k))
      }
    }
    if (.clock_secs(w$start) >= .clock_secs(w$end)) {
      .fail(sprintf("%s: start must be before end", label))
    }
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 1. Top-level sections
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  required_top_level <- c(
    "paths",
    "asset_classes",
    "known_events",
    "conversion",
    "analysis",
    "paper_trading",
    "database",
    "pipeline"
  )

  missing_top_level <- setdiff(required_top_level, names(engine_config))
  if (length(missing_top_level) > 0) {
    log_error(
      "Missing required top-level engine config keys: {keys}",
      keys = paste(missing_top_level, collapse = ", ")
    )
    stop(sprintf(
      "Engine configuration missing critical sections: %s",
      paste(missing_top_level, collapse = ", ")
    ))
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 2. paths
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # Shape validation only - no filesystem checks. Every path in this section
  # is either a write target (the engine creates it) or a relative folder
  # name, so none of them need to exist at load time.
  .require_keys(
    engine_config$paths,
    c("forexengine", "frequency_folders"),
    "paths"
  )

  .require_keys(
    engine_config$paths$forexengine,
    c("output_base", "table_names", "db_dir"),
    "paths$forexengine"
  )

  for (k in c("output_base", "db_dir")) {
    if (!.is_scalar_chr(engine_config$paths$forexengine[[k]])) {
      .fail(sprintf(
        "paths$forexengine$%s must be a non-empty character string",
        k
      ))
    }
  }

  tbl_names <- engine_config$paths$forexengine$table_names
  if (!is.character(tbl_names) || length(tbl_names) == 0) {
    .fail("paths$forexengine$table_names must be a non-empty character vector")
  }
  if (any(!nzchar(tbl_names))) {
    .fail("paths$forexengine$table_names must not contain empty strings")
  }
  if (anyDuplicated(tbl_names) > 0) {
    .fail(sprintf(
      "paths$forexengine$table_names has duplicates: %s",
      paste(unique(tbl_names[duplicated(tbl_names)]), collapse = ", ")
    ))
  }

  .require_keys(
    engine_config$paths$frequency_folders,
    c("quarterly", "monthly", "weekly", "daily", "h4", "h1"),
    "paths$frequency_folders"
  )
  for (k in c("quarterly", "monthly", "weekly", "daily", "h4", "h1")) {
    if (!.is_scalar_chr(engine_config$paths$frequency_folders[[k]])) {
      .fail(sprintf(
        "paths$frequency_folders$%s must be a non-empty character string",
        k
      ))
    }
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 3. asset_classes
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  if (!"names" %in% names(engine_config$asset_classes)) {
    .fail("asset_classes section missing 'names' key")
  }

  ac_names <- engine_config$asset_classes$names
  if (!is.character(ac_names) || length(ac_names) == 0) {
    .fail("asset_classes$names must be a non-empty character vector")
  }
  if (any(!nzchar(ac_names))) {
    .fail("asset_classes$names must not contain empty strings")
  }
  if (anyDuplicated(ac_names) > 0) {
    .fail(sprintf(
      "asset_classes$names has duplicates: %s",
      paste(unique(ac_names[duplicated(ac_names)]), collapse = ", ")
    ))
  }

  for (asset in ac_names) {
    label <- sprintf("asset_classes.%s", asset)
    if (!asset %in% names(engine_config$asset_classes)) {
      .fail(sprintf(
        "Asset class '%s' listed in names but not defined in asset_classes",
        asset
      ))
    }

    .require_keys(engine_config$asset_classes[[asset]], "tickers", label)

    tk <- engine_config$asset_classes[[asset]]$tickers
    if (!is.character(tk) || length(tk) == 0) {
      .fail(sprintf("%s$tickers must be a non-empty character vector", label))
    }
    if (any(!nzchar(tk))) {
      .fail(sprintf("%s$tickers must not contain empty strings", label))
    }
    if (any(tk != tolower(tk))) {
      .fail(sprintf(
        "%s$tickers must be lower case (e.g. xauusd), got: %s",
        label,
        paste(unique(tk[tk != tolower(tk)]), collapse = ", ")
      ))
    }
  }

  log_info(
    "Validated paths (table_names: {n}) and asset_classes ({k} classes, {t} tickers)",
    n = length(tbl_names),
    k = length(ac_names),
    t = sum(vapply(
      ac_names,
      function(a) length(engine_config$asset_classes[[a]]$tickers),
      integer(1)
    ))
  )

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 4. known_events
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  events <- engine_config$known_events

  if (!is.list(events) || length(events) == 0) {
    .fail("known_events must be a non-empty list of events")
  }

  valid_currencies <- c("AUD", "CAD", "CHF", "EUR", "GBP", "JPY", "NZD", "USD")
  time_format <- "%Y-%m-%d %H:%M:%S"
  time_regex <- "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}$"

  # Turns a "YYYY-MM-DD HH:MM:SS" text into a UTC date-time
  .parse_time <- function(x, label) {
    if (!.is_scalar_chr(x) || !grepl(time_regex, x)) {
      .fail(sprintf(
        "%s must be a \"YYYY-MM-DD HH:MM:SS\" text, got: %s",
        label,
        paste(format(x), collapse = " ")
      ))
    }
    out <- as.POSIXct(strptime(x, time_format, tz = "UTC"), tz = "UTC")
    if (is.na(out)) {
      .fail(sprintf("%s is not a real date and time: %s", label, x))
    }
    out
  }

  rows <- lapply(
    seq_along(events),
    function(i) {
      e <- events[[i]]
      label <- sprintf("known_events[%d]", i)

      .require_keys(e, c("name", "start", "end"), label)

      if (!.is_scalar_chr(e$name)) {
        .fail(paste0(label, "$name must be a non-empty character string"))
      }
      label <- sprintf("known_events[%d] '%s'", i, e$name)

      start <- .parse_time(e$start, paste0(label, " start"))
      end <- .parse_time(e$end, paste0(label, " end"))
      if (end <= start) {
        .fail(sprintf("%s: end must be after start", label))
      }

      ccy <- as.character(unlist(e$currencies))
      tk <- as.character(unlist(e$tickers))

      if (length(ccy) == 0 && length(tk) == 0) {
        .fail(sprintf("%s needs at least one of currencies or tickers", label))
      }

      bad_ccy <- setdiff(ccy, valid_currencies)
      if (length(bad_ccy) > 0) {
        .fail(sprintf(
          "%s: unknown currencies [%s]. Allowed: %s",
          label,
          paste(bad_ccy, collapse = ", "),
          paste(valid_currencies, collapse = ", ")
        ))
      }

      if (any(tk != tolower(tk)) || any(!nzchar(tk))) {
        .fail(sprintf(
          "%s: tickers must be lower case and not empty (e.g. xauusd)",
          label
        ))
      }

      data.table(
        name = e$name,
        start = start,
        end = end,
        currencies = list(ccy),
        tickers = list(tk),
        note = if (is.null(e$note)) NA_character_ else as.character(e$note)
      )
    }
  )

  known_events <- rbindlist(rows, use.names = TRUE)

  dup_names <- unique(known_events$name[duplicated(known_events$name)])
  if (length(dup_names) > 0) {
    .fail(sprintf(
      "known_events has duplicate names: %s",
      paste(dup_names, collapse = ", ")
    ))
  }

  setorderv(known_events, "start")

  log_info(
    "Loaded {n} known events from {first} to {last}",
    n = nrow(known_events),
    first = format(min(known_events$start), "%Y-%m-%d"),
    last = format(max(known_events$end), "%Y-%m-%d")
  )

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 5. conversion
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  .require_keys(engine_config$conversion, c("pip_factor"), "conversion")

  pf <- engine_config$conversion$pip_factor
  .require_keys(
    pf,
    c("regex_pattern", "value_for_match", "default_value"),
    "conversion$pip_factor"
  )
  if (!.is_scalar_chr(pf$regex_pattern)) {
    .fail("conversion$pip_factor$regex_pattern must be a non-empty text")
  }
  regex_ok <- tryCatch(
    {
      grepl(pf$regex_pattern, "x")
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!regex_ok) {
    .fail(
      "conversion$pip_factor$regex_pattern is not a valid regular expression"
    )
  }
  for (k in c("value_for_match", "default_value")) {
    if (!(.is_num(pf[[k]]) && pf[[k]] > 0)) {
      .fail(sprintf("conversion$pip_factor$%s must be a number > 0", k))
    }
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 6. analysis
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  .require_keys(
    engine_config$analysis,
    c(
      "sessions",
      "trend_filter",
      "swing_filter",
      "choch_filter",
      "signal_filter",
      "backtest"
    ),
    "analysis"
  )

  # ---- sessions -------------------------------------------------------------
  ses <- engine_config$analysis$sessions
  .require_keys(
    ses,
    c(
      "timezone_standard",
      "kill_zone_buffer_minutes",
      "asian",
      "london",
      "newyork",
      "overlaps"
    ),
    "analysis$sessions"
  )
  if (!identical(ses$timezone_standard, "UTC")) {
    .fail("analysis$sessions$timezone_standard must be \"UTC\"")
  }
  if (!.is_whole(ses$kill_zone_buffer_minutes, 0)) {
    .fail(
      "analysis$sessions$kill_zone_buffer_minutes must be a whole number >= 0"
    )
  }

  .require_keys(ses$asian, c("name", "start", "end"), "analysis$sessions$asian")
  .check_window(ses$asian, "analysis$sessions$asian")

  .require_keys(
    ses$overlaps,
    c("london_ny", "asian_london"),
    "analysis$sessions$overlaps"
  )

  for (sess in c("london", "newyork")) {
    s <- ses[[sess]]
    label <- sprintf("analysis$sessions$%s", sess)
    .require_keys(
      s,
      c(
        "name",
        "standard_time",
        "daylight_time",
        "dst_transition_dates",
        "kill_zones"
      ),
      label
    )
    for (part in c("standard_time", "daylight_time")) {
      .require_keys(s[[part]], c("start", "end"), paste0(label, "$", part))
      .check_window(s[[part]], paste0(label, "$", part))
    }
    .require_keys(
      s$dst_transition_dates,
      c("start_dst", "end_dst"),
      paste0(label, "$dst_transition_dates")
    )
    for (k in c("start_dst", "end_dst")) {
      if (!.is_scalar_chr(s$dst_transition_dates[[k]])) {
        .fail(sprintf(
          "%s$dst_transition_dates$%s must be a non-empty text",
          label,
          k
        ))
      }
    }

    if (length(s$kill_zones) == 0) {
      .fail(sprintf("%s$kill_zones must not be empty", label))
    }
    for (kz_name in names(s$kill_zones)) {
      kz_label <- sprintf("%s$kill_zones$%s", label, kz_name)
      kz <- s$kill_zones[[kz_name]]
      .require_keys(kz, c("start", "end"), kz_label)
      .check_window(kz, kz_label)
      if (!is.null(kz$priority) && !.is_whole(kz$priority, 1)) {
        .fail(sprintf("%s$priority must be a whole number >= 1", kz_label))
      }
    }
  }

  # ---- trend_filter: lookback_period per timeframe --------------------------
  for (tf in c("weekly", "daily", "h4", "h1")) {
    .require_keys(
      engine_config$analysis$trend_filter[[tf]],
      c("lookback_period"),
      sprintf("analysis$trend_filter$%s", tf)
    )
    if (
      !.is_whole(engine_config$analysis$trend_filter[[tf]]$lookback_period, 1)
    ) {
      .fail(sprintf(
        "analysis$trend_filter$%s$lookback_period must be a whole number >= 1",
        tf
      ))
    }
  }

  # ---- swing_filter ---------------------------------------------------------
  swf <- engine_config$analysis$swing_filter
  .require_keys(
    swf,
    c("noise_filter", "sw_gap_bot", "sw_gap_top", "ob_filter", "obs"),
    "analysis$swing_filter"
  )
  for (k in c("noise_filter", "sw_gap_bot", "sw_gap_top")) {
    if (!.is_quantile(swf[[k]])) {
      .fail(sprintf(
        "analysis$swing_filter$%s must be a number between 0 and 1",
        k
      ))
    }
  }
  if (!(swf$sw_gap_bot < swf$sw_gap_top)) {
    .fail("analysis$swing_filter: sw_gap_bot must be less than sw_gap_top")
  }
  if (!(.is_num(swf$ob_filter) && swf$ob_filter > 0 && swf$ob_filter <= 1)) {
    .fail(
      "analysis$swing_filter$ob_filter must be a number above 0 and up to 1"
    )
  }
  if (!.is_whole(swf$obs, 1)) {
    .fail("analysis$swing_filter$obs must be a whole number >= 1")
  }

  # ---- choch_filter ---------------------------------------------------------
  .require_keys(
    engine_config$analysis$choch_filter,
    c("choch_quant"),
    "analysis$choch_filter"
  )
  if (!.is_quantile(engine_config$analysis$choch_filter$choch_quant)) {
    .fail("analysis$choch_filter$choch_quant must be a number between 0 and 1")
  }

  # ---- signal_filter --------------------------------------------------------
  sf <- engine_config$analysis$signal_filter
  .require_keys(
    sf,
    c(
      "buffer_pipette",
      "min_confluence",
      "risk_pct",
      "upper_gap",
      "lower_gap",
      "allowed_alignments",
      "min_risk_reward",
      "score_daily_overlap"
    ),
    "analysis$signal_filter"
  )
  if (!(.is_num(sf$buffer_pipette) && sf$buffer_pipette >= 0)) {
    .fail("analysis$signal_filter$buffer_pipette must be a number >= 0")
  }
  if (!.is_whole(sf$min_confluence, 1)) {
    .fail("analysis$signal_filter$min_confluence must be a whole number >= 1")
  }
  if (!(.is_num(sf$risk_pct) && sf$risk_pct > 0 && sf$risk_pct <= 1)) {
    .fail("analysis$signal_filter$risk_pct must be in (0, 1]")
  }
  for (k in c("lower_gap", "upper_gap")) {
    if (!(.is_num(sf[[k]]) && sf[[k]] >= 0 && sf[[k]] <= 1)) {
      .fail(sprintf(
        "analysis$signal_filter$%s must be a number from 0 to 1",
        k
      ))
    }
  }
  if (!(sf$lower_gap < sf$upper_gap)) {
    .fail("analysis$signal_filter: lower_gap must be less than upper_gap")
  }
  aligns <- unlist(sf$allowed_alignments)
  if (length(aligns) == 0) {
    .fail("analysis$signal_filter$allowed_alignments must not be empty")
  }
  if (!is.character(aligns) || any(!nzchar(aligns))) {
    .fail(
      "analysis$signal_filter$allowed_alignments must be non-empty text values"
    )
  }
  # min_risk_reward: a number above 0, or left empty (~, null or .na) for no filter
  rr <- sf$min_risk_reward
  rr_empty <- is.null(rr) || (length(rr) == 1 && is.na(rr))
  if (!rr_empty && !(.is_num(rr) && rr > 0)) {
    .fail(
      "analysis$signal_filter$min_risk_reward must be a number > 0, or empty (~) for no filter"
    )
  }
  if (
    !is.logical(sf$score_daily_overlap) ||
      length(sf$score_daily_overlap) != 1 ||
      is.na(sf$score_daily_overlap)
  ) {
    .fail("analysis$signal_filter$score_daily_overlap must be a scalar logical")
  }

  # ---- backtest -------------------------------------------------------------
  bt <- engine_config$analysis$backtest
  .require_keys(
    bt,
    c("max_holding_candles", "trailing_stop"),
    "analysis$backtest"
  )
  .require_keys(
    bt$trailing_stop,
    c("trigger_pips", "step_pips"),
    "analysis$backtest$trailing_stop"
  )
  for (k in c("trigger_pips", "step_pips")) {
    if (!(.is_num(bt$trailing_stop[[k]]) && bt$trailing_stop[[k]] > 0)) {
      .fail(sprintf(
        "analysis$backtest$trailing_stop$%s must be a number > 0",
        k
      ))
    }
  }
  # max_holding_candles: "" or empty (~, null, .na) turns the time exit off,
  # otherwise a whole number >= 1
  mh <- bt$max_holding_candles
  mh_off <- is.null(mh) || identical(mh, "") || (length(mh) == 1 && is.na(mh))
  if (!mh_off && !.is_whole(mh, 1)) {
    .fail(
      "analysis$backtest$max_holding_candles must be a whole number >= 1, or \"\" / ~ to turn it off"
    )
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 7. paper_trading
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  .require_keys(
    engine_config$paper_trading,
    c(
      "currency",
      "starting_balance",
      "min_risk_pct",
      "max_risk_pct",
      "min_win_rate",
      "minimum_months",
      "start_date"
    ),
    "paper_trading"
  )

  pt <- engine_config$paper_trading
  if (!(.is_scalar_chr(pt$currency) && grepl("^[A-Z]{3}$", pt$currency))) {
    .fail("paper_trading$currency must be a 3 letter upper case code, e.g. GBP")
  }
  if (!(.is_num(pt$starting_balance) && pt$starting_balance > 0)) {
    .fail("paper_trading$starting_balance must be a number > 0")
  }
  for (k in c("min_risk_pct", "max_risk_pct")) {
    if (!(.is_num(pt[[k]]) && pt[[k]] > 0 && pt[[k]] <= 100)) {
      .fail(sprintf(
        "paper_trading$%s must be a number above 0 and up to 100",
        k
      ))
    }
  }
  if (pt$min_risk_pct > pt$max_risk_pct) {
    .fail("paper_trading: min_risk_pct must be <= max_risk_pct")
  }
  if (
    !(.is_num(pt$min_win_rate) && pt$min_win_rate >= 0 && pt$min_win_rate <= 1)
  ) {
    .fail("paper_trading$min_win_rate must be in [0, 1]")
  }
  if (!.is_whole(pt$minimum_months, 1)) {
    .fail("paper_trading$minimum_months must be a whole number >= 1")
  }
  if (
    !(.is_scalar_chr(pt$start_date) &&
      grepl("^\\d{4}-\\d{2}-\\d{2}$", pt$start_date) &&
      !is.na(as.Date(pt$start_date, format = "%Y-%m-%d")))
  ) {
    .fail(sprintf(
      "paper_trading$start_date must be a real date as \"YYYY-MM-DD\", got: %s",
      paste(format(pt$start_date), collapse = " ")
    ))
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 8. database
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  db <- engine_config$database
  .require_keys(
    db,
    c(
      "db_suffix",
      "table_prefixes",
      "index_column",
      "pragma",
      "batch_size",
      "create_if_not_exists"
    ),
    "database"
  )
  .require_keys(
    db$table_prefixes,
    c("journal", "paper_trade"),
    "database$table_prefixes"
  )
  .require_keys(db$pragma, c("journal_mode", "synchronous"), "database$pragma")

  if (!.is_scalar_chr(db$db_suffix)) {
    .fail("database$db_suffix must be a non-empty text, e.g. \".sqlite\"")
  }
  for (k in c("journal", "paper_trade")) {
    if (!.is_scalar_chr(db$table_prefixes[[k]])) {
      .fail(sprintf("database$table_prefixes$%s must be a non-empty text", k))
    }
  }
  idx <- unlist(db$index_column)
  if (!is.character(idx) || length(idx) < 1 || any(!nzchar(idx))) {
    .fail("database$index_column must be a non-empty character vector")
  }
  jm_ok <- c("DELETE", "TRUNCATE", "PERSIST", "MEMORY", "WAL", "OFF")
  if (
    !(.is_scalar_chr(db$pragma$journal_mode) &&
      toupper(db$pragma$journal_mode) %in% jm_ok)
  ) {
    .fail(sprintf(
      "database$pragma$journal_mode must be one of: %s",
      paste(jm_ok, collapse = ", ")
    ))
  }
  sy_ok <- c("OFF", "NORMAL", "FULL", "EXTRA")
  if (
    !(.is_scalar_chr(db$pragma$synchronous) &&
      toupper(db$pragma$synchronous) %in% sy_ok)
  ) {
    .fail(sprintf(
      "database$pragma$synchronous must be one of: %s",
      paste(sy_ok, collapse = ", ")
    ))
  }
  if (!.is_whole(db$batch_size, 1)) {
    .fail("database$batch_size must be a whole number >= 1")
  }
  if (
    !is.logical(db$create_if_not_exists) ||
      length(db$create_if_not_exists) != 1 ||
      is.na(db$create_if_not_exists)
  ) {
    .fail("database$create_if_not_exists must be a scalar logical")
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # 9. pipeline
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  pl <- engine_config$pipeline
  .require_keys(pl, c("parallel", "cache", "retry"), "pipeline")

  .require_keys(
    pl$parallel,
    c("enabled", "max_workers", "chunk_size"),
    "pipeline$parallel"
  )
  .is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)
  if (!.is_flag(pl$parallel$enabled)) {
    .fail("pipeline$parallel$enabled must be a scalar logical")
  }
  if (!.is_whole(pl$parallel$max_workers, 1)) {
    .fail("pipeline$parallel$max_workers must be a whole number >= 1")
  }
  if (!.is_whole(pl$parallel$chunk_size, 1)) {
    .fail("pipeline$parallel$chunk_size must be a whole number >= 1")
  }

  .require_keys(
    pl$cache,
    c("enabled", "directory", "ttl_hours"),
    "pipeline$cache"
  )
  if (!.is_flag(pl$cache$enabled)) {
    .fail("pipeline$cache$enabled must be a scalar logical")
  }
  if (!.is_scalar_chr(pl$cache$directory)) {
    .fail("pipeline$cache$directory must be a non-empty character string")
  }
  if (!(.is_num(pl$cache$ttl_hours) && pl$cache$ttl_hours >= 0)) {
    .fail("pipeline$cache$ttl_hours must be a number >= 0")
  }

  .require_keys(
    pl$retry,
    c("max_attempts", "backoff_seconds"),
    "pipeline$retry"
  )
  if (!.is_whole(pl$retry$max_attempts, 1)) {
    .fail("pipeline$retry$max_attempts must be a whole number >= 1")
  }
  backoff <- unlist(pl$retry$backoff_seconds)
  if (
    !is.numeric(backoff) ||
      length(backoff) < 1 ||
      anyNA(backoff) ||
      any(backoff < 0)
  ) {
    .fail(
      "pipeline$retry$backoff_seconds must be a non-empty numeric vector, all >= 0"
    )
  }

  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  # Success
  # >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
  engine_config$known_events <- known_events

  log_info(
    paste(
      "Engine configuration loaded:",
      nrow(known_events),
      "known events; paths, asset_classes, analysis, paper_trading,",
      "database, pipeline validated"
    )
  )

  engine_config
}
