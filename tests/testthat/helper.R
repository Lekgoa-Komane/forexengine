# tests/testthat/helper.R

# A small, valid engine config built in code. Tests change one thing at a time.
make_valid_engine_config <- function() {
  forexengine_base <- tempfile("forexengine")
  db_dir <- file.path(forexengine_base, "Databases")

  dir.create(forexengine_base, recursive = TRUE)
  dir.create(db_dir, recursive = TRUE)

  list(
    paths = list(
      forexengine = list(
        output_base = forexengine_base,
        table_names = c("registry", "bos_choch", "reversal_watch"),
        db_dir = db_dir
      ),
      frequency_folders = list(
        h1 = "h1",
        h4 = "h4",
        daily = "daily",
        weekly = "weekly",
        monthly = "monthly",
        quarterly = "quarterly"
      )
    ),
    asset_classes = list(
      names = c("Currency_Pairs", "Metals", "Commodity_Futures"),
      Currency_Pairs = list(
        tickers = c("audcad", "eurusd", "gbpjpy")
      ),
      Metals = list(
        tickers = c("xagusd", "xauusd")
      ),
      # Known to the config, but never saved in tests. Lets the tests exercise
      # the "real asset class with no results" branch of get_result().
      Commodity_Futures = list(
        tickers = c("cb.f", "gc.f")
      )
    ),
    conversion = list(
      pip_factor = list(
        regex_pattern = "jpy|_i|xau|xag|xpd|xpt|dx.f|cb.f|gc.f|pa.f|pl.f|si.f|\\.b$",
        value_for_match = 0.001,
        default_value = 0.00001
      )
    ),
    analysis = list(
      sessions = list(
        timezone_standard = "UTC",
        kill_zone_buffer_minutes = 30L,
        asian = list(
          name = "Asian Session",
          start = "00:00:00",
          end = "09:00:00"
        ),
        london = list(
          name = "London Session",
          standard_time = list(start = "08:00:00", end = "17:00:00"),
          daylight_time = list(start = "07:00:00", end = "16:00:00"),
          dst_transition_dates = list(
            start_dst = "last sunday of march",
            end_dst = "last sunday of october"
          ),
          kill_zones = list(
            london_open = list(
              start = "08:00:00",
              end = "11:00:00",
              priority = 1L
            )
          )
        ),
        newyork = list(
          name = "New York Session",
          standard_time = list(start = "13:00:00", end = "22:00:00"),
          daylight_time = list(start = "12:00:00", end = "21:00:00"),
          dst_transition_dates = list(
            start_dst = "second sunday of march",
            end_dst = "first sunday of november"
          ),
          kill_zones = list(
            ny_open = list(start = "13:00:00", end = "16:00:00", priority = 1L)
          )
        ),
        overlaps = list(
          london_ny = list(name = "London-NY Overlap", priority = 3L),
          asian_london = list(name = "Asian-London Overlap", priority = 4L)
        )
      ),
      trend_filter = list(
        weekly = list(lookback_period = 13L),
        daily = list(lookback_period = 21L),
        h4 = list(lookback_period = 12L),
        h1 = list(lookback_period = 12L)
      ),
      swing_filter = list(
        noise_filter = 0.92,
        sw_gap_bot = 0.20,
        sw_gap_top = 0.80,
        ob_filter = 0.618,
        obs = 4L
      ),
      choch_filter = list(choch_quant = 0.618),
      signal_filter = list(
        buffer_pipette = 50L,
        min_confluence = 2L,
        risk_pct = 0.02,
        lower_gap = 0.500,
        upper_gap = 0.999,
        allowed_alignments = c("bull_candidate", "bear_candidate"),
        min_risk_reward = 0.75,
        score_daily_overlap = TRUE
      ),
      backtest = list(
        max_holding_candles = "",
        trailing_stop = list(
          trigger_pips = 900L,
          step_pips = 300L
        )
      )
    ),
    paper_trading = list(
      currency = "GBP",
      starting_balance = 20.00,
      min_risk_pct = 1,
      max_risk_pct = 2,
      min_win_rate = 0.65,
      minimum_months = 4L,
      start_date = "2026-08-31"
    ),
    database = list(
      db_suffix = ".sqlite",
      table_prefixes = list(
        journal = "trading_journal",
        paper_trade = "paper_trading"
      ),
      index_column = c("date", "ticker"),
      pragma = list(
        journal_mode = "WAL",
        synchronous = "NORMAL"
      ),
      batch_size = 5000L,
      create_if_not_exists = TRUE
    ),
    pipeline = list(
      parallel = list(enabled = TRUE, max_workers = 4L, chunk_size = 100L),
      cache = list(enabled = TRUE, directory = "cache", ttl_hours = 24L),
      retry = list(max_attempts = 3L, backoff_seconds = c(1L, 5L, 10L))
    ),
    known_events = list(
      list(
        name = "SNB removes EURCHF floor",
        start = "2015-01-15 00:00:00",
        end = "2015-01-17 00:00:00",
        currencies = c("CHF"),
        note = "Swiss crash"
      ),
      list(
        name = "Gold crash",
        start = "2013-04-12 00:00:00",
        end = "2013-04-16 00:00:00",
        tickers = c("xauusd", "xagusd"),
        note = "Record highs then a sharp fall"
      )
    )
  )
}

write_temp_engine_config <- function(cfg) {
  path <- tempfile(fileext = ".yml")
  yaml::write_yaml(cfg, path)
  path
}

# The engine_config.yml that ships with the package
shipped_engine_config_path <- function() {
  path <- system.file("extdata", "engine_config.yml", package = "forexengine")
  if (!nzchar(path)) {
    path <- testthat::test_path(
      "..",
      "..",
      "inst",
      "extdata",
      "engine_config.yml"
    )
  }
  path
}
