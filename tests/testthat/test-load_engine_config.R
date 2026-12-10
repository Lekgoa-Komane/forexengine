# tests/testthat/test-load_engine_config.R

# Loads a config built from the valid one after `mutate()` changed it
load_mutated <- function(mutate) {
  cfg <- mutate(make_valid_engine_config())
  load_engine_config(write_temp_engine_config(cfg))
}
expect_rejected <- function(mutate, message) {
  expect_error(load_mutated(mutate), message, fixed = TRUE)
}
expect_accepted <- function(mutate) {
  expect_no_error(load_mutated(mutate))
}

# ---- loading -----------------------------------------------------------------

test_that("load_engine_config returns the validated sections and events", {
  result <- load_engine_config(write_temp_engine_config(make_valid_engine_config()))

  expect_type(result, "list")
  expect_true(all(
    c(
      "known_events",
      "conversion",
      "paths",
      "asset_classes",
      "analysis",
      "paper_trading",
      "database",
      "pipeline"
    ) %in%
      names(result)
  ))
  expect_s3_class(result$known_events, "data.table")
  expect_equal(
    names(result$known_events),
    c("name", "start", "end", "currencies", "tickers", "note")
  )
  expect_equal(nrow(result$known_events), 2)
})

test_that("load_engine_config reads the engine_config.yml that ships with the package", {
  result <- load_engine_config(shipped_engine_config_path())

  expect_gt(nrow(result$known_events), 0)
  expect_equal(result$analysis$swing_filter$obs, 4)
})

test_that("load_engine_config errors on a missing or unreadable file", {
  expect_error(
    load_engine_config("/no/such/engine_config.yml"),
    "Engine configuration file not found",
    fixed = TRUE
  )

  bad_yaml <- tempfile(fileext = ".yml")
  writeLines(c("known_events: [", "  - name: oops"), bad_yaml)
  expect_error(
    load_engine_config(bad_yaml),
    "Failed to parse engine configuration file",
    fixed = TRUE
  )
})

test_that("load_engine_config errors when a top-level section is missing", {
  for (section in c(
    "known_events",
    "conversion",
    "paths",
    "asset_classes",
    "analysis",
    "paper_trading",
    "database",
    "pipeline"
  )) {
    cfg <- make_valid_engine_config()
    cfg[[section]] <- NULL
    expect_error(
      load_engine_config(write_temp_engine_config(cfg)),
      paste0("Engine configuration missing critical sections: ", section),
      fixed = TRUE
    )
  }
})

# ---- known_events ------------------------------------------------------------

test_that("load_engine_config turns events into UTC date-times sorted by start", {
  result <- load_mutated(function(cfg) cfg)
  ev <- result$known_events

  expect_s3_class(ev$start, "POSIXct")
  expect_equal(attr(ev$start, "tzone"), "UTC")
  expect_false(is.unsorted(ev$start))
  expect_equal(ev$name[1], "Gold crash")
  expect_equal(ev$currencies[[2]], "CHF")
  expect_equal(ev$tickers[[1]], c("xauusd", "xagusd"))
  expect_true(is.na(ev$note[1]))
})

test_that("load_engine_config validates known_events", {
  expect_rejected(
    function(c) {
      c$known_events <- list()
      c
    },
    "must be a non-empty list of events"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$end <- NULL
      c
    },
    "section missing required keys: end"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$name <- ""
      c
    },
    "$name must be a non-empty character string"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$start <- "2015-01-15"
      c
    },
    "\"YYYY-MM-DD HH:MM:SS\" text"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$start <- "2015-13-45 00:00:00"
      c
    },
    "is not a real date and time"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$end <- "2015-01-14 00:00:00"
      c
    },
    "end must be after start"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$currencies <- NULL
      c
    },
    "needs at least one of currencies or tickers"
  )
  expect_rejected(
    function(c) {
      c$known_events[[1]]$currencies <- c("CHF", "XYZ")
      c
    },
    "unknown currencies [XYZ]"
  )
  expect_rejected(
    function(c) {
      c$known_events[[2]]$tickers <- c("XAUUSD")
      c
    },
    "tickers must be lower case"
  )
  expect_rejected(
    function(c) {
      c$known_events[[2]]$name <- c$known_events[[1]]$name
      c
    },
    "duplicate names"
  )
})

# ---- conversion: pip_factor --------------------------------------------------

test_that("load_engine_config returns the pip_factor settings", {
  result <- load_engine_config(write_temp_engine_config(make_valid_engine_config()))

  pf <- result$conversion$pip_factor
  expect_equal(pf$value_for_match, 0.001)
  expect_equal(pf$default_value, 0.00001)
  expect_true(grepl(pf$regex_pattern, "usdjpy"))
  expect_false(grepl(pf$regex_pattern, "eurusd"))
})

test_that("load_engine_config validates conversion pip_factor", {
  expect_rejected(
    function(c) {
      c$conversion <- list()
      c
    },
    "conversion section missing required keys: pip_factor"
  )
  expect_rejected(
    function(c) {
      c$conversion$pip_factor$value_for_match <- NULL
      c
    },
    "conversion$pip_factor section missing required keys: value_for_match"
  )
  expect_rejected(
    function(c) {
      c$conversion$pip_factor$regex_pattern <- NULL
      c
    },
    "section missing required keys: regex_pattern"
  )

  for (bad in list("", 5, TRUE)) {
    expect_rejected(
      function(c) {
        c$conversion$pip_factor$regex_pattern <- bad
        c
      },
      "regex_pattern must be a non-empty text"
    )
  }
  for (bad in list("[", "(abc", "a{2")) {
    expect_rejected(
      function(c) {
        c$conversion$pip_factor$regex_pattern <- bad
        c
      },
      "regex_pattern is not a valid regular expression"
    )
  }

  expect_rejected(
    function(c) {
      c$conversion$pip_factor["regex_pattern"] <- list(NULL)
      c
    },
    "regex_pattern must be a non-empty text"
  )
  expect_rejected(
    function(c) {
      c$conversion$pip_factor["default_value"] <- list(NULL)
      c
    },
    "default_value must be a number > 0"
  )

  for (k in c("value_for_match", "default_value")) {
    for (bad in list(0, -0.001, "0.001", NA_real_)) {
      expect_rejected(
        function(c) {
          c$conversion$pip_factor[[k]] <- bad
          c
        },
        paste0("conversion$pip_factor$", k, " must be a number > 0")
      )
    }
  }
})

# ---- paths -------------------------------------------------------------------

test_that("load_engine_config returns the paths and asset classes", {
  cfg <- make_valid_engine_config()
  result <- load_engine_config(write_temp_engine_config(cfg))

  expect_equal(
    result$paths$forexengine$output_base,
    cfg$paths$forexengine$output_base
  )
  expect_equal(result$paths$forexengine$db_dir, cfg$paths$forexengine$db_dir)
  expect_equal(
    unlist(result$paths$forexengine$table_names),
    c("registry", "bos_choch", "reversal_watch")
  )
  expect_equal(result$paths$frequency_folders$weekly, "weekly")
  expect_equal(
    unlist(result$asset_classes$names),
    c("Currency_Pairs", "Metals", "Commodity_Futures")
  )
  expect_equal(
    unlist(result$asset_classes$Metals$tickers),
    c("xagusd", "xauusd")
  )
})

test_that("load_engine_config validates paths$forexengine", {
  expect_rejected(
    function(c) {
      c$paths$forexengine <- NULL
      c
    },
    "paths section missing required keys: forexengine"
  )
  expect_rejected(
    function(c) {
      c$paths$frequency_folders <- NULL
      c
    },
    "paths section missing required keys: frequency_folders"
  )
  expect_rejected(
    function(c) {
      c$paths$forexengine$db_dir <- NULL
      c
    },
    "paths$forexengine section missing required keys: db_dir"
  )
  for (k in c("output_base", "db_dir")) {
    for (bad in list("", 5, TRUE)) {
      expect_rejected(
        function(c) {
          c$paths$forexengine[[k]] <- bad
          c
        },
        paste0("paths$forexengine$", k, " must be a non-empty character string")
      )
    }
  }
  expect_rejected(
    function(c) {
      c$paths$forexengine$table_names <- list()
      c
    },
    "table_names must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$paths$forexengine$table_names <- 5L
      c
    },
    "table_names must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$paths$forexengine$table_names <- c("registry", "", "bos_choch")
      c
    },
    "table_names must not contain empty strings"
  )
  expect_rejected(
    function(c) {
      c$paths$forexengine$table_names <- c("registry", "registry", "bos_choch")
      c
    },
    "table_names has duplicates: registry"
  )
  expect_accepted(function(c) {
    c$paths$forexengine$table_names <- c(
      "registry",
      "bos_choch",
      "reversal_watch",
      "signal_log"
    )
    c
  })
})

test_that("load_engine_config validates paths$frequency_folders", {
  for (tf in c("quarterly", "monthly", "weekly", "daily", "h4", "h1")) {
    expect_rejected(
      function(c) {
        c$paths$frequency_folders[[tf]] <- NULL
        c
      },
      paste0("paths$frequency_folders section missing required keys: ", tf)
    )
    for (bad in list("", 5, TRUE)) {
      expect_rejected(
        function(c) {
          c$paths$frequency_folders[[tf]] <- bad
          c
        },
        paste0(
          "paths$frequency_folders$",
          tf,
          " must be a non-empty character string"
        )
      )
    }
  }
})

# ---- asset_classes -----------------------------------------------------------

test_that("load_engine_config validates asset_classes names", {
  expect_rejected(
    function(c) {
      c$asset_classes$names <- NULL
      c
    },
    "asset_classes section missing 'names' key"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$names <- list()
      c
    },
    "asset_classes$names must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$names <- 5L
      c
    },
    "asset_classes$names must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$names <- c("Currency_Pairs", "")
      c
    },
    "asset_classes$names must not contain empty strings"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$names <- c("Metals", "Metals")
      c
    },
    "asset_classes$names has duplicates: Metals"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$names <- c("Currency_Pairs", "Metals", "Crypto")
      c
    },
    "Asset class 'Crypto' listed in names but not defined in asset_classes"
  )
})

test_that("load_engine_config validates asset_classes tickers", {
  expect_rejected(
    function(c) {
      c$asset_classes$Metals$tickers <- NULL
      c
    },
    "asset_classes.Metals section missing required keys: tickers"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$Metals$tickers <- list()
      c
    },
    "asset_classes.Metals$tickers must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$Metals$tickers <- 5L
      c
    },
    "asset_classes.Metals$tickers must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$Metals$tickers <- c("xagusd", "")
      c
    },
    "asset_classes.Metals$tickers must not contain empty strings"
  )
  expect_rejected(
    function(c) {
      c$asset_classes$Metals$tickers <- c("xagusd", "XAUUSD")
      c
    },
    "asset_classes.Metals$tickers must be lower case (e.g. xauusd), got: XAUUSD"
  )
  expect_accepted(function(c) {
    c$asset_classes$Metals$tickers <- c("xagusd", "xauusd", "gc.f")
    c
  })
})

# ---- analysis: sessions ------------------------------------------------------

test_that("load_engine_config validates analysis sessions", {
  expect_rejected(
    function(c) {
      c$analysis$sessions$timezone_standard <- "Mars"
      c
    },
    "timezone_standard must be \"UTC\""
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$kill_zone_buffer_minutes <- -30L
      c
    },
    "kill_zone_buffer_minutes must be a whole number >= 0"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$asian$name <- NULL
      c
    },
    "analysis$sessions$asian section missing required keys: name"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$asian$start <- "25:99:99"
      c
    },
    "analysis$sessions$asian$start must be a \"HH:MM:SS\" text"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$asian$start <- "09:00:00"
      c$analysis$sessions$asian$end <- "00:00:00"
      c
    },
    "analysis$sessions$asian: start must be before end"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$overlaps$london_ny <- NULL
      c
    },
    "overlaps section missing required keys: london_ny"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$london$standard_time$end <- NULL
      c
    },
    "standard_time section missing required keys: end"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$newyork$daylight_time$start <- "22:00:00"
      c
    },
    "analysis$sessions$newyork$daylight_time: start must be before end"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$london$dst_transition_dates$start_dst <- ""
      c
    },
    "dst_transition_dates$start_dst must be a non-empty text"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$london$kill_zones <- list()
      c
    },
    "analysis$sessions$london$kill_zones must not be empty"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$london$kill_zones$london_open$end <- "07:00:00"
      c
    },
    "kill_zones$london_open: start must be before end"
  )
  expect_rejected(
    function(c) {
      c$analysis$sessions$london$kill_zones$london_open$priority <- 0L
      c
    },
    "priority must be a whole number >= 1"
  )
})

# ---- analysis: filters -------------------------------------------------------

test_that("load_engine_config validates trend_filter lookbacks", {
  expect_rejected(
    function(c) {
      c$analysis$trend_filter$weekly <- NULL
      c
    },
    "analysis$trend_filter$weekly section missing required keys: lookback_period"
  )
  for (bad in list(0L, -5L, 2.5, "21", NA_integer_)) {
    expect_rejected(
      function(c) {
        c$analysis$trend_filter$h1$lookback_period <- bad
        c
      },
      "analysis$trend_filter$h1$lookback_period must be a whole number >= 1"
    )
  }
})

test_that("load_engine_config validates swing_filter and choch_filter", {
  for (k in c("noise_filter", "sw_gap_bot", "sw_gap_top")) {
    for (bad in list(0, 1, 5, -0.2, "0.5")) {
      expect_rejected(
        function(c) {
          c$analysis$swing_filter[[k]] <- bad
          c
        },
        paste0("analysis$swing_filter$", k, " must be a number between 0 and 1")
      )
    }
  }
  expect_rejected(
    function(c) {
      c$analysis$swing_filter$sw_gap_bot <- 0.9
      c$analysis$swing_filter$sw_gap_top <- 0.1
      c
    },
    "sw_gap_bot must be less than sw_gap_top"
  )
  expect_rejected(
    function(c) {
      c$analysis$swing_filter$ob_filter <- "x"
      c
    },
    "ob_filter must be a number above 0 and up to 1"
  )
  expect_rejected(
    function(c) {
      c$analysis$swing_filter$ob_filter <- 1.5
      c
    },
    "ob_filter must be a number above 0 and up to 1"
  )
  expect_accepted(function(c) {
    c$analysis$swing_filter$ob_filter <- 1
    c
  })
  expect_rejected(
    function(c) {
      c$analysis$swing_filter$obs <- 0L
      c
    },
    "obs must be a whole number >= 1"
  )
  expect_rejected(
    function(c) {
      c$analysis$swing_filter$obs <- 2.5
      c
    },
    "obs must be a whole number >= 1"
  )

  expect_rejected(
    function(c) {
      c$analysis$choch_filter$choch_quant <- -3
      c
    },
    "choch_quant must be a number between 0 and 1"
  )
  expect_rejected(
    function(c) {
      c$analysis$choch_filter$choch_quant <- NULL
      c
    },
    "analysis$choch_filter section missing required keys: choch_quant"
  )
})

test_that("load_engine_config validates signal_filter", {
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$lower_gap <- 0.999
      c$analysis$signal_filter$upper_gap <- 0.5
      c
    },
    "lower_gap must be less than upper_gap"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$lower_gap <- 0.5
      c$analysis$signal_filter$upper_gap <- 0.5
      c
    },
    "lower_gap must be less than upper_gap"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$lower_gap <- "a"
      c
    },
    "lower_gap must be a number from 0 to 1"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$upper_gap <- 1.2
      c
    },
    "upper_gap must be a number from 0 to 1"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$risk_pct <- 0
      c
    },
    "risk_pct must be in (0, 1]"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$risk_pct <- 2
      c
    },
    "risk_pct must be in (0, 1]"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$buffer_pipette <- "lots"
      c
    },
    "buffer_pipette must be a number >= 0"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$min_confluence <- 0L
      c
    },
    "min_confluence must be a whole number >= 1"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$allowed_alignments <- list()
      c
    },
    "allowed_alignments must not be empty"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$allowed_alignments <- c("bull_candidate", "")
      c
    },
    "allowed_alignments must be non-empty text values"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$score_daily_overlap <- "yes"
      c
    },
    "score_daily_overlap must be a scalar logical"
  )
  expect_rejected(
    function(c) {
      c$analysis$signal_filter$score_daily_overlap <- NA
      c
    },
    "score_daily_overlap must be a scalar logical"
  )
})

test_that("load_engine_config treats min_risk_reward as a number or empty", {
  expect_accepted(function(c) {
    c$analysis$signal_filter$min_risk_reward <- 1.5
    c
  })
  expect_accepted(function(c) {
    c$analysis$signal_filter["min_risk_reward"] <- list(NULL)
    c
  })
  expect_accepted(function(c) {
    c$analysis$signal_filter$min_risk_reward <- NA
    c
  })
  for (bad in list(0, -1, "high")) {
    expect_rejected(
      function(c) {
        c$analysis$signal_filter$min_risk_reward <- bad
        c
      },
      "min_risk_reward must be a number > 0, or empty"
    )
  }
})

# ---- analysis: backtest ------------------------------------------------------

test_that("load_engine_config validates backtest", {
  expect_rejected(
    function(c) {
      c$analysis$backtest$trailing_stop <- NULL
      c
    },
    "analysis$backtest section missing required keys: trailing_stop"
  )
  expect_rejected(
    function(c) {
      c$analysis$backtest$trailing_stop$step_pips <- NULL
      c
    },
    "trailing_stop section missing required keys: step_pips"
  )
  for (k in c("trigger_pips", "step_pips")) {
    for (bad in list("abc", 0, -300)) {
      expect_rejected(
        function(c) {
          c$analysis$backtest$trailing_stop[[k]] <- bad
          c
        },
        paste0("trailing_stop$", k, " must be a number > 0")
      )
    }
  }
})

test_that("load_engine_config accepts an off switch or a whole number for max_holding_candles", {
  expect_accepted(function(c) {
    c$analysis$backtest$max_holding_candles <- ""
    c
  })
  expect_accepted(function(c) {
    c$analysis$backtest["max_holding_candles"] <- list(NULL)
    c
  })
  expect_accepted(function(c) {
    c$analysis$backtest$max_holding_candles <- NA
    c
  })
  expect_accepted(function(c) {
    c$analysis$backtest$max_holding_candles <- 48L
    c
  })
  for (bad in list("banana", 0L, -3L, 2.5)) {
    expect_rejected(
      function(c) {
        c$analysis$backtest$max_holding_candles <- bad
        c
      },
      "max_holding_candles must be a whole number >= 1"
    )
  }
})

# ---- paper_trading -----------------------------------------------------------

test_that("load_engine_config validates paper_trading", {
  expect_rejected(
    function(c) {
      c$paper_trading$start_date <- NULL
      c
    },
    "paper_trading section missing required keys: start_date"
  )
  expect_rejected(
    function(c) {
      c$paper_trading$currency <- "pounds"
      c
    },
    "currency must be a 3 letter upper case code"
  )
  expect_rejected(
    function(c) {
      c$paper_trading$starting_balance <- 0
      c
    },
    "starting_balance must be a number > 0"
  )
  expect_rejected(
    function(c) {
      c$paper_trading$min_risk_pct <- 5
      c$paper_trading$max_risk_pct <- 2
      c
    },
    "min_risk_pct must be <= max_risk_pct"
  )
  expect_accepted(function(c) {
    c$paper_trading$min_risk_pct <- 2
    c$paper_trading$max_risk_pct <- 2
    c
  })
  for (k in c("min_risk_pct", "max_risk_pct")) {
    for (bad in list("1", NA, 0, 150)) {
      expect_rejected(
        function(c) {
          c$paper_trading[[k]] <- bad
          c
        },
        paste0("paper_trading$", k, " must be a number above 0 and up to 100")
      )
    }
  }
  expect_rejected(
    function(c) {
      c$paper_trading$min_win_rate <- 1.5
      c
    },
    "min_win_rate must be in [0, 1]"
  )
  expect_rejected(
    function(c) {
      c$paper_trading$minimum_months <- 0L
      c
    },
    "minimum_months must be a whole number >= 1"
  )
  for (bad in list(
    "not a date",
    "2026-13-45",
    "31/08/2026",
    "2026-02-30",
    "2026-8-3",
    "2026-08-31 10:00"
  )) {
    expect_rejected(
      function(c) {
        c$paper_trading$start_date <- bad
        c
      },
      "start_date must be a real date"
    )
  }
})

# ---- database ----------------------------------------------------------------

test_that("load_engine_config validates database", {
  expect_rejected(
    function(c) {
      c$database$table_prefixes$journal <- NULL
      c
    },
    "database$table_prefixes section missing required keys: journal"
  )
  expect_rejected(
    function(c) {
      c$database$pragma$synchronous <- NULL
      c
    },
    "database$pragma section missing required keys: synchronous"
  )
  expect_rejected(
    function(c) {
      c$database$db_suffix <- ""
      c
    },
    "db_suffix must be a non-empty text"
  )
  expect_rejected(
    function(c) {
      c$database$table_prefixes$paper_trade <- ""
      c
    },
    "table_prefixes$paper_trade must be a non-empty text"
  )
  expect_rejected(
    function(c) {
      c$database$index_column <- list()
      c
    },
    "index_column must be a non-empty character vector"
  )
  expect_rejected(
    function(c) {
      c$database$pragma$journal_mode <- "FAST"
      c
    },
    "journal_mode must be one of"
  )
  expect_rejected(
    function(c) {
      c$database$pragma$synchronous <- "SOMETIMES"
      c
    },
    "synchronous must be one of"
  )
  expect_accepted(function(c) {
    c$database$pragma$journal_mode <- "wal"
    c
  })
  for (bad in list(0L, -1L, 2.5, "5000")) {
    expect_rejected(
      function(c) {
        c$database$batch_size <- bad
        c
      },
      "database$batch_size must be a whole number >= 1"
    )
  }
  expect_rejected(
    function(c) {
      c$database$create_if_not_exists <- "yes"
      c
    },
    "create_if_not_exists must be a scalar logical"
  )
})

# ---- pipeline ----------------------------------------------------------------

test_that("load_engine_config validates pipeline", {
  expect_rejected(
    function(c) {
      c$pipeline$retry <- NULL
      c
    },
    "pipeline section missing required keys: retry"
  )
  expect_rejected(
    function(c) {
      c$pipeline$parallel$enabled <- "yes"
      c
    },
    "parallel$enabled must be a scalar logical"
  )
  expect_rejected(
    function(c) {
      c$pipeline$parallel$max_workers <- 0L
      c
    },
    "max_workers must be a whole number >= 1"
  )
  expect_rejected(
    function(c) {
      c$pipeline$parallel$chunk_size <- 1.5
      c
    },
    "chunk_size must be a whole number >= 1"
  )
  expect_rejected(
    function(c) {
      c$pipeline$cache$enabled <- NA
      c
    },
    "cache$enabled must be a scalar logical"
  )
  expect_rejected(
    function(c) {
      c$pipeline$cache$directory <- ""
      c
    },
    "cache$directory must be a non-empty character string"
  )
  expect_rejected(
    function(c) {
      c$pipeline$cache$ttl_hours <- -1L
      c
    },
    "ttl_hours must be a number >= 0"
  )
  expect_accepted(function(c) {
    c$pipeline$cache$ttl_hours <- 0L
    c
  })
  expect_rejected(
    function(c) {
      c$pipeline$retry$max_attempts <- 0L
      c
    },
    "max_attempts must be a whole number >= 1"
  )
  expect_rejected(
    function(c) {
      c$pipeline$retry$backoff_seconds <- list()
      c
    },
    "backoff_seconds must be a non-empty numeric vector"
  )
  expect_rejected(
    function(c) {
      c$pipeline$retry$backoff_seconds <- c(1L, -5L)
      c
    },
    "backoff_seconds must be a non-empty numeric vector, all >= 0"
  )
  expect_rejected(
    function(c) {
      c$pipeline$retry$backoff_seconds <- c(1L, NA)
      c
    },
    "backoff_seconds must be a non-empty numeric vector, all >= 0"
  )
})
