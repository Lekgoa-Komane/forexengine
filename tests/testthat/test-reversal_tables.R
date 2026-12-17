# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# Tests for saving and reading the two new reversal tables
#   reversal_alarms  (one row per H1 alarm, saved under the h1 timeframe)
#   reversal_missed  (weekly and daily swings with no alarm, one save per
#                     timeframe)
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# These tests build their own config from the helper config, so they do not
# depend on the real engine_config.yml.

utc <- function(x) as.POSIXct(x, tz = "UTC")

make_cfg <- function() {
  cfg <- make_valid_engine_config()
  cfg$paths$forexengine$table_names <- c(
    cfg$paths$forexengine$table_names,
    "reversal_alarms",
    "reversal_missed"
  )
  cfg
}

make_alarms_table <- function() {
  data.table::data.table(
    ticker = c("eurusd", "eurusd", "gbpjpy"),
    asset_class = "Currency_Pairs",
    timeframe = "h1",
    swing_time = utc(c(
      "2024-03-05 06:00:00",
      "2024-03-06 10:00:00",
      "2024-03-05 08:00:00"
    )),
    swing_type = c("high", "low", "high"),
    swing_price = c(1.11, 1.08, 190.5),
    ready_time = utc(c("2024-03-05 20:00:00", NA, "2024-03-05 22:00:00")),
    weekly_result = c("yes", "no", "not yet known"),
    daily_result = c("no", NA, "yes")
  )
}

make_missed_table <- function() {
  data.table::data.table(
    ticker = c("eurusd", "eurusd", "xauusd"),
    asset_class = c("Currency_Pairs", "Currency_Pairs", "Metals"),
    timeframe = c("weekly", "daily", "weekly"),
    swing_time = utc(c("2024-03-04", "2024-03-05", "2024-03-11")),
    swing_type = "high",
    swing_price = c(1.12, 1.11, 2150),
    h1_swing_time = utc(c(
      "2024-03-05 06:00:00",
      "2024-03-05 10:00:00",
      "2024-03-12 09:00:00"
    )),
    h1_swing_price = c(1.119, 1.109, 2149),
    confirm_time = utc(c("2024-06-03", "2024-03-27", "2024-06-10"))
  )
}

# ---- 1. reversal_alarms ---------------------------------------------------------

test_that("alarms are saved under reversal_alarms and come back unchanged", {
  cfg <- make_cfg()
  alarms <- make_alarms_table()

  save_result(alarms, "reversal_alarms", cfg)
  res <- get_result("reversal_alarms", "h1", engine_config = cfg)

  data.table::setorder(res, asset_class, ticker, swing_time)
  expected <- data.table::copy(alarms)
  data.table::setorder(expected, asset_class, ticker, swing_time)

  expect_equal(nrow(res), 3L)
  for (col in names(expected)) {
    expect_equal(res[[col]], expected[[col]], label = col)
  }
})

test_that("alarms land in the h1 folder, one file per ticker", {
  cfg <- make_cfg()

  paths <- save_result(make_alarms_table(), "reversal_alarms", cfg)

  base <- cfg$paths$forexengine$output_base
  expect_setequal(
    paths,
    file.path(
      base,
      "h1",
      "Currency_Pairs",
      "reversal_alarms",
      c("eurusd.parquet", "gbpjpy.parquet")
    )
  )
  expect_true(all(file.exists(paths)))
})

# ---- 2. reversal_missed ---------------------------------------------------------

test_that("a missed table with two timeframes must be saved one timeframe at a time", {
  cfg <- make_cfg()

  expect_error(
    save_result(make_missed_table(), "reversal_missed", cfg),
    "exactly one timeframe"
  )
})

test_that("missed swings saved per timeframe are read back per timeframe", {
  cfg <- make_cfg()
  missed <- make_missed_table()

  save_result(missed[timeframe == "weekly"], "reversal_missed", cfg)
  save_result(missed[timeframe == "daily"], "reversal_missed", cfg)

  weekly <- get_result("reversal_missed", "weekly", engine_config = cfg)
  daily <- get_result("reversal_missed", "daily", engine_config = cfg)

  expect_equal(nrow(weekly), 2L)
  expect_true(all(weekly$timeframe == "weekly"))
  expect_setequal(weekly$ticker, c("eurusd", "xauusd"))
  expect_equal(nrow(daily), 1L)
  expect_true(all(daily$timeframe == "daily"))
})

# ---- 3. The old name still works and the table list is checked ------------------

test_that("the old reversal_watch name still saves and reads", {
  cfg <- make_cfg()
  old <- make_alarms_table()
  old[, timeframe := "daily"]

  save_result(old, "reversal_watch", cfg)
  res <- get_result("reversal_watch", "daily", engine_config = cfg)

  expect_equal(nrow(res), 3L)
})

test_that("an unknown table name is refused and the message lists the new names", {
  cfg <- make_cfg()

  expect_error(
    build_result_path(cfg, "not_a_table", "h1", "Metals", "xauusd"),
    "reversal_alarms"
  )
  expect_error(
    build_result_path(cfg, "not_a_table", "h1", "Metals", "xauusd"),
    "reversal_missed"
  )
})
