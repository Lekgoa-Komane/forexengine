# ForexEngine: Multi-Timeframe Institutional Market Structure & Signal Engine

`forexengine` is the analytical "engine room" of a quantitative multi-timeframe trading system[cite: 4]. Consuming clean OHLC market data and configuration parameters supplied by `forexdatasets` and an orchestrating `targets` pipeline[cite: 4], it applies Smart Money Concepts (SMC) market structure mapping[cite: 1], Rcpp-accelerated zone mitigation and liquidity scanning[cite: 1, 5], multi-timeframe context alignment[cite: 1], trade signal generation[cite: 2], historical backtesting[cite: 2], and SQLite trade journaling[cite: 3].

---

## Architecture Overview

The engine processes market data sequentially across independent analytical and persistence stages, maintaining strict separation between live/historical signal generation and outcome evaluation[cite: 1, 2, 3]:

```
[Institutional Mapping (W/D/H4/H1)] ──> [Reversal Watch & Market Context] ──> 
[Signal Generation & Backtesting] ──> [Persistence (Parquet & SQLite Journals)]
```

1. **Institutional Mapping & Dynamic State Machine (`01_mutate.R`)**: Detects anomaly-filtered swing highs/lows, establishes structural directional bias, identifies Fair Value Gaps (FVGs) and Order Blocks (OBs), tracks Break of Structure (BOS) and Change of Character (CHoCH) bar-by-bar, builds unified zone registries, and runs Rcpp mitigation checks[cite: 1].
2. **Multi-Timeframe Context & Reversal Watch (`01_mutate.R`)**: Detects higher-timeframe swing rejections inside active weekly/daily zones (`compute_reversal_watch`)[cite: 1] and merges weekly, daily, and H4 structure onto H1 bars (`market_context`) to compute Draw on Liquidity (DOL), Draw on Trigger (DOT), and higher-timeframe confluence scores[cite: 1].
3. **Signal Generation & Backtesting (`02_analysis.R`)**: Converts execution candidates into actionable trade setups (`signals_generator`) with entry, stop-loss, take-profit, and risk-reward metrics[cite: 2], then simulates historical execution (`backtest_analysis`) using swing-based trailing stops and structural exits[cite: 2].
4. **C++ Acceleration Layer (`RcppExports.R`)**: Offloads computationally intensive chronological scans—zone mitigation/invalidation (`process_mitigation_cpp`) and nearest target searches (`find_dol_cpp`, `find_dot_cpp`)—to compiled C++ routines[cite: 1, 5].
5. **Storage, Serving & Journaling (`03_save_and_get.R`)**: Persists structural outputs to Zstandard-compressed Apache Parquet files using atomic `.tmp` swaps[cite: 3], serves historical levels via `get_result()`[cite: 3], and manages SQLite databases for both backtest trade journals and manual paper-trading logs[cite: 3].

---

## Key Methodologies & Lookahead Prevention

* **Bar-by-Bar Structural State Machine (`compute_dynamic_bos_choch`)**: Walks each ticker chronologically to track active unbreached swing highs/lows, liquidity sweeps, and volatility-filtered breaches (`vol_thresh`)[cite: 1]. Internal `trend_state` flips strictly on confirmed CHoCH events rather than BOS continuations[cite: 1].
* **Strict Lookahead Bias Elimination**:
  * Rolling quantile bands (`roll::roll_quantile`) govern FVG size thresholds using only historical candles within each timeframe's lookback window[cite: 1].
  * Order blocks are confirmed four bars after formation using historical body-ratio and expansion thresholds without peering into future bars[cite: 1].
  * When merging higher timeframes onto H1 in `market_context()`, weekly candles are stamped at Friday `23:59 UTC` and daily candles at `23:59 UTC`[cite: 1], ensuring rolling joins (`roll = TRUE`) only expose completed higher-timeframe bars[cite: 1].
* **Phase Separation**: `signals_generator()` computes setups strictly from point-in-time market state without access to future candles[cite: 2], guaranteeing identical signal output across historical backtests and live feeds[cite: 2].

---

## Key Modules & Core Functions

### 1. Structural Mutation & Multi-Timeframe Context (`01_mutate.R`)
* `compute_dynamic_bos_choch(dt, choch_quant, dbg_bars = NULL)`: Chronological state machine deriving `prev_sh`, `prev_sl`, `bull_level`, `bear_level`, `choch_level`, `choch_type`, `bos_type`, `sweep_type`, and `trend_state`[cite: 1].
* `institutional_mapping(dt, config)`: Runs single-timeframe SMC analysis (anomaly filtering via rolling medians, swing detection via `IncDTW::find_peaks`, FVG/OB identification, unified zone registry creation, C++ mitigation tracking, DOL/DOT search table construction, and DST-aware Tokyo/London/NY session and kill-zone tagging on H1)[cite: 1]. Returns `{timeframe}_data`, `{timeframe}_registry`, `{timeframe}_dol_table`, and `swings`[cite: 1].
* `compute_reversal_watch(weekly_mutated, daily_mutated, h4_mutated, h1_mutated)`: Stage 1 early-warning detector identifying weekly/daily swings inside active higher-timeframe FVG/OB zones followed by aggressive H1 closes and H1 CHoCH confirmations[cite: 1].
* `market_context(weekly_mutate, daily_mutate, h4_mutate, h1_mutate, reversal_watch, config)`: Aligns weekly, daily, and H4 bias/structure onto H1, classifies `trend_context`, `pullback_context`, and `trade_context`, locates weekly/daily DOL targets and daily/H4 DOT triggers via Rcpp, scores multi-timeframe zone confluence, and outputs `h1_data` and candidate setups (`exec_data`)[cite: 1].

### 2. Signal Generation & Backtest Simulation (`02_analysis.R`)
* `signals_generator(exec_list, config)`: Computes risk-reward ratios, assembles human-readable `reason` strings, enforces price-ordering sanity checks alongside minimum confluence and risk-reward filters, and outputs `signal_log`[cite: 2].
* `backtest_analysis(signal_list, config)`: Simulates limit-order fills and evaluates post-fill H1 candles against four exit priorities[cite: 2]:
  1. Weekly/Daily DOL take-profit hit (`take_profit`)[cite: 2]
  2. Initial or swing-based trailing stop-loss (`stop_loss` / `trailing_stop`)[cite: 2]
  3. Opposite H4 CHoCH (`choch`)[cite: 2]
  4. Opposite H4 BOS (`bos`)[cite: 2]

  Computes `pnl_pips`, `pnl_r`, `pnl_pct`, `hold_duration_hours`, and `candles_to_exit`[cite: 2].

### 3. Parquet Persistence & SQLite Journals (`03_save_and_get.R`)
* `build_result_path(...)`, `save_result(dt, table, config)`, `get_result(...)`: Manages atomic Parquet writes (`zstd` compression via `.tmp` file rename) and fast column-selective reads across `registry`, `bos_choch`, and `reversal_watch` tables[cite: 3].
* `connect_journal_db(config)`, `sync_journal_from_bt(con, bt)`, `update_journal_review(con, signal_id, review_data)`, `get_journal_trades(...)`: Manages the backtest SQLite `trades` table[cite: 3]. `sync_journal_from_bt()` atomically refreshes computed backtest metrics inside a transaction while preserving manual review columns (`emotion_rating`, `setup_quality`, `mistakes`, `notes`, `tags`, `created_at`)[cite: 3].
* `init_paper_trading_db(config)`, `insert_paper_trade(con, trade)`, `update_paper_trade_close(con, id, close_info)`, `get_paper_trades(con)`: Manages the `paper_trades` SQLite database for tracking live discretionary paper executions, skipped signals, position sizing, and post-trade reviews[cite: 3].

### 4. Package Configuration & C++ Exports (`forexengine-package.R`, `RcppExports.R`)
* `find_dol_cpp(...)` / `find_dot_cpp(...)`: Compiled C++ routines scanning candidate Draw on Liquidity and Draw on Trigger levels chronologically[cite: 1, 5].
* `process_mitigation_cpp(...)`: Compiled C++ routine evaluating zone invalidation (`invalidated_at`) and proximal/distal/swing mitigation timestamps across all structural zones simultaneously[cite: 1, 5].

---

## Installation & Requirements

### Prerequisites
* R (version 4.0 or higher recommended)[cite: 6] and a C++ compiler toolchain (for `Rcpp` compilation)[cite: 1, 5]
* Required R Packages:
  * `data.table` (High-performance tabular manipulation and non-equi/rolling joins)[cite: 1, 4, 6]
  * `Rcpp` (C++ integration for mitigation and DOL/DOT search routines)[cite: 1, 5]
  * `arrow` & `tidyselect` (Parquet reading/writing and column selection)[cite: 3, 6]
  * `DBI` & `RSQLite` (SQLite journal and paper-trading persistence)[cite: 3]
  * `IncDTW` (Peak/trough detection for swing points)[cite: 1]
  * `roll` & `zoo` (Rolling quantiles and last-observation-carried-forward operations)[cite: 1]
  * `lubridate` (UTC timestamp arithmetic and DST boundary calculation)[cite: 1, 6]
  * `logger` & `rlang` (Structured logging and null-coalescing helpers)[cite: 1, 4, 6]

### Quick Start Example

```r
library(forexdatasets)
library(forexengine)

# 1. Load validated configuration and OHLC datasets
config <- load_config("path/to/config.yml")
weekly_raw <- get_dataset("weekly", config = config)
daily_raw  <- get_dataset("daily",  config = config)
h4_raw     <- get_dataset("h4",     config = config)
h1_raw     <- get_dataset("h1",     config = config)

# 2. Run institutional mapping per timeframe
weekly_map <- institutional_mapping(weekly_raw, config)
daily_map  <- institutional_mapping(daily_raw,  config)
h4_map     <- institutional_mapping(h4_raw,     config)
h1_map     <- institutional_mapping(h1_raw,     config)

# 3. Compute reversal watch and multi-timeframe market context
rev_watch <- compute_reversal_watch(weekly_map, daily_map, h4_map, h1_map)
context   <- market_context(weekly_map, daily_map, h4_map, h1_map, rev_watch, config)

# 4. Generate signals and evaluate historical backtest outcomes
signals  <- signals_generator(context, config)
bt_log   <- backtest_analysis(signals, config)

# 5. Persist structural results to Parquet and sync SQLite trading journal
save_result(h1_map$h1_registry, table = "registry", config = config)

con <- connect_journal_db(config)
sync_journal_from_bt(con, bt_log)
closed_trades <- get_journal_trades(con, status = c("closed", "breakeven"))
DBI::dbDisconnect(con)
```

---

## Error Handling & Logging Best Practices

* **Defensive Input Validation**: Every exported function verifies `data.table` inheritance, required schemas, supported asset classes (`Currency_Pairs`, `Metals`), and configuration keys upfront before executing heavy computations[cite: 1, 2, 3].
* **Atomic Persistence**: Both Parquet file exports (`save_result`) and SQLite journal rewrites (`sync_journal_from_bt`) use temporary staging and transactional commits so partial failures never corrupt existing records or overwrite manual trade annotations[cite: 3].
* **Structured Audit Logging**: Uses `logger` throughout every pipeline stage to record row counts, anomaly removals, session kill-zone coverage, signal filtering statistics, and backtest win/loss/R-multiple summaries[cite: 1, 2, 3].