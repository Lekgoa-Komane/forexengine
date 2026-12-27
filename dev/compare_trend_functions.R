# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# compare_trend_functions()  -  STAGE 1 test
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
#
# Runs the OLD function and the NEW merged function on the same real bars
# and shows where they agree and where they differ. Nothing is changed in
# your pipeline.
#
# Takes the .rds file that the one-line "save" step makes (see the steps).
# Gives back a list of 4 small tables and prints them.

compare_trend_functions <- function(input_file) {
  x <- readRDS(input_file)
  dt <- data.table::as.data.table(x$dt)

  if (is.null(x$sw_quant_bot) || !"sw_gap" %in% names(dt)) {
    stop(
      "This file was saved with the OLD save line. ",
      "Save it again with the new save line (switch use_new_trend = FALSE)."
    )
  }

  # two bars are "the same" if both are NA or both have the same value
  same <- function(a, b) {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  }

  cols <- c(
    "prev_sh", "prev_sl", "bull_level", "bear_level", "choch_level",
    "choch_type", "bos_type", "sweep_type", "trend_state"
  )

  groups <- unique(dt[, .(asset_class, ticker)])
  per_ticker <- vector("list", nrow(groups))
  all_old <- vector("list", nrow(groups))
  all_new <- vector("list", nrow(groups))

  for (g in seq_len(nrow(groups))) {
    d <- dt[asset_class == groups$asset_class[g] & ticker == groups$ticker[g]]

    old <- compute_dynamic_bos_choch(
      d,
      choch_quant = x$choch_quant,
      vol_window = x$vol_window,
      vol_min_obs = x$vol_min_obs
    )
    new <- compute_trend_structure(
      d,
      choch_quant = x$choch_quant,
      vol_window = x$vol_window,
      vol_min_obs = x$vol_min_obs,
      sw_quant_bot = x$sw_quant_bot,
      sw_quant_top = x$sw_quant_top,
      sw_min_obs = x$sw_min_obs
    )

    all_old[[g]] <- old
    all_new[[g]] <- new

    per_ticker[[g]] <- data.table::data.table(
      ticker = groups$ticker[g],
      bars = nrow(d),
      trend_state_same_pct = round(100 * mean(same(old$trend_state, new$trend_state)), 1),
      bos_choch_same_pct = round(
        100 * mean(same(old$bos_type, new$bos_type) & same(old$choch_type, new$choch_type)),
        1
      )
    )
  }

  # glue all tickers together, column by column
  stack <- function(lst, col) unlist(lapply(lst, `[[`, col), use.names = FALSE)

  # 1. how often each column is the same
  columns <- data.table::rbindlist(lapply(cols, function(cn) {
    data.table::data.table(
      column = cn,
      same_pct = round(100 * mean(same(stack(all_old, cn), stack(all_new, cn))), 1)
    )
  }))

  # 2. how many events each function found
  labels <- c(
    "bull_bos", "bear_bos", "bull_choch", "bear_choch",
    "bull_range_bos", "bear_range_bos", "bull_range_choch", "bear_range_choch",
    "bull_liq_sweep", "bear_liq_sweep"
  )
  old_all <- c(stack(all_old, "bos_type"), stack(all_old, "choch_type"), stack(all_old, "sweep_type"))
  new_all <- c(stack(all_new, "bos_type"), stack(all_new, "choch_type"), stack(all_new, "sweep_type"))
  events <- data.table::data.table(
    label = labels,
    old_count = vapply(labels, function(l) sum(old_all == l, na.rm = TRUE), numeric(1)),
    new_count = vapply(labels, function(l) sum(new_all == l, na.rm = TRUE), numeric(1))
  )

  # 3. how many bars sit in each trend_state
  vals <- c("bullish", "bearish", "range", NA)
  count_val <- function(v, s) if (is.na(v)) sum(is.na(s)) else sum(s == v, na.rm = TRUE)
  trend_values <- data.table::data.table(
    trend_state = ifelse(is.na(vals), "NA (no trend yet)", vals),
    old_bars = vapply(vals, count_val, numeric(1), s = stack(all_old, "trend_state")),
    new_bars = vapply(vals, count_val, numeric(1), s = stack(all_new, "trend_state"))
  )

  # 4. per ticker
  by_ticker <- data.table::rbindlist(per_ticker)

  out <- list(
    columns = columns,
    events = events,
    trend_values = trend_values,
    by_ticker = by_ticker
  )

  cat("\n--- 1. How often each column is the same (old vs new) ---\n")
  print(columns)
  cat("\n--- 2. Events found ---\n")
  print(events)
  cat("\n--- 3. Bars per trend_state ---\n")
  print(trend_values)
  cat("\n--- 4. Per ticker ---\n")
  print(by_ticker)

  invisible(out)
}
