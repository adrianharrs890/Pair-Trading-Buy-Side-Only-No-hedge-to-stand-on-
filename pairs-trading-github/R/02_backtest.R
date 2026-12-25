# =============================================================================
# 02_backtest.R  -  backtest, bootstrap and robustness. Needs 01_data_signals.R.
#
# Trades are opened at the close AFTER the signal, both legs are followed to the
# exit, and every rule input is known on the signal day.
# Writes Tables 2, 3 and 5, robustness tables and Figures 1-6 to out_dir, and
# stat_backtest_results.csv.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble); library(ggplot2); library(future.apply)
})
if (!exists("run_mode")) source("R/00_config.R")
source(file.path(code_dir, "functions.R"))
options(future.globals.maxSize = 4 * 1024^3)
set.seed(seed)

px      <- readRDS(file.path(data_dir, "panel.rds"))
market  <- readRDS(file.path(data_dir, "market.rds"))
signals <- readRDS(file.path(data_dir, "signals.rds"))
uni     <- readRDS(file.path(data_dir, "universe.rds"))
info    <- uni$info
adj <- px$adj; Tn <- nrow(adj); N <- ncol(adj)
from  <- min_history + exec_delay + 1               # first day a position can earn a return
days  <- from:Tn
dates <- px$dates[days]
# A buy-only book moves with the market, so it is tested on its return above SPY,
# on the days it holds something. A long-short book is tested against zero.
spy_all <- c(NA, diff(market$SPY) / head(market$SPY, -1))[match(px$dates, market$dates)]
spy_all[is.na(spy_all)] <- 0; spy_ret <- spy_all[days]
excess <- function(pf, bps, legs = primary_legs) net_ret(pf, bps) - if (legs == "long_only") spy_ret * (pf$open > 0) else 0
leg_name <- c(long_short = "Long-short pair", long_only = "Long leg only")

# -----------------------------------------------------------------------------
# 1. Trades
# -----------------------------------------------------------------------------
quality_days <- signals %>% filter(quality == 1) %>% select(ia, ib, t)
q_pairs <- distinct(quality_days, ia, ib)            # includes |z| from z_store, for the grid
trades  <- make_trades(q_pairs, quality_days)
if (nrow(trades) < 5) stop("Fewer than 5 trades. Loosen the signal rule in 00_config.R.")
traded_pairs <- distinct(trades, ia, ib)
run <- function(tr, legs = primary_legs, ...) portfolio_daily(tr, px, legs, exec_delay, from = from, ...)

# -----------------------------------------------------------------------------
# 2. Null benchmarks
# -----------------------------------------------------------------------------
# Random pairs: same rule, same number of pairs, no pair selection
n_traded <- nrow(traded_pairs)
draw_pairs <- function(n) {
  k <- min(n * 2, N * (N - 1) / 2)
  x <- unique(t(apply(cbind(sample.int(N, 3 * k, TRUE), sample.int(N, 3 * k, TRUE)), 1, sort)))
  x <- x[x[, 1] != x[, 2], , drop = FALSE]
  as.data.frame(x[seq_len(min(n, nrow(x))), , drop = FALSE]) %>% setNames(c("ia", "ib"))
}
pool <- draw_pairs(min(max(5 * n_traded, 2000), 10000))
pool_trades <- make_trades(pool)

# Daily sums per pool pair, so that a random portfolio is just a column subset
pool_mats <- function(legs) {
  by_pair <- split(pool_trades, pool_trades$p)
  M <- list(pnl = matrix(0, length(days), nrow(pool)), open = matrix(0, length(days), nrow(pool)),
            traded = matrix(0, length(days), nrow(pool)))
  for (k in names(by_pair)) {
    d <- run(by_pair[[k]], legs); c0 <- as.integer(k)
    M$pnl[, c0] <- d$pnl; M$open[, c0] <- d$open; M$traded[, c0] <- d$traded
  }
  M
}
combine <- function(pnl, open, traded) {
  data.frame(gross = ifelse(open > 0, pnl / pmax(open, 1), 0),
             turnover = ifelse(open > 0, traded / pmax(open, 1), 0))
}
random_draws <- function(legs) {
  M <- pool_mats(legs)
  lapply(seq_len(n_null), function(b) {
    s <- sample.int(nrow(pool), min(n_traded, nrow(pool)))
    combine(rowSums(M$pnl[, s, drop = FALSE]), rowSums(M$open[, s, drop = FALSE]), rowSums(M$traded[, s, drop = FALSE]))
  })
}
# Shuffled entries: same pairs, trade counts and holding times, random entry dates.
# The direction is redrawn too. Keeping the original side would leak the future:
# a pair that gets shorted late in the sample is one that drifted up earlier.
shuffle_trades <- function(tr) {
  len <- tr$exit - tr$entry
  tr$entry <- min_history + floor(runif(nrow(tr)) * pmax(Tn - exec_delay - 1 - len - min_history + 1, 1))
  tr$exit <- tr$entry + len
  tr$side <- sample(c(-1L, 1L), nrow(tr), TRUE)
  tr
}

# -----------------------------------------------------------------------------
# 3. Every rule setting tried (needed for the deflated Sharpe, RC and SPA tests)
# -----------------------------------------------------------------------------
grid <- expand_grid(z_entry = grid_entry, z_exit = grid_exit, max_hold = grid_hold)
grid_trades <- pmap(grid, function(z_entry, z_exit, max_hold) make_trades(q_pairs, quality_days, z_entry, z_exit, max_hold))
grid_ret <- lapply(c(long_short = "long_short", long_only = "long_only"), function(lg)
  sapply(grid_trades, function(tr) net_ret(run(tr, lg), base_cost)))
grid_exc <- lapply(c(long_short = "long_short", long_only = "long_only"), function(lg)
  sapply(grid_trades, function(tr) excess(run(tr, lg), base_cost, lg)))

# -----------------------------------------------------------------------------
# 4. Table 2: portfolio performance
# -----------------------------------------------------------------------------
evaluate <- function(tr, legs) {
  pf <- run(tr, legs)
  rets <- c(list(Gross = pf$gross), setNames(lapply(costs_bps, net_ret, pf = pf), paste("Net", costs_bps, "bps")))
  block <- opt_block(net_ret(pf, base_cost))
  idx <- boot_index(length(days), n_boot, block)
  bt <- lapply(rets, boot_perf, idx = idx)
  rnd <- random_draws(legs)
  rnd_net <- sapply(rnd, function(d) net_ret(d, base_cost))
  shf_net <- replicate(n_null, net_ret(run(shuffle_trades(tr), legs), base_cost))
  used <- tr[tr$entry + exec_delay + 1 <= Tn, ]
  trials <- colMeans(grid_ret[[legs]]) / apply(grid_ret[[legs]], 2, sd)
  trials <- trials[is.finite(trials)]
  # Return of each round trip, after base_cost
  one <- map_dbl(seq_len(nrow(used)), function(i) {
    d <- (used$entry[i] + exec_delay + 1):min(used$exit[i] + exec_delay, Tn)
    a <- px$ret[d, used$ia[i]]; b <- px$ret[d, used$ib[i]]; a[is.na(a)] <- 0; b[is.na(b)] <- 0
    g <- if (legs == "long_short") 0.5 * used$side[i] * (a - b) else if (used$side[i] > 0) a else b
    sum(g)
  })
  used$ret <- one
  col <- function(r, b, cost, committed) {
    p <- perf(r); lo <- sharpe_lo(r); s <- ci95(b$sharpe); tot <- ci95(b$total); dd <- ci95(b$max_dd)
    c(fmt(100 * p["ann_return"]), fmt(100 * 252 * mean(committed)), fmt(100 * p["ann_vol"]), fmt(p["sharpe"]),
      sprintf("[%s, %s]", fmt(s[1]), fmt(s[2])), fmt(lo["se"]), fmt(deflated_sharpe(r, trials), 3), fmt(p["sortino"]),
      fmt(100 * p["max_dd"]), sprintf("[%s, %s]", fmt(100 * dd[1]), fmt(100 * dd[2])), fmt(p["calmar"]),
      fmt(capital * sum(r), 0), sprintf("[%s, %s]", fmt(capital * tot[1], 0), fmt(capital * tot[2], 0)),
      fmt(100 * mean(one - 2 * cost / 1e4 > 0), 1), nrow(used),
      fmt(mean(used$exit - used$entry), 1), fmt(252 * mean(pf$turnover), 1))
  }
  tab <- tibble(Metric = c("Annualized return (%)", "Annualized return, committed capital (%)", "Annualized volatility (%)",
    "Sharpe ratio", "Sharpe, bootstrap 95% CI", "Sharpe, Lo (2002) std. error", "Deflated Sharpe ratio", "Sortino ratio",
    "Maximum drawdown (%)", "Drawdown, bootstrap 95% CI", "Calmar ratio", "Cumulative P&L ($)", "P&L, bootstrap 95% CI",
    "Hit rate (%)", "Round-trip trades", "Avg. holding period (days)", "Annual turnover (x capital)"))
  cs <- c(0, costs_bps)
  for (k in seq_along(rets)) tab[[names(rets)[k]]] <- col(rets[[k]], bt[[k]], cs[k],
                                                          pf$committed - pf$committed_turnover * cs[k] / 1e4)
  bench <- function(M) { m <- apply(M, 2, perf); a <- rowMeans(m, na.rm = TRUE); q <- quantile(m["sharpe", ], c(.025, .975), na.rm = TRUE)
    c(fmt(100 * a["ann_return"]), "", fmt(100 * a["ann_vol"]), fmt(a["sharpe"]), sprintf("[%s, %s]", fmt(q[1]), fmt(q[2])),
      "", "", fmt(a["sortino"]), fmt(100 * a["max_dd"]), "", fmt(a["calmar"]), fmt(capital * mean(colSums(M)), 0), "", "", "", "", "") }
  tab[[paste0("Random pairs (net ", base_cost, " bps)")]] <- bench(rnd_net)
  tab[[paste0("Shuffled entries (net ", base_cost, " bps)")]] <- bench(shf_net)
  if (legs == "long_only") tab[["SPY buy and hold"]] <- replace(bench(cbind(spy_ret, spy_ret)), 5, "")
  if (legs == "long_only") {
    x <- lapply(c(0, costs_bps), excess, pf = pf, legs = legs)
    ex <- sapply(x, function(v) { p <- perf(v); b <- ci95(boot_perf(v, idx)$sharpe)
      c(fmt(100 * p["ann_return"]), fmt(p["sharpe"]), sprintf("[%s, %s]", fmt(b[1]), fmt(b[2]))) })
    add <- tab[1:3, ]; add[] <- ""; add$Metric <- c("Annualized return above SPY (%)", "Sharpe ratio above SPY", "Sharpe above SPY, bootstrap 95% CI")
    add[names(rets)] <- as.data.frame(t(apply(ex, 1, identity)))
    tab <- bind_rows(tab, add)
  }
  r <- net_ret(pf, base_cost); sr <- perf(r)["sharpe"]
  tests <- c(p_vs_random_pairs = (1 + sum(apply(rnd_net, 2, perf)["sharpe", ] >= sr, na.rm = TRUE)) / (n_null + 1),
             p_vs_shuffled_entries = (1 + sum(apply(shf_net, 2, perf)["sharpe", ] >= sr, na.rm = TRUE)) / (n_null + 1),
             bootstrap_p_no_excess_return = mean(boot_perf(excess(pf, base_cost, legs), idx)$sharpe <= 0),
             reality_check(grid_exc[[legs]], boot_counts(idx)),
             settings_tried = length(trials), block_length = block,
             breakeven_cost_bps = 1e4 * mean(pf$gross) / mean(pf$turnover))
  list(exc = excess(pf, base_cost, legs), table = tab, tests = enframe(round(tests, 4), "test", "value"), pf = pf, net = r, random = rnd_net, trades = used)
}
if (!base_cost %in% costs_bps) stop("base_cost must be one of costs_bps in 00_config.R")
message("Portfolio backtest..."); other_legs <- setdiff(names(leg_name), primary_legs)
main <- evaluate(trades, primary_legs)
alt  <- evaluate(trades, other_legs)
save_table(main$table, "table2_portfolio")
save_table(alt$table, paste0("table2b_portfolio_", other_legs))
save_table(bind_rows(main$tests %>% mutate(legs = primary_legs), alt$tests %>% mutate(legs = other_legs)) %>%
             pivot_wider(names_from = legs), "table2c_significance_tests")

# -----------------------------------------------------------------------------
# 5. Table 3: every pair on its own, with false-discovery control
# -----------------------------------------------------------------------------
pair_stat <- function(tr, i, j) {
  ok <- which(!is.na(px$ret[, i]) & !is.na(px$ret[, j])); ok <- ok[ok >= from]
  ra <- px$ret[, i]; rb <- px$ret[, j]; ra[is.na(ra)] <- 0; rb[is.na(rb)] <- 0
  if (primary_legs == "long_only") { ra <- ra - spy_all; rb <- rb - spy_all }   # above SPY
  r <- pair_daily(tr, ra, rb, primary_legs, exec_delay, base_cost)[ok]
  s <- sd(r)
  if (is.na(s) || s == 0) c(NA, NA) else c(sqrt(252) * mean(r) / s, mean(r) / nw_se(r))
}
stats_for <- function(tr, pairs) {
  key <- factor(paste(tr$ia, tr$ib), paste(pairs$ia, pairs$ib))
  sp <- split(tr[, c("entry", "exit", "side")], key)
  m <- t(vapply(seq_len(nrow(pairs)), function(k)
    if (nrow(sp[[k]])) pair_stat(as.matrix(sp[[k]]), pairs$ia[k], pairs$ib[k]) else c(NA, NA), numeric(2)))
  data.frame(pairs, sharpe = m[, 1], t = m[, 2])
}
all_anchor <- function(i) {                          # every candidate pair, no quality filter
  pr <- data.frame(ia = i, ib = (i + 1):N)
  stats_for(make_trades(pr), pr)[, c("sharpe", "t")]
}
message("Pair-level results for all ", format(uni$n_pairs, big.mark = ","), " pairs...")
plan(multisession, workers = n_workers)
all_stats <- bind_rows(future_lapply(sample(seq_len(N - 1)), all_anchor, future.seed = TRUE, future.scheduling = 8))
plan(sequential)
pair_sets <- list(`All pairs` = all_stats, `Traded pairs` = stats_for(trades, traded_pairs),
                  `Random pairs` = { s <- pool[seq_len(min(n_traded, nrow(pool))), ]; stats_for(semi_join(pool_trades, s, by = c("ia", "ib")), s) },
                  `Shuffled entries` = stats_for(shuffle_trades(trades), traded_pairs))
table3 <- imap_dfc(pair_sets, function(d, nm) {
  p <- pnorm(d$t, lower.tail = FALSE); p[is.na(p)] <- 1            # H1: mean return > 0
  q <- quantile(d$sharpe, c(.05, .95), na.rm = TRUE)
  tibble(!!nm := c(format(nrow(d), big.mark = ","), format(sum(!is.na(d$sharpe)), big.mark = ","),
    fmt(mean(d$sharpe, na.rm = TRUE)), fmt(median(d$sharpe, na.rm = TRUE)), paste(fmt(q[1]), "/", fmt(q[2])),
    fmt(100 * mean(d$sharpe > 0, na.rm = TRUE), 1), fmt(100 * mean(p <= .05), 2),
    fmt(100 * mean(p.adjust(p, "BH") <= fdr), 2)))
}) %>% mutate(Statistic = c("Number of pairs", "... with at least one trade", "Mean Sharpe", "Median Sharpe",
  "5th / 95th percentile", "% with Sharpe > 0", "% significant (unadjusted, 5%)",
  sprintf("%% significant (BH-FDR, %g%%)", 100 * fdr)), .before = 1)
save_table(table3, "table3_pair_sharpe")

# -----------------------------------------------------------------------------
# 6. Table 5: factor regressions (Ken French daily factors)
# -----------------------------------------------------------------------------
factor_table <- function(ev, legs, fac) {
  d <- tibble(date = dates, r = 100 * ev$net) %>% inner_join(fac, by = "date") %>% drop_na()
  if (nrow(d) < 60) stop("only ", nrow(d), " days overlap")
  if (legs == "long_only") d$r <- d$r - d$RF         # the long-short book is self-financing
  specs <- list(CAPM = "MKT", FF5 = c("MKT", "SMB", "HML", "RMW", "CMA"),
                `FF5 + MOM + STR` = c("MKT", "SMB", "HML", "RMW", "CMA", "MOM", "STR"))
  imap(specs, function(v, nm) {
    m <- nw_ols(d$r, d[, v])
    cell <- function(k) if (k %in% names(m$coef)) sprintf("%.3f (%.2f)", m$coef[k], m$t[k]) else ""
    tibble(Term = c("Alpha (annualized %)", "(t-stat)", "MKT", "SMB", "HML", "RMW", "CMA", "MOM", "STR", "Adj. R2", "Days", "Newey-West lags"),
           !!nm := c(fmt(252 * m$coef[1]), fmt(m$t[1]), cell("MKT"), cell("SMB"), cell("HML"), cell("RMW"), cell("CMA"),
                     cell("MOM"), cell("STR"), fmt(m$adj_r2, 3), m$n, m$L))
  }) %>% reduce(left_join, by = "Term")
}
fac <- tryCatch(get_factors(), error = function(e) { message("Fama-French factors not available: ", conditionMessage(e)); NULL })
capm_table <- function() {                           # market = SPY, risk-free = 3-month Treasury
  f <- file.path(data_dir, "macro_data.csv"); if (!file.exists(f)) stop("no FRED data for the risk-free rate")
  mac <- read.csv(f); rf <- mac$ust_3m[match(as.character(dates), mac$date)] / 252
  one <- function(ev, legs) { y <- 100 * ev$net - if (legs == "long_only") rf else 0; k <- is.finite(rf)
    m <- nw_ols(y[k], cbind(MKT = 100 * spy_ret - rf)[k, , drop = FALSE])
    c(fmt(252 * m$coef[1]), fmt(m$t[1]), sprintf("%.3f (%.2f)", m$coef[2], m$t[2]), fmt(m$adj_r2, 3), m$n) }
  tibble(Term = c("Alpha (annualized %)", "(t-stat)", "MKT", "Adj. R2", "Days"), `CAPM, buy side` = one(if (primary_legs == "long_only") main else alt, "long_only"),
         `CAPM, both legs` = one(if (primary_legs == "long_only") alt else main, "long_short"))
}
tryCatch({
  if (is.null(fac)) save_table(capm_table(), "table5_factors") else {
    save_table(factor_table(main, primary_legs, fac), "table5_factors")
    save_table(factor_table(alt, other_legs, fac), paste0("table5b_factors_", other_legs))
    message("Factor data end ", max(fac$date), "; the library is usually one or two months behind.")
  }
}, error = function(e) message("Table 5 skipped: ", conditionMessage(e)))

# -----------------------------------------------------------------------------
# 7. Robustness
# -----------------------------------------------------------------------------
summ <- function(r, x = NULL) { p <- perf(r); tibble(ann_return = round(100 * p["ann_return"], 2), ann_vol = round(100 * p["ann_vol"], 2),
                                           sharpe = round(p["sharpe"], 2), max_dd = round(100 * p["max_dd"], 2),
                                           sharpe_vs_spy = if (is.null(x)) NULL else round(perf(x)["sharpe"], 2)) }
summ_tr <- function(tr, ...) if (nrow(tr) < 5) tibble(trades = nrow(tr)) else
  { pf <- portfolio_daily(tr, px, primary_legs, from = from, ...); bind_cols(trades = nrow(tr), summ(net_ret(pf, base_cost), if (primary_legs == "long_only") excess(pf, base_cost))) }

# Parameter grids
param_grid <- grid %>% mutate(sharpe = round(apply(grid_ret[[primary_legs]], 2, function(r) perf(r)["sharpe"]), 2),
                              sharpe_vs_spy = round(apply(grid_exc[[primary_legs]], 2, function(r) perf(r)["sharpe"]), 2),
                              trades = map_int(grid_trades, nrow))
save_table(param_grid, "robust_parameters")
form_grid <- expand_grid(formation = grid_formation, trading = grid_trading) %>%
  mutate(res = map2(formation, trading, ~ summ_tr(make_trades(q_pairs, quality_days, hold = .y, window = .x), delay = exec_delay))) %>%
  unnest(res) %>% mutate(formation = ifelse(is.finite(formation), as.character(formation), "Expanding"))
save_table(form_grid, "robust_formation")

# What each filter adds
lad <- list(`Correlation rule only` = signals$t > 0, `+ ADF test` = signals$adf_ok == 1, `+ half-life` = signals$hl_ok == 1,
            `All filters (baseline)` = signals$quality == 1, `All filters, corrected ADF cut-offs` = signals$quality_adj == 1)
idx_l <- boot_index(length(days), 2000, 5)
lad_row <- function(tr, nm, n_sig) {
  if (nrow(tr) < 5) return(tibble(filters = nm, signal_days = n_sig, trades = nrow(tr)))
  pf <- run(tr); x <- if (primary_legs == "long_only") excess(pf, base_cost) else NULL
  b <- ci95(boot_perf(if (is.null(x)) net_ret(pf, base_cost) else x, idx_l)$sharpe)
  bind_cols(filters = nm, signal_days = n_sig, trades = nrow(tr), summ(net_ret(pf, base_cost), x), interval = sprintf("[%s, %s]", fmt(b[1]), fmt(b[2])))
}
save_table(bind_rows(lad_row(pool_trades, "No filter (random pairs)", NA), imap_dfr(lad, function(k, nm) {
  e <- signals[k, c("ia", "ib", "t", "spread_z")]
  lad_row(make_trades(distinct(e, ia, ib), e), nm, sum(abs(e$spread_z) >= z_entry))
})), "robust_filters")

# Sub-periods and volatility regimes
half <- floor(length(days) / 2); s <- seq_along(days)
vix_d <- market$VIX[match(dates, market$dates)]; hi <- vix_d > median(vix_d, na.rm = TRUE)
cuts <- list(`First half` = s <= half, `Second half` = s > half, `High VIX (above median)` = hi, `Low VIX` = !hi)
cuts[[sprintf("Holdout (last %d days)", holdout_days)]] <- s > length(days) - holdout_days
save_table(imap_dfr(cuts, ~ bind_cols(period = .y, days = sum(.x), summ(main$net[.x], if (primary_legs == "long_only") main$exc[.x]))), "robust_subperiods")

# Sectors (of the leg bought) and within- vs cross-sector pairs
tr <- main$trades
ibuy <- ifelse(tr$side > 0, tr$ia, tr$ib); isell <- ifelse(tr$side > 0, tr$ib, tr$ia)
sec <- coalesce(info$sector, "Missing Name")
same <- ifelse(sec[ibuy] == "Missing Name" | sec[isell] == "Missing Name", "Unknown sector",
               ifelse(sec[ibuy] == sec[isell], "Within sector", "Cross sector"))
by_group <- function(g) map_dfr(sort(unique(g)), ~ bind_cols(group = .x, summ_tr(tr[g == .x, ], delay = exec_delay)))
save_table(bind_rows(by_group(same), by_group(sec[ibuy])), "robust_sectors")

# Costs, execution, hedge ratio
save_table(map_dfr(c(0, 2, 5, 10, 15, 20, 30), ~ bind_cols(cost_bps = .x, summ(net_ret(main$pf, .x), if (primary_legs == "long_only") excess(main$pf, .x)))), "robust_costs")
save_table(bind_rows(
  bind_cols(execution = "Next close (baseline)", summ_tr(trades, delay = 1)),
  bind_cols(execution = "Next open", summ_tr(trades, delay = 1, exec = "open")),
  bind_cols(execution = "Next close + 1 day", summ_tr(trades, delay = 2))), "robust_execution")
save_table(bind_rows(
  bind_cols(hedge = "OLS, expanding (baseline)", summ_tr(trades, delay = exec_delay)),
  bind_cols(hedge = "Beta = 1", summ_tr(make_trades(q_pairs, quality_days, beta_one = TRUE), delay = exec_delay)),
  bind_cols(hedge = "OLS, rolling 126 days", summ_tr(make_trades(q_pairs, quality_days, window = 126), delay = exec_delay))), "robust_hedge")

# Capacity: set by the stock bought, or by the thinner leg if both are traded
dv <- px$close * px$volume; dv[is.na(dv)] <- 0; adv <- apply(dv, 2, roll_mean, w = 60)
n_legs <- if (primary_legs == "long_only") 1 else 2
tr$adv <- if (n_legs == 1) adv[cbind(tr$entry, ibuy)] else pmin(adv[cbind(tr$entry, tr$ia)], adv[cbind(tr$entry, tr$ib)])
top <- tr$adv >= quantile(tr$adv, .8, na.rm = TRUE)
open_pairs <- mean(main$pf$open[main$pf$open > 0])
save_table(bind_rows(
  bind_cols(group = "All trades", summ_tr(tr, delay = exec_delay)),
  bind_cols(group = "Most liquid 20% of trades", summ_tr(tr[which(top), ], delay = exec_delay))) %>%
    mutate(median_leg_adv_musd = round(c(median(tr$adv, na.rm = TRUE), median(tr$adv[which(top)])) / 1e6, 1),
           # equal-sized positions, so the thinnest names bind
           capacity_musd_at_1pct_adv = round(n_legs * 0.01 * c(quantile(tr$adv, .1, na.rm = TRUE), quantile(tr$adv[which(top)], .1)) *
                                               open_pairs * c(1, .2) / 1e6, 1)), "robust_capacity")

# -----------------------------------------------------------------------------
# 8. Fixed holding periods, overall and by industry (stat_backtest_results.csv)
# -----------------------------------------------------------------------------
# Forward return from the next close, per $1. Dates are resampled together with
# all their signals, because pairs flagged on one day are not independent.
ret_at <- function(t0, h, col) {
  a <- t0 + exec_delay; b <- a + h; r <- rep(NA_real_, length(t0)); k <- b <= Tn
  r[k] <- adj[cbind(b[k], col[k])] / adj[cbind(a[k], col[k])] - 1; r
}
idx_h <- boot_counts(boot_index(length(days), 2000, max(opt_block(main$net), 5)))
hold_metrics <- function(d, sig, h, legs) {
  d <- d[d[[sig]] == 1, ]
  r <- if (nrow(d)) ret_at(d$t, h, d$ibuy) else numeric(0)
  if (legs == "long_short" && nrow(d)) r <- 0.5 * (r - ret_at(d$t, h, d$isell))
  r <- r - 2 * base_cost / 1e4
  k <- is.finite(r); r <- r[k]; day <- d$t[k]
  base <- tibble(signal = sig, legs = legs, holding_days = h, n_trades = length(r), n_dates = n_distinct(day))
  if (base$n_dates < 5) return(mutate(base, strategy_flag = "Insufficient Data"))
  sm <- matrix(0, length(days) + from, 5)
  a <- rowsum(cbind(1, r, r^2, r > 0, pmin(r, 0)^2), day); sm[as.integer(rownames(a)) - min_history + 1, ] <- a
  sm <- sm[seq_along(days), ]
  B <- crossprod(sm, idx_h); n <- pmax(B[1, ], 1); m <- B[2, ] / n
  sh <- m / sqrt(pmax(B[3, ] / n - m^2, 1e-12)); so <- m / sqrt(pmax(B[5, ] / n, 1e-12))
  eq <- as.vector(tapply(r, day, mean)) / h                         # one h-th of capital per day
  mdd <- max_drawdown(eq); q <- quantile(r, .05)
  lo <- function(x) quantile(x, .05, names = FALSE)
  base %>% mutate(avg_return_pct = 100 * mean(r), total_pnl = sum(r), sharpe = mean(r) / sd(r),
    sharpe_lower = lo(sh), sharpe_upper = quantile(sh, .95, names = FALSE), sortino = mean(r) / sqrt(mean(pmin(r, 0)^2)),
    sortino_lower = lo(so), win_ratio = mean(r > 0), hit_lower = lo(B[4, ] / n), max_drawdown = mdd, cvar_5 = mean(r[r <= q]),
    strategy_flag = case_when(
      sharpe_lower > 0 & hit_lower > 0.5 & mdd > -0.15 ~ "Excellent",
      sharpe_lower > 0 & mdd > -0.25 ~ "Good",
      sharpe > 0 & mdd > -0.35 ~ "Average",
      TRUE ~ "Fragile"))
}
s1 <- signals %>% filter(signal_1 == 1) %>% select(t, ibuy, isell, industry, signal_1, signal_2)
combos <- expand_grid(sig = c("signal_1", "signal_2"), h = holding_periods, legs = names(leg_name))
hold_all <- pmap_dfr(combos, function(sig, h, legs) hold_metrics(s1, sig, h, legs)) %>% mutate(industry = "Overall", .before = 1)
hold_ind <- map_dfr(sort(unique(s1$industry)), function(g) {
  d <- s1[s1$industry == g, ]
  pmap_dfr(combos, function(sig, h, legs) hold_metrics(d, sig, h, legs)) %>% mutate(industry = g, .before = 1)
})
holding <- bind_rows(hold_all, hold_ind) %>% mutate(across(where(is.double), ~ round(.x, 4)))
write.csv(holding, file.path(out_dir, "holding_period_all.csv"), row.names = FALSE)
save_table(hold_all %>% mutate(across(where(is.double), ~ round(.x, 3))), "holding_period_overall")
write.csv(holding %>% filter(strategy_flag %in% c("Good", "Excellent")) %>% arrange(signal, legs, industry),
          file.path(out_dir, "stat_backtest_results.csv"), row.names = FALSE)

# -----------------------------------------------------------------------------
# 9. Figures
# -----------------------------------------------------------------------------
blue <- "#257de0"; orange <- "#f47230"; grey <- "#666666"
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  legend.position = "top", legend.title = element_blank(), plot.title.position = "plot"))
save_fig <- function(g, name, w = 6.5, h = 3.8) {
  ggsave(file.path(out_dir, paste0(name, ".png")), g, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(out_dir, paste0(name, ".pdf")), g, width = w, height = h, bg = "white")
}
cum <- function(r) 100 * (cumprod(1 + r) - 1)
band <- apply(apply(main$random, 2, cum), 1, quantile, c(.05, .5, .95))
f1 <- tibble(date = dates, strat = cum(main$net), lo = band[1, ], mid = band[2, ], hi = band[3, ], spy = cum(spy_ret))
save_fig(ggplot(f1, aes(date)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey85") +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = .3) +
  geom_line(aes(y = mid, colour = "Random pairs (median, 5-95% band)"), linewidth = .7) +
  (if (primary_legs == "long_only") geom_line(aes(y = spy, colour = "SPY"), linewidth = .7)) +
  geom_line(aes(y = strat, colour = "Strategy"), linewidth = .8) +
  scale_colour_manual(values = c(Strategy = blue, SPY = orange, `Random pairs (median, 5-95% band)` = grey), breaks = c("Strategy", if (primary_legs == "long_only") "SPY", "Random pairs (median, 5-95% band)")) +
  labs(x = NULL, y = sprintf("Cumulative return, net of %g bps (%%)", base_cost)), "figure1_cumulative_pnl")
dd <- function(r) { e <- cumprod(1 + r); 100 * (e / cummax(pmax(e, 1)) - 1) }
save_fig(ggplot(tibble(date = dates, y = dd(main$net)), aes(date, y)) + geom_area(fill = blue, alpha = .25) +
  geom_line(colour = blue, linewidth = .6) + labs(x = NULL, y = "Drawdown (%)"), "figure2_drawdown", h = 3)

# Example pair: the median-Sharpe traded pair, not the best one
ps <- pair_sets$`Traded pairs` %>% filter(!is.na(sharpe)) %>% arrange(sharpe)
ex <- ps[ceiling(nrow(ps) / 2), ]
ok <- which(!is.na(adj[, ex$ia]) & !is.na(adj[, ex$ib]))
f3 <- tibble(t = ok, date = px$dates[ok], z = pair_path(adj[ok, ex$ia], adj[ok, ex$ib])$z) %>% filter(row_number() >= 30)
mk <- trades %>% filter(ia == ex$ia, ib == ex$ib) %>% select(entry, exit) %>%
  pivot_longer(everything(), names_to = "type", values_to = "t") %>% left_join(f3, by = "t") %>%
  mutate(type = recode(type, entry = "Entry", exit = "Exit"))
save_fig(ggplot(f3, aes(date, z)) + geom_hline(yintercept = c(-z_entry, z_exit, z_entry), linetype = c(2, 1, 2), colour = "grey60", linewidth = .3) +
  geom_line(colour = grey, linewidth = .5) + geom_point(data = mk, aes(colour = type, shape = type), size = 3) +
  scale_colour_manual(values = c(Entry = blue, Exit = orange)) + scale_shape_manual(values = c(Entry = 17, Exit = 15)) +
  labs(x = NULL, y = "Spread z-score", subtitle = paste0(px$tickers[ex$ia], " / ", px$tickers[ex$ib], " (median-Sharpe traded pair)")), "figure3_example_pair")

f4 <- bind_rows(tibble(set = "Traded pairs", s = pair_sets$`Traded pairs`$sharpe), tibble(set = "Random pairs", s = stats_for(pool_trades, pool)$sharpe)) %>% filter(is.finite(s))
save_fig(ggplot(f4, aes(s, after_stat(density), fill = set, colour = set)) + geom_histogram(bins = 40, position = "identity", alpha = .45, linewidth = .2) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = .3) + scale_fill_manual(values = c(`Traded pairs` = blue, `Random pairs` = "grey60")) +
  scale_colour_manual(values = c(`Traded pairs` = blue, `Random pairs` = "grey60")) + labs(x = paste0("Annualized pair-level Sharpe ratio (net", if (primary_legs == "long_only") ", above SPY", ")"), y = "Density"), "figure4_pair_sharpe")

heat <- function(d, x, y, xl, yl, facet = NULL) {
  d$val <- if (primary_legs == "long_only") d$sharpe_vs_spy else d$sharpe
  g <- ggplot(d, aes(factor({{ x }}), {{ y }}, fill = val)) + geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = sprintf("%.2f", val)), size = 3.2) +
    scale_fill_gradient2(low = orange, mid = "#efefef", high = blue, midpoint = 0, name = if (primary_legs == "long_only") "Net Sharpe\nabove SPY" else "Net Sharpe") + labs(x = xl, y = yl) +
    theme(legend.position = "right", legend.title = element_text(), panel.grid = element_blank())
  if (is.null(facet)) g else g + facet_wrap(facet)
}
save_fig(heat(param_grid %>% mutate(hold = factor(paste("Max hold", max_hold, "days"), paste("Max hold", grid_hold, "days"))), z_entry, factor(z_exit),
  "Entry threshold |z|", "Exit threshold |z|", ~hold), "figure5_parameter_heatmap", w = 7.5, h = 3)
save_fig(heat(form_grid %>% mutate(formation = factor(formation, unique(formation))), trading, formation,
  "Trading window: maximum hold (days)", "Formation window (days)"), "figure6_formation_heatmap", w = 5.5, h = 3.4)

saveRDS(list(trades = trades, q_pairs = q_pairs, main = main$net, dates = dates, spy = spy_ret, exc = main$exc, alt = alt$net,
             random = main$random, n_stocks = N, legs = primary_legs), file.path(data_dir, "backtest.rds"))
message("Backtest finished. Tables and figures are in ", out_dir)
