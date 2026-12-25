# =============================================================================
# modeling.R  -  forecast the return above SPY of the stock being bought
#
# A small pooled regression with terms chosen in advance. The earlier version had
# 37 terms, a separate intercept for every pair and horizons up to 150 days; it
# fitted the past very well and forecast worse than a simple average.
# Needs 01_data_signals.R and macro_data.R. Writes Tables 4 and 4b, the
# coefficients and quick_ests.csv.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr); library(tibble); library(lubridate) })
if (!exists("run_mode")) source("R/00_config.R")
source(file.path(code_dir, "functions.R"))
set.seed(seed)

terms <- c(
  signal_1       = "Passed all filters (0/1)",
  z_abs          = "Size of the spread z-score",
  half_life_cap  = "Spread half-life (per 10 days, capped at 80 days)",
  mom21_buy      = "21-day return of the bought stock",
  mom21_sell     = "21-day return of the other stock",
  flow_buy_share = "Share of last 21 days the bought stock's industry was in the top 10 (money flow)",
  vol_shock_buy  = "Volume jump in the bought stock (30-day sds)",
  vix            = "Log VIX",
  market_buy     = "SPY rising and VIX falling: BUY day (0/1)",
  earnings_soon  = "Earnings expected within 7 days (0/1)")

px      <- readRDS(file.path(data_dir, "panel.rds"))
signals <- readRDS(file.path(data_dir, "signals.rds"))
market  <- readRDS(file.path(data_dir, "market.rds"))
adj <- px$adj; Tn <- nrow(adj)
spy <- market$SPY[match(px$dates, market$dates)]
vix_lag <- lag_n(log(market$VIX[match(px$dates, market$dates)]), 0)

# ---- Earnings dates (cached; delete the CSV to refresh) ----------------------
earn_file <- file.path(data_dir, "earnings_dates.csv")
if (!file.exists(earn_file) && nzchar(sec_email)) {
  source(file.path(code_dir, "earnings_dates.R"))
  tryCatch(get_earnings_dates(px$tickers, email = sec_email, start = format(begin - 120), end = format(sample_end), out = earn_file),
           error = function(e) message("Earnings dates failed: ", conditionMessage(e)))
}
earn <- if (file.exists(earn_file)) read.csv(earn_file) %>% transmute(ticker, report_date = as.Date(report_date)) %>% distinct() else NULL
if (is.null(earn)) message("No earnings dates: add SEC_EMAIL to ~/.Renviron. The earnings term is left out.") else {
  # The next report is not on EDGAR yet, so estimate it as the last one + 91 days
  earn <- bind_rows(earn, earn %>% group_by(ticker) %>% summarise(report_date = max(report_date) + 91)) %>% arrange(ticker, report_date)
}

model_df <- signals %>% filter(trade != "No Trade") %>%
  mutate(z_abs = abs(spread_z), half_life_cap = coalesce(pmin(half_life, 80), 80) / 10, vol_shock_buy = coalesce(vol_shock_buy, 0),
         vix = vix_lag[t], market_buy = as.integer(combined_signal == "BUY"), earnings_soon = 0)
if (!is.null(earn)) model_df <- model_df %>% left_join(earn, by = join_by(buy == ticker, closest(dates <= report_date))) %>%
  mutate(earnings_soon = as.integer(coalesce(as.numeric(report_date - dates) <= 7, FALSE)))

fwd_ret <- function(t, h, col) { r <- rep(NA_real_, length(t)); k <- t + h <= Tn
  r[k] <- log(adj[cbind(t[k] + h, col[k])] / adj[cbind(t[k], col[k])]); r }
fwd_spy <- function(t, h) { r <- rep(NA_real_, length(t)); k <- t + h <= Tn; r[k] <- log(spy[t[k] + h] / spy[t[k]]); r }
add_y <- function(h) model_df %>% mutate(y = fwd_ret(t, h, ibuy) - fwd_spy(t, h)) %>% drop_na(all_of(names(terms)))
fit <- function(d, h) {
  use <- names(terms)[map_lgl(names(terms), ~ n_distinct(d[[.x]]) > 1)]
  X <- cbind(`(Intercept)` = 1, as.matrix(d[use]))
  c(dk_ols(d$y, X, d$t, h), list(use = use))
}
pred <- function(m, d) drop(cbind(1, as.matrix(d[m$use])) %*% m$coef)

# -----------------------------------------------------------------------------
# 1. Coefficients on the full sample
# -----------------------------------------------------------------------------
fits <- setNames(lapply(day_returns, function(h) fit(add_y(h) %>% filter(!is.na(y)), h)), day_returns)
coefs <- imap_dfr(fits, function(m, nm) {
  h <- as.integer(nm); nd <- n_distinct(model_df$t[model_df$t + h <= Tn])
  tibble(day_return = h, term = names(m$coef), description = coalesce(unname(terms[names(m$coef)]), names(m$coef)), effect_pct = 100 * m$coef,
         conf.low = 100 * (m$coef - 1.96 * m$se), conf.high = 100 * (m$coef + 1.96 * m$se), r2 = m$r2, independent_windows = round(nd / h, 1))
}) %>% mutate(significance = case_when(independent_windows < min_windows ~ "Not testable (too few separate windows)",
                                       conf.low <= 0 & conf.high >= 0 ~ "Non-significant", TRUE ~ "Significant"))
write.csv(coefs, file.path(out_dir, "model_coefficients.csv"), row.names = FALSE)
save_table(coefs %>% filter(term != "(Intercept)") %>% mutate(cell = sprintf("%.2f [%.2f, %.2f]", effect_pct, conf.low, conf.high)) %>%
  select(Term = description, day_return, cell) %>% pivot_wider(names_from = day_return, values_from = cell, names_glue = "{day_return} days (%)"), "table4c_coefficients")

# -----------------------------------------------------------------------------
# 2. Out of sample: refit every wf_refit days on returns already known
# -----------------------------------------------------------------------------
walk_forward <- function(h) {
  d <- add_y(h)
  map_dfr(seq(wf_first_train, Tn - 1, by = wf_refit), function(s0) {
    tr <- d %>% filter(t + h <= s0, !is.na(y)); te <- d %>% filter(t >= s0, t < s0 + wf_refit)
    if (n_distinct(tr$t) < 40 || !nrow(te)) return(NULL)
    m <- tryCatch(fit(tr, h), error = function(e) NULL); if (is.null(m)) return(NULL)
    te %>% transmute(ia, ib, t, y, f = pred(m, te), f0 = mean(tr$y))
  })
}
wf <- setNames(lapply(day_returns, walk_forward), day_returns)
if (!nrow(wf[[1]])) stop("No out-of-sample days. Lower wf_first_train in 00_config.R.")
table4b <- imap_dfr(wf, function(w, nm) {
  h <- as.integer(nm); w <- filter(w, !is.na(y)); s <- forecast_tests(w$y, w$f, w$f0, w$t, h - 1)
  tibble(horizon_days = h, in_sample_r2_pct = round(100 * fits[[nm]]$r2, 2), oos_r2_pct = round(100 * s["oos_r2"], 2), dm_stat = round(s["dm_stat"], 2),
         cw_stat = round(s["cw_stat"], 2), direction_right_pct = round(100 * s["direction"], 1), beat_spy_pct = round(100 * mean(w$y > 0), 1),
         oos_days = s["n_days"], independent_windows = round(s["n_days"] / h, 1))
})
save_table(table4b, "table4b_horizons")

# Trade the rule, then only the trades the forecast likes
if (!filter_horizon %in% day_returns) stop("filter_horizon must be one of day_returns")
w <- wf[[as.character(filter_horizon)]]
q <- signals %>% filter(quality == 1) %>% select(ia, ib, t); q_pairs <- distinct(q, ia, ib)
first_oos <- min(w$t); from <- first_oos + exec_delay + 1
q_oos <- q %>% filter(t >= first_oos); q_reg <- q_oos %>% inner_join(w %>% filter(f > 0) %>% select(ia, ib, t), by = c("ia", "ib", "t"))
tr1 <- make_trades(q_pairs, q_oos); tr2 <- make_trades(q_pairs, q_reg)
if (nrow(tr1) >= 5) {
  p1f <- portfolio_daily(tr1, px, primary_legs, exec_delay, from = from); p2f <- portfolio_daily(tr2, px, primary_legs, exec_delay, from = from)
  r1 <- net_ret(p1f, base_cost); r2 <- net_ret(p2f, base_cost)
  idx <- boot_index(length(r1), n_boot, opt_block(r1)); b1 <- boot_perf(r1, idx); b2 <- boot_perf(r2, idx); a1 <- perf(r1); a2 <- perf(r2)
  ci <- function(x) sprintf("[%s, %s]", fmt(ci95(x)[1]), fmt(ci95(x)[2])); k <- 25200 / length(r1)
  o <- table4b[table4b$horizon_days == filter_horizon, ]
  save_table(tibble(
    Metric = c("Out-of-sample R2 (%)", "Clark-West statistic", "Diebold-Mariano statistic", "Net Sharpe ratio", "Net annualized return (%)", "Trades", "Days"),
    `Historical rule` = c("---", "---", "---", fmt(a1["sharpe"]), fmt(100 * a1["ann_return"]), nrow(tr1), length(r1)),
    `Rule + regression` = c(fmt(o$oos_r2_pct), fmt(o$cw_stat), fmt(o$dm_stat), fmt(a2["sharpe"]), fmt(100 * a2["ann_return"]), nrow(tr2), length(r1)),
    Difference = c("", "", "", paste(fmt(a2["sharpe"] - a1["sharpe"]), ci(b2$sharpe - b1$sharpe)),
                   paste(fmt(100 * (a2["ann_return"] - a1["ann_return"])), ci(k * (b2$total - b1$total))), "", "")), "table4_regression")
} else message("Table 4 skipped: only ", nrow(tr1), " out-of-sample trades.")

# -----------------------------------------------------------------------------
# 3. Forecasts for today's signals
# -----------------------------------------------------------------------------
add_weekdays <- function(d, n) { s <- seq(d + 1, by = "day", length.out = n * 2 + 7); s[wday(s) %in% 2:6][n] }
quick_ests <- imap_dfr(fits, function(m, nm) {
  h <- as.integer(nm); now <- add_y(h) %>% filter(t == Tn, signal_1 == 1); if (!nrow(now)) return(NULL)
  f <- pred(m, now); s <- m$sigma; o <- table4b$oos_r2_pct[table4b$horizon_days == h]
  now %>% transmute(day_return = h, target_date = add_weekdays(max(px$dates), h), pair, trade, buy, price_current = round(price_current, 2), signal_1, signal_2,
    expected_above_spy_pct = round(100 * f, 2), low_pct = round(100 * (f - 1.96 * s), 1), high_pct = round(100 * (f + 1.96 * s), 1),
    price_if_spy_flat = round(price_current * exp(f), 2), oos_r2_pct = o, usable = ifelse(o > 0, "maybe", "no: worse than a simple average"))
})
if (nrow(quick_ests)) print(as.data.frame(quick_ests)) else { quick_ests <- tibble(note = paste("No signal_1 trades on", max(px$dates))); message(quick_ests$note) }
write.csv(quick_ests, file.path(out_dir, "quick_ests.csv"), row.names = FALSE)
