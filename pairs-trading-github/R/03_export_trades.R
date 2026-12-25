# =============================================================================
# 03_export_trades.R  -  current trades and market views. Needs 01_data_signals.R.
#
# The CSVs go to results/live or results/paper.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
if (!exists("run_mode")) source("R/00_config.R")
source(file.path(code_dir, "functions.R"))

signals <- readRDS(file.path(data_dir, "signals.rds"))
prices  <- readRDS(file.path(data_dir, "prices.rds"))     # every stock, before the filters
panel   <- readRDS(file.path(data_dir, "panel.rds"))
market  <- readRDS(file.path(data_dir, "market.rds"))
uni     <- readRDS(file.path(data_dir, "universe.rds"))
last_day <- max(panel$dates); Tn <- length(panel$dates)
if (run_mode == "live" && Sys.Date() - last_day > 4) warning("Latest price is from ", last_day, ". Delete ", data_dir, "/prices.rds and rerun 01.")
save_out <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE)

today <- signals %>% filter(t == Tn) %>%
  mutate(
    # Looser view: calm spread, history of mean reversion, |z| > 1
    trade_v2 = ifelse(regime %in% "low_vol" & coalesce(rolling_ic < 0, FALSE) & coalesce(abs(score) > 0.01, FALSE), paste("Buy", buy, "Sell", sell), "Flat"),
    price_paired = panel$adj[cbind(Tn, isell)])

# ---- Current trades ----------------------------------------------------------
current_trades <- today %>% filter(signal_1 == 1) %>% arrange(desc(score)) %>%
  transmute(dates, pair, industry, buy, paired_with = sell, price_buy = round(price_current, 2), price_paired = round(price_paired, 2),
            spread_z = round(spread_z, 2), corr = round(corr, 2), p_val = round(p_val, 3), half_life = round(half_life, 1),
            signal_1, signal_2, trade, trade_v2, score = signif(score, 3), score_regime, combined_signal,
            industry_top10_share = round(flow_buy_share, 2), num_pairs_searched = uni$n_pairs, run_date = as.Date(uni$run_start))
save_out(current_trades, "current_trades.csv")
save_out(current_trades %>% select(buy, paired_with, price_buy, spread_z, run_date, signal_1, signal_2), "short_version_trades.csv")

# ---- Stocks many pairs agree on ----------------------------------------------
current_market_forming <- today %>% filter(trade != "No Trade") %>% count(current_ticker = buy) %>% arrange(desc(n))
save_out(current_market_forming, "current_market_forming.csv")

# ---- Industries in the weekly top 10 on more than 60% of the last 21 days ----
money_flow <- uni$sector_flow %>% filter(t == Tn, industry != "Missing Name", top10_share_21d > 0.60) %>%
  arrange(desc(top10_share_21d)) %>%
  transmute(industry_name = industry, top10_share_21d = round(top10_share_21d, 2), net_dollar_flow_21d = round(dollar_flow, 3))
save_out(money_flow, "money_flow.csv")

# ---- Volume jumps of 2+ standard deviations in the last 5 days ---------------
recent <- which(prices$dates >= max(prices$dates) - 5)
high_movers <- bind_rows(lapply(seq_along(prices$tickers), function(j) {
  ok <- which(!is.na(prices$adj[, j]) & !is.na(prices$volume[, j]))
  if (length(ok) < 31) return(NULL)
  v <- prices$volume[ok, j]; p <- prices$adj[ok, j]
  tibble(Symbol = prices$tickers[j], t = ok, dv = c(NA, diff(v)), shock = c(NA, diff(v)) / roll_sd(v, 30), dp = c(NA, diff(p)))
})) %>%
  filter(t %in% recent, shock >= 2) %>% arrange(desc(t), desc(dv)) %>%
  transmute(Symbol, signal = paste(case_when(dp > 0 ~ "Price moved up", dp < 0 ~ "Price moved down", TRUE ~ "FLAT"), "and",
                                   ifelse(shock >= 3, "3std", "2std"), "VOL increase"), last_update = prices$dates[t])
save_out(high_movers, "big_move.csv")

# ---- Market timing for the last week -----------------------------------------
save_out(market %>% filter(dates >= last_day - 7) %>% select(dates, SPY, VIX, spy_signal, vix_regime, combined_signal), "entry_table.csv")

# ---- Running list of correlated pairs ----------------------------------------
pair_file <- file.path(algo_dir, "pair_data.csv")
old_pairs <- if (file.exists(pair_file)) read.csv(pair_file) %>% transmute(pairs = as.character(pairs)) else tibble(pairs = character())
save_out(bind_rows(old_pairs, tibble(pairs = unique(signals$pair[signals$corr > 0.80]))) %>% distinct(), "pair_data.csv")

cat("Data through", format(last_day), "|", nrow(current_trades), "signal_1 trades,", sum(current_trades$signal_2), "also signal_2\n")
print(as.data.frame(head(current_trades %>% select(pair, trade, spread_z, corr, p_val, score_regime, combined_signal), 20)), row.names = FALSE)
