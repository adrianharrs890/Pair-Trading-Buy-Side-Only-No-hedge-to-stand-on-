# =============================================================================
# 01_data_signals.R  -  prices, pair signals, market timing, sector flow, Table 1
#
# Writes to data_dir:  prices.rds, market.rds, signals.rds, universe.rds
# Prices are downloaded once and cached. Delete prices.rds to pull them again.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(lubridate)
  library(quantmod); library(future.apply)
})
if (!exists("run_mode")) source("R/00_config.R")
source(file.path(code_dir, "functions.R"))
run_start <- Sys.time()
options(future.globals.maxSize = 4 * 1024^3)
plan(multisession, workers = n_workers)

# -----------------------------------------------------------------------------
# 1. Stock list
# -----------------------------------------------------------------------------
stock_info <- read_csv(file.path(algo_dir, "nasdaq_screener.csv"), show_col_types = FALSE) %>%
  select(ticker = Symbol, sector = Sector, industry = Industry) %>%
  distinct(ticker, .keep_all = TRUE)

core <- c("BAC", "WFC", "JPM", "C", "V", "MA", "AXP", "AMZN", "BCS", "GOOGL", "RDDT",
  "UUUU", "NB", "UEC", "APLD", "IREN", "META", "GOOG", "NFLX", "AFRM", "CIFR", "UBER", "SHOP",
  "SPOT", "AMD", "SMCI", "M", "ZUMZ", "F", "RY", "GM", "AAPL", "MSFT", "NVDA", "TSLA", "AVGO",
  "UNH", "COST", "WMT", "DIS", "JNJ", "XOM", "WDAY", "MS", "GS", "BLK", "SCHW", "USB", "PNC",
  "ORCL", "CRM", "INTU", "SNOW", "NOW", "DDOG", "ASML", "AMAT", "KLAC", "MU", "QCOM", "PEP",
  "PG", "CL", "MDLZ", "HD", "LOW", "TGT", "UPS", "FDX", "CAT", "DE", "NKE", "LULU", "BA", "PFE",
  "MRK", "ABBV", "CVX", "COP", "RBLX", "EA", "TTWO", "TMO", "DHR", "SYK", "ISRG", "NEE", "DUK",
  "SO", "LIN", "APD", "ECL", "MMM", "HON", "GE", "SPGI", "MCO", "ICE", "CME", "BK", "STT", "AON",
  "MMC", "ADBE", "CSCO", "IBM", "ACN", "VZ", "T", "TMUS", "INTC", "ON", "STM", "PH", "ETN", "EMR",
  "ROST", "TJX", "KSS", "SBUX", "CMG", "MCD", "EXPE", "BKNG", "EBAY", "ETSY", "KMB", "GIS", "KHC",
  "CPB", "EL", "UL", "LRLCY", "SLB", "HAL", "BKR", "NOC", "GD", "TXT", "FAST", "GWW", "ODFL",
  "CHTR", "CMCSA", "IDXX", "VRTX", "REGN", "ANET", "JNPR", "UI", "CDNS", "SNPS", "ANSS", "TT",
  "CARR", "JCI", "DAL", "UAL", "AAL", "RSG", "WM", "VRSK", "FIS", "FISV", "ILMN", "DXCM", "ALGN",
  "PANW", "CRWD", "S", "FTNT", "ZS", "CYBR", "OKTA", "CHKP", "QLYS", "RDWR", "OSPN", "AIR",
  "ASTS", "AEIS")

# Names removed by hand. Dropping stocks by judgement is a form of
# selection, so the paper should disclose this list.
excluded <- c("FFIE", "PGRU", "SWN", "NYCB", "SQ", "ALTM", "GOLD", "ZI", "NOVA", "KEY", "RF", "GOVX",
  "RDFN", "PARA", "CSX", "WOLF", "WULF", "BBD", "DNB", "NIO", "AQN", "BLNK", "COMP", "KGC", "MO",
  "CZR", "DJT", "XP", "TFC", "LUNR", "VALE", "NU", "HBAN", "AMC", "RIOT", "PAGS", "EVGO", "LCID",
  "GEV", "GGB", "ERIC", "EVH", "HIMS", "HL", "HST", "KO", "MPW", "OXY", "PBR", "PDD", "IAG", "BTG",
  "WBA", "EXK", "AG", "PRTG", "AESE", "AEZS", "AGFY", "AIAI", "AKTS", "AKYA", "ALLK", "ATNF",
  "AVGR", "AXDX", "BIGC", "BLDE", "BSGM", "CARA", "CRVS", "PCT", "BST", "ECO", "ADPT", "TBPH",
  "BBIO", "MYE")

price_file <- file.path(data_dir, "prices.rds")
if (!file.exists(price_file)) {
  leaders <- read_csv(file.path(algo_dir, "all-us-exchanges-volume-leaders-08-23-2024.csv"),
                      show_col_types = FALSE)$Symbol
  set.seed(seed)
  pool  <- na.omit(stock_info$ticker)
  names_all <- c(core, leaders, sample(pool, min(extra_stocks, length(pool))))
  names_all <- sort(unique(names_all[!is.na(names_all) & !grepl("Downloaded", names_all)]))
  names_all <- setdiff(names_all, excluded)
  
  # ---------------------------------------------------------------------------
  # 2. Download (Yahoo). `to` is exclusive, hence the + 1
  # ---------------------------------------------------------------------------
  get_one <- function(tk) {
    for (try in 1:3) {
      x <- tryCatch(suppressWarnings(quantmod::getSymbols(tk, from = begin, to = sample_end + 1,
                    periodicity = "daily", auto.assign = FALSE)), error = function(e) NULL)
      if (!is.null(x)) break
      Sys.sleep(try)
    }
    if (is.null(x) || nrow(x) == 0) return(NULL)
    adj <- as.numeric(quantmod::Ad(x)); cl <- as.numeric(quantmod::Cl(x))
    data.frame(ticker = tk, date = as.Date(zoo::index(x)), adj = adj, close = cl,
               open = as.numeric(quantmod::Op(x)) * adj / cl,      # open, adjusted like the close
               volume = as.numeric(quantmod::Vo(x)))
  }
  message("Downloading ", length(names_all), " stocks...")
  raw <- bind_rows(future_lapply(names_all, get_one, future.seed = TRUE)) %>%
    filter(is.finite(adj), adj > 0) %>% distinct(ticker, date, .keep_all = TRUE)
  message("No data for: ", paste(setdiff(names_all, raw$ticker), collapse = ", "))
  
  market_raw <- bind_rows(get_one("SPY"), get_one("^VIX"))
  if (n_distinct(market_raw$ticker) < 2) stop("SPY or VIX did not download. Run the script again.")
  dates <- sort(unique(market_raw$date[market_raw$ticker == "SPY"]))
  tks   <- sort(unique(raw$ticker))
  wide  <- function(col) {
    m <- matrix(NA_real_, length(dates), length(tks), dimnames = list(as.character(dates), tks))
    k <- raw$date %in% dates
    m[cbind(match(raw$date[k], dates), match(raw$ticker[k], tks))] <- raw[[col]][k]
    m
  }
  px <- list(dates = dates, tickers = tks, adj = wide("adj"), open = wide("open"),
             close = wide("close"), volume = wide("volume"),
             spy = market_raw %>% filter(ticker == "SPY") %>% select(date, value = adj),
             vix = market_raw %>% filter(ticker == "^VIX") %>% select(date, value = adj),
             n_requested = length(names_all), downloaded = Sys.time())
  saveRDS(px, price_file)
}
px <- readRDS(price_file)
Tn <- length(px$dates)

# -----------------------------------------------------------------------------
# 3. Universe filters, measured in each stock's own first min_history days
# -----------------------------------------------------------------------------
dollar_vol <- px$close * px$volume
first_days <- function(j) head(which(!is.na(px$adj[, j])), min_history)
univ <- bind_rows(lapply(seq_along(px$tickers), function(j) {
  d <- first_days(j)
  tibble(ticker = px$tickers[j], last_date = max(px$dates[!is.na(px$adj[, j])]), n_days = sum(!is.na(px$adj[, j])),
         price0 = median(px$close[d, j]), dvol0 = median(dollar_vol[d, j], na.rm = TRUE))
})) %>%
  # Delisted stocks are removed: a stock must still trade at the end of the sample
  # (within 5 trading days). This is survivorship bias; the paper has to disclose it.
  mutate(delisted = last_date < px$dates[Tn - 5],
         keep = !delisted & n_days >= min_history + 30 & price0 >= min_price & dvol0 >= min_dollar_vol) %>%
  left_join(stock_info, by = "ticker")

keep <- which(univ$keep)
for (f in c("adj", "open", "close", "volume")) px[[f]] <- px[[f]][, keep]
px$tickers <- px$tickers[keep]; dollar_vol <- dollar_vol[, keep]
info <- univ[keep, ]

# Industries: the screener covers NASDAQ names only, so use SEC industry codes for
# every stock when at least 90% have one. Otherwise fill the gaps and carry on.
source(file.path(code_dir, "earnings_dates.R"))
sic_file <- file.path(algo_dir, "company_info.csv")
sic <- tryCatch(if (nzchar(sec_email)) get_company_info(px$tickers, sec_email, sic_file) else
  if (file.exists(sic_file)) read.csv(sic_file) else stop("add SEC_EMAIL to ~/.Renviron"),
  error = function(e) { message("No SEC industry codes: ", conditionMessage(e)); NULL })
if (!is.null(sic)) {
  k <- match(info$ticker, sic$ticker); sec <- sic_sector(sic$sic[k]); ind <- sic$sic_industry[k]
  all_sic <- mean(!is.na(sec)) >= 0.9
  info$sector   <- if (all_sic) sec else coalesce(info$sector, sec)
  info$industry <- if (all_sic) ind else coalesce(info$industry, ind)
}
message(sprintf("Industry known for %d of %d stocks", sum(!is.na(info$industry)), nrow(info)))
px$ret <- rbind(NA, px$adj[-1, ] / px$adj[-Tn, ] - 1)
N <- length(px$tickers); n_pairs <- N * (N - 1) / 2
message(sprintf("%d stocks after filters -> %s candidate pairs", N, format(n_pairs, big.mark = ",")))

# -----------------------------------------------------------------------------
# 4. Scan every pair
# -----------------------------------------------------------------------------
set.seed(seed)
cutoffs <- sim_adf_cutoffs(px$adj)
cfg <- list(cutoffs = cutoffs, min_history = min_history, corr_min = corr_min, corr_days_prop = corr_days_prop,
            z_store = z_store, p_max = p_max, p_days_prop = p_days_prop, p_break = p_break,
            p_break_prop = p_break_prop, hl_range = hl_range, ic_horizon = ic_horizon,
            ic_window = ic_window)
adj <- px$adj
month_ends <- which(diff(as.integer(format(px$dates, "%Y%m"))) != 0)
month_ends <- month_ends[month_ends >= min_history]

# All pairs whose first leg is stock i
scan_anchor <- function(i) {
  sig <- list(); cnt <- numeric(length(month_ends)); fc <- rep(NA_real_, ncol(adj) - i)
  for (j in (i + 1):ncol(adj)) {
    ok <- which(!is.na(adj[, i]) & !is.na(adj[, j]))
    if (length(ok) < min_history + 30) next
    pa <- adj[ok, i]; pb <- adj[ok, j]
    cc <- expanding_cor(pa, pb)
    fc[j - i] <- cc[min_history]
    pos <- findInterval(month_ends, ok)
    cnt <- cnt + (pos >= min_history & cc[pmax(pos, 1)] >= corr_min)
    s <- pair_signals(pa, pb, cfg)
    if (!is.null(s)) {
      s[, "t"] <- ok[s[, "t"]]
      sig[[length(sig) + 1]] <- cbind(ia = i, ib = j, s)
    }
  }
  list(sig = do.call(rbind, sig), cnt = cnt, fc = fc)
}
message("Scanning pairs on ", n_workers, " workers...")
res <- future_lapply(sample(seq_len(N - 1)), scan_anchor, future.seed = TRUE, future.scheduling = 8)
sig <- as.data.frame(do.call(rbind, lapply(res, `[[`, "sig")))
if (!nrow(sig)) stop("No pair met the correlation rule. Loosen corr_min in 00_config.R.")
sig <- sig[order(sig$ia, sig$ib, sig$t), ]
pairs_formation <- Reduce(`+`, lapply(res, `[[`, "cnt"))
form_corr <- unlist(lapply(res, `[[`, "fc"))
rm(res)

# -----------------------------------------------------------------------------
# 5. Market timing: SPY momentum and VIX regime (same rules as entry_table)
# -----------------------------------------------------------------------------
market <- px$spy %>% rename(dates = date, SPY = value) %>%
  left_join(px$vix %>% rename(dates = date, VIX = value), by = "dates") %>%
  arrange(dates) %>% fill(VIX) %>%
  mutate(
    spy_velocity     = log(SPY / lag(SPY)),
    spy_acceleration = spy_velocity - lag(spy_velocity),
    vix_velocity     = coalesce(log(VIX / lag(VIX)), 0),
    vix_smooth       = roll_mean(vix_velocity, 5),
    vix_acceleration = vix_smooth - lag(vix_smooth),
    spy_signal = case_when(spy_acceleration > 0 ~ "momentum_expanding",
                           spy_acceleration < 0 ~ "momentum_contracting"),
    vix_regime = case_when(vix_acceleration > 0 ~ "volatility_expanding",
                           vix_acceleration < 0 ~ "volatility_contracting"),
    entry_signal = case_when(
      spy_signal == "momentum_expanding"   & vix_regime == "volatility_contracting" ~ "enter_long",
      spy_signal == "momentum_contracting" & vix_regime == "volatility_expanding"   ~ "enter_short",
      TRUE ~ "no_trade"),
    prev = lag(entry_signal, default = "no_trade"),
    combined_signal = case_when(
      entry_signal == "enter_long"  & prev != "enter_long"  ~ "BUY",
      entry_signal == "enter_short" & prev != "enter_short" ~ "SELL_SHORT",
      prev == "enter_long"  & entry_signal != "enter_long"  ~ "EXIT_LONG",
      prev == "enter_short" & entry_signal != "enter_short" ~ "EXIT_SHORT",
      TRUE ~ "HOLD")) %>%
  select(-prev)

# -----------------------------------------------------------------------------
# 6. Where the money is going, by industry. Trailing windows only.
# -----------------------------------------------------------------------------
strength <- sapply(seq_len(N), function(j) {
  p <- adj[, j]; ok <- which(!is.na(p)); out <- rep(NA_real_, Tn)
  if (length(ok) > 12) {
    x <- p[ok]; s <- roll_sd(x, 7)
    v <- (x - lag_n(x, 5)) / lag_n(s, 5)             # 5-day move in units of prior sd
    v[!is.finite(v)] <- NA; out[ok] <- v
  }
  out
})
signed <- sign(px$ret) * dollar_vol
sum_by_ind <- function(m) { m[is.na(m)] <- 0; t(rowsum(t(m), ind_id)) }
ind_id <- ifelse(is.na(info$industry), "Missing Name", info$industry)
cnt_m  <- sum_by_ind(!is.na(strength) * 1)
ind_strength <- sum_by_ind(strength) / ifelse(cnt_m > 0, cnt_m, NA)
ind_strength[, colnames(ind_strength) == "Missing Name"] <- NA
ind_flow <- apply(sum_by_ind(signed), 2, roll_sum, w = 21) / apply(sum_by_ind(dollar_vol), 2, roll_sum, w = 21)

sector_flow <- expand.grid(t = seq_len(Tn), industry = colnames(ind_strength), stringsAsFactors = FALSE) %>%
  mutate(dates = px$dates[t], strength = as.vector(ind_strength), dollar_flow = as.vector(ind_flow)) %>%
  group_by(t) %>%
  mutate(top10 = as.integer(coalesce(dense_rank(desc(strength)) <= 10, FALSE))) %>%
  group_by(industry) %>% arrange(t, .by_group = TRUE) %>%
  mutate(top10_share_21d = roll_mean(top10, 21)) %>%  # share of last 21 days in the top 10
  ungroup()

# -----------------------------------------------------------------------------
# 7. One row per pair-day signal, with everything known at that close
# -----------------------------------------------------------------------------
vol_shock <- sapply(seq_len(N), function(j) {        # volume jump in 30-day sds
  v <- px$volume[, j]; ok <- which(!is.na(v)); out <- rep(NA_real_, Tn)
  if (length(ok) > 31) { x <- v[ok]; r <- c(NA, diff(x)) / roll_sd(x, 30); r[!is.finite(r)] <- NA; out[ok] <- r }
  out
})
mom21 <- log(adj / rbind(matrix(NA, 21, N), adj[seq_len(Tn - 21), ]))
adv60 <- apply(dollar_vol, 2, function(v) { v[is.na(v)] <- 0; roll_mean(v, 60) })
fl <- function(col) matrix(sector_flow[[col]][order(match(sector_flow$industry, colnames(ind_strength)), sector_flow$t)], Tn)
k_ind <- match(ind_id, colnames(ind_strength))
m_top <- fl("top10"); m_share <- fl("top10_share_21d"); m_flow <- fl("dollar_flow")
at <- function(m, col) m[cbind(sig$t, col)]

side <- ifelse(sig$spread_z > 0, -1L, 1L)            # +1 = buy pair_one, sell pair_two
ibuy  <- ifelse(side > 0, sig$ia, sig$ib)
isell <- ifelse(side > 0, sig$ib, sig$ia)
is_trade <- abs(sig$spread_z) >= z_entry
signals <- sig %>%
  mutate(
    dates = px$dates[t], date = t,
    pair_one = px$tickers[ia], pair_two = px$tickers[ib], pair = paste(pair_one, pair_two, sep = "---"),
    Y = at(adj, ia), X = at(adj, ib), side = side, ibuy = ibuy, isell = isell,
    buy = px$tickers[ibuy], sell = px$tickers[isell],
    trade = ifelse(is_trade, paste("Buy", buy, "Sell", sell), "No Trade"),
    Y_signal = is_trade & side > 0, X_signal = is_trade & side < 0,
    price_current = at(adj, ibuy),
    industry = ind_id[ibuy], industry_sell = ind_id[isell],
    sector = coalesce(info$sector[ibuy], "Missing Name"),
    sector_sell = coalesce(info$sector[isell], "Missing Name"),
    regime = case_when(vol_pctl > 0.5 ~ "high_vol", vol_pctl <= 0.5 ~ "low_vol"),
    score_regime = case_when(is.na(score_pctl) ~ "no_score", score_pctl >= .90 ~ "perfect",
                             score_pctl >= .75 ~ "great", score_pctl >= .50 ~ "normal",
                             TRUE ~ "below_normal"),
    # features for modeling.R
    flow_buy_top10   = at(m_top, k_ind[ibuy]),   flow_sell_top10 = at(m_top, k_ind[isell]),
    flow_buy_share   = at(m_share, k_ind[ibuy]), flow_sell_share = at(m_share, k_ind[isell]),
    flow_buy_dollar  = at(m_flow, k_ind[ibuy]),  flow_sell_dollar = at(m_flow, k_ind[isell]),
    vol_shock_buy    = at(vol_shock, ibuy),
    mom21_buy        = at(mom21, ibuy),          mom21_sell = at(mom21, isell),
    pair_adv         = pmin(at(adv60, ibuy), at(adv60, isell)),
    same_industry    = as.integer(industry == industry_sell & industry != "Missing Name"),
    same_sector      = as.integer(sector == sector_sell & sector != "Missing Name"),
    signal_1 = as.integer(is_trade & quality == 1)) %>%
  left_join(market %>% select(dates, combined_signal), by = "dates") %>%
  mutate(signal_2 = as.integer(signal_1 == 1 & combined_signal == "BUY")) %>%
  group_by(dates, buy) %>% mutate(n_pairs_buy = sum(trade != "No Trade")) %>% ungroup()

saveRDS(px, file.path(data_dir, "panel.rds"))
saveRDS(market, file.path(data_dir, "market.rds"))
saveRDS(signals, file.path(data_dir, "signals.rds"))
saveRDS(list(info = info, sector_flow = sector_flow, n_pairs = n_pairs, N = N,
             n_requested = px$n_requested, cfg = cfg, run_start = run_start),
        file.path(data_dir, "universe.rds"))

# -----------------------------------------------------------------------------
# 8. Table 1 and the counts quoted in the text
# -----------------------------------------------------------------------------
desc_row <- function(name, x) { x <- x[is.finite(x)]
  tibble(Statistic = name, Mean = mean(x), `Std. dev.` = sd(x), Min = min(x), Median = median(x), Max = max(x)) }
table1 <- bind_rows(
  desc_row("Stocks per day", rowSums(!is.na(adj))),
  desc_row("Pairs per formation window", pairs_formation),
  desc_row("Daily log return (%)", 100 * log1p(as.vector(px$ret))),
  desc_row("Daily dollar volume ($m)", as.vector(dollar_vol) / 1e6),
  desc_row("Pair correlation (formation)", form_corr)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
save_table(table1, "table1_descriptive")
save_table(tibble(days = cutoffs$sizes, published_5pct = sapply(cutoffs$sizes, function(n) uniroot(function(s) adf_pval(s, n) - .05, c(-4.2, -3))$root),
                  corrected_5pct = cutoffs$cv[cutoffs$probs == .05, ]) %>% mutate(across(where(is.double), ~ round(.x, 2))), "adf_cutoffs")

save_table(tibble(
  item = c("Sample start", "Sample end", "Trading days", "Stocks requested", "Stocks with data",
           "Removed: stopped trading before the end", "Stocks after filters", "Candidate pairs", "Pairs meeting the correlation rule with |z| >= 1.5",
           "Pairs that ever trade (signal_1)", "Pair-day signals (|z| >= 2)", "signal_1 pair-days",
           "signal_2 pair-days", "Scan runtime (minutes)"),
  value = c(format(min(px$dates)), format(max(px$dates)), Tn, px$n_requested, nrow(univ), sum(univ$delisted), N, n_pairs,
            nrow(distinct(sig, ia, ib)), n_distinct(signals$pair[signals$signal_1 == 1]),
            sum(is_trade), sum(signals$signal_1), sum(signals$signal_2),
            round(as.numeric(difftime(Sys.time(), run_start, units = "mins")), 1))), "sample_counts")
plan(sequential)
