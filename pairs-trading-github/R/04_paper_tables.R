# =============================================================================
# 04_paper_tables.R  -  puts every table and figure into one Word file, in the
# order and numbering of the paper, ready to copy across. Run it last.
# =============================================================================
suppressPackageStartupMessages({ library(officer); library(flextable); library(dplyr) })
if (!exists("run_mode")) source("R/00_config.R")

legs_txt <- c(long_short = "long-short pairs", long_only = "buy side only")
other <- setdiff(names(legs_txt), primary_legs)
net <- sprintf("net of %g bps per dollar traded", base_cost)
items <- list(
  c("t", "sample_counts", "Counts quoted in the text", ""),
  c("t", "table1_descriptive", "Table 1. Descriptive statistics", sprintf("Formation correlation uses each pair's first %d common days. Pairs per formation window counts pairs with expanding correlation of at least %.2f at each month end.", min_history, corr_min)),
  c("t", "table2_portfolio", paste0("Table 2. Out-of-sample portfolio performance (", legs_txt[primary_legs], ")"), sprintf("Returns are per dollar of gross exposure, equal weight across open pairs, traded at the close after the signal. Annualized returns are arithmetic. Confidence intervals use %s stationary-bootstrap resamples. Returns above SPY are measured on days with an open position. For the benchmarks, brackets show the 95%% range across %d draws.", format(n_boot, big.mark = ","), n_null)),
  c("t", paste0("table2b_portfolio_", other), paste0("Table 2b. Portfolio performance (", legs_txt[other], ")"), "For comparison: the same signals under the alternative way of trading them."),
  c("t", "table2c_significance_tests", "Table 2c. Significance tests", "Buy-side returns are tested against SPY on the days a position is open, long-short returns against zero. Reality Check and SPA cover every threshold setting tried."),
  c("f", "figure1_cumulative_pnl", "Figure 1. Cumulative return against random pairs"),
  c("f", "figure2_drawdown", "Figure 2. Drawdown"), c("f", "figure3_example_pair", "Figure 3. Example pair with entry and exit"),
  c("t", "table3_pair_sharpe", "Table 3. Distribution of pair-level Sharpe ratios", paste0("Pair Sharpe ratios are ", net, if (primary_legs == "long_only") " and above SPY", ". Significance is one-sided with Newey-West t-statistics. Pairs that never trade count as not significant. All pairs and random pairs use the entry rule without the quality filters.")),
  c("f", "figure4_pair_sharpe", "Figure 4. Pair-level Sharpe ratios"),
  c("t", "table4_regression", "Table 4. Does the forecast improve the rule?", sprintf("The rule is traded with and without a filter: a trade is skipped when the %d-day forecast of its return above SPY is not positive. Refitted every %d days on past data only. Brackets are bootstrap 95%% intervals.", filter_horizon, wf_refit)),
  c("t", "table4b_horizons", "Table 4b. Forecast accuracy by horizon", "Return above SPY of the stock being bought. Independent windows = out-of-sample days divided by horizon."),
  c("t", "table4c_coefficients", "Table 4c. Regression coefficients", "Effect on the return above SPY, in percent, with 95% Driscoll-Kraay intervals."),
  c("t", "table5_factors", paste0("Table 5. Factor regressions (", legs_txt[primary_legs], ")"), "Coefficients with Newey-West t-statistics in brackets."),
  c("t", paste0("table5b_factors_", other), paste0("Table 5b. Factor regressions (", legs_txt[other], ")"), ""),
  c("t", "table6_after_signal", "Table 6. Returns after a signal", "Percent, with t-statistics in brackets that allow for shared dates and overlapping returns. The average stock is the equal-weighted mean of the universe."),
  c("f", "figure7_after_signal", "Figure 7. Average return after a new signal, with 95% bands"),
  c("t", "table6b_gap_closing", "Table 6b. How often the gap closes", "Share of signals whose z-score returns to its mean. Random pairs are pairs drawn at random that also reach the entry threshold."),
  c("t", "table7_matched", "Table 7. Bought stocks against similar stocks", sprintf("Each stock is compared with the %d closest stocks that had no signal that day, matched on 5-, 21- and 60-day return, volatility and dollar volume, preferring the same sector. T-statistics in brackets.", n_match)),
  c("t", "table7b_match_quality", "Table 7b. Match quality", "Average rank score within the day (0 = typical stock, 1 = about the 84th percentile)."),
  c("t", "table8_cross_section", "Table 8. Daily cross-sectional regressions", "Average daily coefficients in percent, t-statistics in brackets. Characteristics are rank scores."),
  c("t", "robust_filters", "Table A0. What each filter adds", paste0(net, ". The interval is for the Sharpe ratio above SPY.")),
  c("t", "adf_cutoffs", "Table A0b. ADF 5% cut-offs", "Corrected cut-offs come from simulating this exact test on the sample's own returns with the order of days shuffled."),
  c("t", "robust_parameters", "Table A1. Entry, exit and holding thresholds", net), c("f", "figure5_parameter_heatmap", "Figure 5. Net Sharpe by threshold"),
  c("t", "robust_formation", "Table A2. Formation and trading windows", net), c("f", "figure6_formation_heatmap", "Figure 6. Net Sharpe by formation and trading window"),
  c("t", "robust_subperiods", "Table A3. Sub-periods and volatility regimes", net), c("t", "robust_sectors", "Table A4. Sectors", "Within and cross sector first, then the sector of the stock bought."),
  c("t", "robust_costs", "Table A5. Trading costs", "The break-even cost is in Table 2c."), c("t", "robust_execution", "Table A6. Execution timing", net),
  c("t", "robust_hedge", "Table A7. Hedge ratio", net), c("t", "robust_capacity", "Table A8. Liquidity and capacity", "Capacity assumes 1% of average daily volume in the stock traded."),
  c("t", "holding_period_overall", "Table A9. Fixed holding periods", "Dates are resampled together with all their signals. Sharpe is per trade, not annualized."))

cap <- function(x) fpar(ftext(x, fp_text(bold = TRUE, font.size = 11, font.family = "Times New Roman")), fp_p = fp_par(keep_with_next = TRUE))
hist_dir <- file.path(results_dir, "history")
items <- c(items, list(
  c("t", "table9_history", "Table 9. The same rules in earlier years", "Seven two-year samples from November 2010 to November 2024, with the rules fixed in advance. Only surviving stocks are available, which flatters every buy-side portfolio, so compare the strategy with random pairs and not with SPY."),
  c("f", "figure8_history", "Figure 8. Net Sharpe ratio by period, against random pairs"),
  c("t", "table9b_history_signals", "Table 9b. Signals in earlier years, pooled", "T-statistics in brackets.")))
doc <- read_docx(); missing <- character(0)
for (it in items) {
  f <- file.path(if (grepl("history", it[2])) hist_dir else out_dir, paste0(it[2], if (it[1] == "t") ".csv" else ".png"))
  if (!file.exists(f)) { missing <- c(missing, it[2]); next }
  if (it[1] == "f") {
    hd <- as.integer(readBin(f, "raw", 24)[17:24]) * 256^c(3:0, 3:0)      # size from the PNG header
    d <- c(sum(hd[5:8]), sum(hd[1:4])); w <- 6.5
    doc <- doc %>% body_add_fpar(cap(it[3])) %>% body_add_img(f, width = w, height = w * d[1] / d[2])
    next
  }
  x <- read.csv(f, check.names = FALSE, colClasses = "character", na.strings = NULL)
  if (it[2] == "holding_period_overall") x <- x[c("signal", "legs", "holding_days", "n_trades", "n_dates", "avg_return_pct", "sharpe", "sharpe_lower", "win_ratio", "strategy_flag")]
  names(x) <- gsub("_", " ", names(x)); x[] <- lapply(x, function(v) gsub("_", " ", v))
  ft <- flextable(x) %>% theme_booktabs() %>% font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = if (ncol(x) > 6) 8 else 9, part = "all") %>% align(j = -1, align = "right", part = "all") %>%
    padding(padding = 2, part = "all") %>% autofit() %>% fit_to_width(6.5)
  doc <- doc %>% body_add_fpar(cap(it[3])) %>% body_add_flextable(ft)
  if (nzchar(it[4])) doc <- doc %>% body_add_fpar(fpar(ftext(paste("Notes:", it[4]), fp_text(italic = TRUE, font.size = 8.5, font.family = "Times New Roman"))))
  doc <- doc %>% body_add_par("")
}
print(doc, target = file.path(out_dir, "paper_tables.docx"))
if (length(missing)) message("Not available yet: ", paste(missing, collapse = ", "))
message("Saved ", file.path(out_dir, "paper_tables.docx"))
