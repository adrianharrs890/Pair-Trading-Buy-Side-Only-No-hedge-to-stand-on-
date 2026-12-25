# =============================================================================
# 06_history_summary.R  -  pools the earlier samples made by run_history.R
# Writes Tables 9 and 9b and Figure 8 to results/history.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(purrr); library(tibble); library(ggplot2) })
source("R/00_config.R")
source(file.path(code_dir, "functions.R")); set.seed(seed)
out_dir <- file.path(results_dir, "history"); dir.create(out_dir, showWarnings = FALSE)

path <- function(e, f) file.path(algo_dir, paste0("data_hist_", e), f)
ends <- as.character(hist_ends); has <- file.exists(path(ends, "backtest.rds"))
if (!any(has)) stop("No finished samples. Run run_history.R first.")
if (any(!has)) message("Not finished, left out of the pooled row: samples ending ", paste(ends[!has], collapse = ", "))
B <- setNames(lapply(ends[has], function(e) readRDS(path(e, "backtest.rds"))), ends[has])

sr <- function(r) { v <- perf(r)["sharpe"]; unname(v) }
line <- function(period, r, spy, alt, rnd, trades, stocks) {
  idx <- boot_index(length(r), 5000, max(opt_block(r), 2)); ci <- ci95(boot_perf(r, idx)$sharpe); nul <- apply(rnd, 2, sr)
  tibble(Period = period, Stocks = stocks, Trades = trades, `Return (%)` = fmt(100 * perf(r)["ann_return"], 1), `SPY (%)` = fmt(100 * perf(spy)["ann_return"], 1),
         `Random pairs (%)` = fmt(100 * 252 * mean(rnd), 1), Sharpe = fmt(sr(r)), `95% interval` = sprintf("[%s, %s]", fmt(ci[1]), fmt(ci[2])),
         `Random Sharpe` = fmt(mean(nul, na.rm = TRUE)), `p vs random` = fmt((1 + sum(nul >= sr(r), na.rm = TRUE)) / (1 + sum(is.finite(nul)))),
         `Both legs (%)` = fmt(100 * perf(alt)["ann_return"], 1))
}
rows <- imap_dfr(B, function(b, e) line(paste(format(min(b$dates), "%b %Y"), "to", format(max(b$dates), "%b %Y")), b$main, b$spy, b$alt, b$random, nrow(b$trades), as.character(b$n_stocks)))
cat1 <- function(k) unlist(lapply(B, `[[`, k), use.names = FALSE)
all <- line("All earlier years", cat1("main"), cat1("spy"), cat1("alt"), do.call(rbind, lapply(B, `[[`, "random")), sum(sapply(B, function(b) nrow(b$trades))), "")
p <- file.path(algo_dir, "data_paper", "backtest.rds")
paper <- if (file.exists(p)) { b <- readRDS(p); if (!is.null(b$random)) line("Paper sample (used to build it)", b$main, b$spy, b$alt, b$random, nrow(b$trades), as.character(b$n_stocks)) }
if (any(!has)) rows <- bind_rows(rows, tibble(Period = paste("Two years to", ends[!has], "(too few trades or no data)")))
table9 <- bind_rows(rows, all, paper) %>% mutate(across(everything(), ~ ifelse(is.na(.x), "", as.character(.x))))
save_table(table9, "table9_history")

# Pooled signal study. A gap in the day count keeps the samples apart.
S <- ends[file.exists(path(ends, "study.rds"))]
if (length(S)) {
  st <- lapply(seq_along(S), function(k) { x <- readRDS(path(S[k], "study.rds")); o <- 1000 * k
    list(study = mutate(x$study, t = t + o), cheap = mutate(x$cheap, t = t + o)) })
  stu <- bind_rows(lapply(st, `[[`, "study")); mc <- bind_rows(lapply(st, `[[`, "cheap"))
  cell <- function(x, t, h) { s <- dk_mean(x, t, h); if (is.na(s["mean"])) "" else sprintf("%.2f (%.2f)", 100 * s["mean"], s["t"]) }
  save_table(map_dfr(study_horizons, function(hh) { d <- stu[stu$h == hh, ]; f <- d[d$fresh, ]; q <- d[d$quality == 1, ]
    tibble(`Days held` = hh, `Cheap vs average stock (%)` = cell(d$cheap - d$avg, d$t, hh), `Expensive vs average stock (%)` = cell(d$dear - d$avg, d$t, hh),
           `Cheap minus expensive (%)` = cell(d$cheap - d$dear, d$t, hh), `New signals: cheap vs average (%)` = cell(f$cheap - f$avg, f$t, hh),
           `Passed filters: cheap vs average (%)` = cell(q$cheap - q$avg, q$t, hh), `Cheap vs matched stocks (%)` = cell(mc[[paste0("d", hh)]], mc$t, hh)) }), "table9b_history_signals")
}

fg <- imap_dfr(B, function(b, e) { n <- apply(b$random, 2, sr); tibble(period = paste0(format(min(b$dates), "%Y"), "-", format(max(b$dates), "%Y")), s = sr(b$main),
                                                                       lo = quantile(n, .025, na.rm = TRUE), hi = quantile(n, .975, na.rm = TRUE), mid = median(n, na.rm = TRUE)) })
g <- ggplot(fg, aes(period)) + geom_hline(yintercept = 0, colour = "grey60", linewidth = .3) +
  geom_linerange(aes(ymin = lo, ymax = hi, colour = "Random pairs (median and 95% range)"), linewidth = 5, alpha = .35) +
  geom_point(aes(y = mid, colour = "Random pairs (median and 95% range)"), size = 2) + geom_point(aes(y = s, colour = "Strategy"), size = 3.5) +
  scale_colour_manual(values = c(Strategy = "#257de0", `Random pairs (median and 95% range)` = "#666666")) + labs(x = NULL, y = "Net Sharpe ratio") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "top", legend.title = element_blank())
for (x in c("png", "pdf")) ggsave(file.path(out_dir, paste0("figure8_history.", x)), g, width = 6.5, height = 3.6, dpi = 300, bg = "white")
message("Earlier-years summary is in ", out_dir)
