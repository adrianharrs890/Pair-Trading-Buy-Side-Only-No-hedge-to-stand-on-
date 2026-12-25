# =============================================================================
# run_history.R  -  the same rules on 2010-2024, years that were not used to
# build the strategy. Seven separate two-year samples, each run exactly like the
# paper sample. A sample that is already finished is skipped, so an interrupted
# run can simply be started again.
#
#   source("R/run_history.R")
#
# The rules are saved on the first run. If you change them later, the script says
# so: at that point the earlier years are no longer an untouched test.
# =============================================================================
source("R/00_config.R")
hist_dir <- file.path(results_dir, "history"); dir.create(hist_dir, showWarnings = FALSE)

rules <- c("years", "seed", "extra_stocks", "min_price", "min_dollar_vol", "min_history", "corr_min", "corr_days_prop", "z_entry", "p_max", "p_days_prop",
           "p_break", "p_break_prop", "hl_range", "primary_legs", "z_exit", "max_hold", "exec_delay", "base_cost")
now <- data.frame(rule = rules, value = sapply(rules, function(r) paste(get(r), collapse = " to ")))
f <- file.path(hist_dir, "frozen_rules.csv")
if (!file.exists(f)) { now$fixed_on <- format(Sys.time(), "%Y-%m-%d %H:%M"); write.csv(now, f, row.names = FALSE) } else {
  old <- read.csv(f, colClasses = "character"); ch <- now$rule[now$value != old$value[match(now$rule, old$rule)]]
  if (length(ch)) stop("These rules changed after the first run on earlier years: ", paste(ch, collapse = ", "),
                       ".\nPut them back in 00_config.R. To start over on purpose, move results/history and the data/data_hist_ folders elsewhere, and report it in the paper.", call. = FALSE)
}

old_mode <- Sys.getenv("RUN_MODE", NA)
rscript <- file.path(R.home("bin"), "Rscript")
for (e in as.character(hist_ends)) {
  Sys.setenv(RUN_MODE = paste0("hist_", e)); d <- file.path(algo_dir, paste0("data_hist_", e)); message("\n=== two years to ", e, " ===")
  for (s in list(c("01_data_signals.R", "signals.rds"), c("02_backtest.R", "backtest.rds"), c("05_signal_study.R", "study.rds"))) {
    if (file.exists(file.path(d, s[2]))) { message("    ", s[1], ": already done"); next }
    message(">>> ", s[1])
    if (system2(rscript, shQuote(file.path(code_dir, s[1]))) != 0) {
      message("    ", s[1], " did not finish for ", e, "; the summary will say so.")
      if (s[1] == "01_data_signals.R") break               # nothing to test without signals
    }
  }
}
if (is.na(old_mode)) Sys.unsetenv("RUN_MODE") else Sys.setenv(RUN_MODE = old_mode)
if (system2(rscript, shQuote(file.path(code_dir, "06_history_summary.R"))) != 0) stop("06_history_summary.R failed. See the message above.", call. = FALSE)
