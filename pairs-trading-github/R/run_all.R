# =============================================================================
# run_all.R  -  runs every step in order
#
#   Paper tables:   source("R/run_all.R")
#   Earlier years:  source("R/run_history.R")
#   Today's trades: Sys.setenv(RUN_MODE = "live"), then source("R/run_all.R")
# =============================================================================
source("R/00_config.R")
if (run_mode == "live") unlink(file.path(data_dir, c("prices.rds", "earnings_dates.csv")))   # live = fresh data

step <- function(file) {
  message("\n>>> ", file); t0 <- Sys.time()
  code <- system2(file.path(R.home("bin"), "Rscript"), shQuote(file.path(code_dir, file)))   # a clean session per step
  if (code != 0) stop(file, " failed. Fix the message above and run it again on its own.", call. = FALSE)
  message("    ", round(difftime(Sys.time(), t0, units = "mins"), 1), " minutes")
}
step("01_data_signals.R")
if (run_mode == "live" || !file.exists(file.path(data_dir, "macro_data.csv"))) step("macro_data.R")
step("02_backtest.R")
step("05_signal_study.R")
step("modeling.R")
step("03_export_trades.R")
step("04_paper_tables.R")
