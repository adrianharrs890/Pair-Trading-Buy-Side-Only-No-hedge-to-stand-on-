# =============================================================================
# 00_config.R  -  every setting in one place. All other scripts source this file.
# =============================================================================

# "paper" = fixed sample ending on paper_end, so the tables never move
# "live"  = data up to today, for current trades
# "hist_2024-11-17" etc. = earlier two-year samples; run_history.R sets these
run_mode  <- Sys.getenv("RUN_MODE", "paper")
paper_end <- as.Date("2026-11-17")

# ---- Paths (relative to the project folder) ----------------------------------
if (!file.exists("R/00_config.R")) stop("Open pairs-trading.Rproj, or set the working directory to the project folder.")
code_dir    <- "R"
algo_dir    <- "data"                                  # input files and downloads (not in git)
results_dir <- "results"
data_dir <- file.path(algo_dir, paste0("data_", run_mode))
out_dir  <- file.path(results_dir, run_mode)
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir,  showWarnings = FALSE, recursive = TRUE)

# ---- Credentials: read from your own ~/.Renviron, never written here ---------
fred_key  <- Sys.getenv("FRED_API_KEY")
sec_email <- Sys.getenv("SEC_EMAIL")

# ---- Sample ------------------------------------------------------------------
years      <- 2
sample_end <- if (run_mode == "paper") paper_end else if (grepl("^hist_", run_mode)) as.Date(sub("^hist_", "", run_mode)) else Sys.Date()
begin      <- sample_end - round(365 * years)
seed       <- 2026                 # makes the random stock draw reproducible

# ---- Universe ----------------------------------------------------------------
extra_stocks   <- 300              # random NASDAQ names added to the core list
min_price      <- 5                # measured in each stock's first min_history days
min_dollar_vol <- 1e6              # median daily dollar volume, same window

# ---- Signal rule ----------------------------------------------------------
min_history    <- 60               # formation window: no signals before this day
corr_min       <- 0.90             # "current" (expanding) correlation
corr_days_prop <- 0.80             # ... on at least 80% of the last 30 days
z_entry        <- 2
z_store        <- 1.5              # keep rows from here up, for the robustness grid
p_max          <- 0.05             # ADF p-value today
p_days_prop    <- 0.80             # ... and on at least 80% of the last 30 days
p_break        <- 0.20             # "breakdown" p-value ...
p_break_prop   <- 0.05             # ... on at most 5% of the last 30 days
hl_range       <- c(3, 80)         # rolling half-life in days
ic_horizon     <- 45               # spread change horizon for the rolling IC
ic_window      <- 61

# ---- Backtest ----------------------------------------------------------------
primary_legs <- "long_only"        # the pair gives the signal, only the cheap stock is bought.
                                   # "long_short" (also sell the other leg) is the comparison
z_exit       <- 0                  # close when the spread is back at its mean
max_hold     <- 60                 # trading days
exec_delay   <- 1                  # signal at close t, trade at close t + 1
costs_bps    <- c(5, 10)           # per dollar traded, one way
base_cost    <- 5                  # used for the pair-level and robustness tables
capital      <- 100000             # dollars, for the P&L line only
holdout_days <- 126                # last 6 months, reported separately
holding_periods <- c(1, 3, 5, 7, 14, 21, 30, 45, 60)

n_boot  <- 10000                   # stationary bootstrap resamples
n_null  <- 200                     # random-pair and shuffled-entry draws
fdr     <- 0.05

grid_entry     <- c(1.5, 2, 2.5, 3)
grid_exit      <- c(0, 0.5, 1)
grid_hold      <- c(20, 40, 60)
grid_formation <- c(60, 126, 252, Inf)     # Inf = expanding (baseline)
grid_trading   <- c(10, 20, 40, 60)

# ---- Signal study (05) -------------------------------------------------------
study_horizons <- c(1, 5, 10, 20, 40, 60)   # trading days after entry
fresh_gap      <- 20               # a signal is "new" if the pair had none for this many days
n_match        <- 5                # comparison stocks per signal

# ---- Earlier samples (run_history.R) -----------------------------------------
# Same length and same rules as the paper sample, and none of them overlap it.
hist_ends      <- as.Date(paste0(seq(2012, 2024, 2), "-11-17"))

# ---- Regression --------------------------------------------------------------
# Return above SPY of the stock bought. Horizons with fewer than min_windows
# separate windows are reported but never called significant.
min_windows    <- 10
day_returns    <- c(5, 10, 20)
filter_horizon <- 20               # forecast used to accept or skip a trade in Table 4
wf_first_train <- 252              # first out-of-sample day
wf_refit       <- 21               # refit monthly
macro_lag_days <- 1                # FRED daily series are published the next day

n_workers <- as.integer(Sys.getenv("N_WORKERS", max(1, parallel::detectCores() - 1)))
