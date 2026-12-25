# No leg to hedge on? Generating trading signals with traditional pair trading at scale

Code, results and paper for a study of pairs trading used only as a stock-picking signal: when two related stocks drift apart,
the relatively cheap one is bought and nothing is sold short.

**Main finding:** the strategy beat SPY from November 2024 to November 2026, but there is no evidence that the pair signal is why.

| After 5 bps costs | Strategy | SPY | Random pairs |
|---|---|---|---|
| Yearly return | 20.95% | 12.96% | 15.36% |
| Sharpe ratio | 0.92 | 0.74 | 0.60 |

- About 12% of random-pair portfolios did at least as well.
- The gap between the two stocks closed within 60 days for 32.3% of new signals and 33.9% of random pairs.
- Bought stocks earned 0.14% more than similar stocks over 20 days (95% interval -0.69% to 0.97%).

![Cumulative return](results/paper/figure1_cumulative_pnl.png)

The paper is in [`paper/`](paper/), tables and figures are in [`results/paper/`](results/paper/).

## Setup
1. Install R 4.3 or later and the packages:
   ```r
   install.packages(c("dplyr", "tidyr", "readr", "purrr", "tibble", "lubridate", "ggplot2", "quantmod",
     "future.apply", "fredr", "httr2", "jsonlite", "officer", "flextable"))
   ```
2. Add your own keys to `~/.Renviron` (see `.Renviron.example`) and restart R. A FRED key is free, and the SEC asks for a contact email.
3. Add the two input files described in [`data/README.md`](data/README.md).

## Run
Open `pairs-trading.Rproj`, then:
```r
source("R/run_all.R")        # the paper sample
source("R/run_history.R")    # the same rules on 2010-2024 (not yet reported in the paper)
```

| Script | Does |
|---|---|
| `00_config.R` | every setting |
| `functions.R`, `earnings_dates.R` | shared functions |
| `01_data_signals.R` | prices, pairs, signals, industries |
| `02_backtest.R` | portfolio backtest, bootstrap, robustness |
| `05_signal_study.R` | returns after every signal, matched stocks |
| `macro_data.R`, `modeling.R` | macro data and return forecasts |
| `03_export_trades.R`, `04_paper_tables.R` | current signals; all tables in one Word file |
| `run_history.R`, `06_history_summary.R` | the same rules in earlier years |

## Limitations
The sample is short and includes only stocks that survived, partly chosen by hand. See the paper for details.
This is research, not investment advice.
