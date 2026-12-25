# Data

Nothing in this folder is in the repository except this file. Before the first run, add:

| File | Source | Columns used |
|---|---|---|
| `nasdaq_screener.csv` | Stock screener export from nasdaq.com | Symbol, Sector, Industry |
| `all-us-exchanges-volume-leaders-08-23-2024.csv` | Volume leaders export from barchart.com, August 23, 2024 | Symbol |

The scripts download everything else: prices (Yahoo Finance), macro series (FRED), industry codes and earnings dates (SEC EDGAR)
and factor returns (Ken French's data library). A screener exported on another day will give a different random draw of stocks,
so results will not match the paper exactly.
