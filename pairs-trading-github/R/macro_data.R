# =============================================================================
# macro_data.R  -  macro data from FRED, one row per calendar day
# Weekly and monthly series sit on the date they were first released.
# Writes data_dir/macro_data.csv
# =============================================================================
suppressPackageStartupMessages({
  library(fredr); library(dplyr); library(tidyr); library(purrr); library(lubridate)
})
if (!exists("run_mode")) source("R/00_config.R")

if (!nzchar(fred_key)) stop("Add FRED_API_KEY=... to ~/.Renviron and restart R.")
fredr_set_key(fred_key)
start <- begin - 330                             # room for the longest change window
fetch_start <- start %m-% lubridate::years(2)    # extra history so YoY changes exist at `start`

# -----------------------------------------------------------------------------
# 1. Choose your variables: column name = FRED series ID
#    Comment out any line you don't want.
# -----------------------------------------------------------------------------

# Daily market series: known the same day, not revised
daily_factors <- c(
  # Rates
  fed_funds        = "DFF",           # effective fed funds rate
  ust_3m           = "DGS3MO",
  ust_2y           = "DGS2",
  ust_10y          = "DGS10",
  ust_30y          = "DGS30",
  # Yield curve
  term_10y2y       = "T10Y2Y",        # 10y minus 2y
  term_10y3m       = "T10Y3M",        # 10y minus 3m
  # Real rates and inflation expectations
  real_10y         = "DFII10",        # 10y TIPS yield (starts 2003)
  breakeven_10y    = "T10YIE",        # 10y breakeven inflation (starts 2003)
  infl_5y5y        = "T5YIFR",        # 5y-5y forward inflation (starts 2003)
  # Credit risk
  hy_spread        = "BAMLH0A0HYM2",  # high-yield OAS
  ig_spread        = "BAMLC0A0CM",    # investment-grade OAS
  baa_spread       = "BAA10Y",        # Moody's Baa minus 10y Treasury
  # Volatility and uncertainty
  vix              = "VIXCLS",
  policy_uncert    = "USEPUINDXD",    # economic policy uncertainty
  # Dollar and commodities
  usd_broad        = "DTWEXBGS",      # trade-weighted dollar (starts 2006)
  eurusd           = "DEXUSEU",
  usdjpy           = "DEXJPUS",
  oil_wti          = "DCOILWTICO",
  natgas           = "DHHNGSP"
)

# Weekly / monthly series: placed on the date they were first released
released_factors <- c(
  # Weekly
  jobless_claims    = "ICSA",          # initial claims
  continuing_claims = "CCSA",
  fin_conditions    = "NFCI",          # Chicago Fed financial conditions
  fin_stress        = "STLFSI4",       # St. Louis Fed financial stress
  fed_balance_sht   = "WALCL",         # Fed total assets (starts 2002)
  mortgage_30y      = "MORTGAGE30US",
  # Monthly: labor
  unemployment      = "UNRATE",
  payrolls          = "PAYEMS",
  job_openings      = "JTSJOL",        # JOLTS (starts Dec 2000)
  sahm_rule         = "SAHMREALTIME",  # real-time recession indicator
  # Monthly: inflation
  cpi               = "CPIAUCSL",
  core_cpi          = "CPILFESL",
  core_pce          = "PCEPILFE",
  # Monthly: activity
  indpro            = "INDPRO",        # industrial production
  capacity_util     = "TCU",
  retail_sales      = "RSAFS",
  housing_starts    = "HOUST",
  activity_index    = "CFNAI",         # Chicago Fed national activity index
  # Monthly: sentiment and money
  consumer_sent     = "UMCSENT",
  m2                = "M2SL"
)

# Series to convert from levels to growth rates (others stay as levels)
#   "yoy" = % change vs 12 months earlier, "mom" = % change vs 1 month earlier
transforms <- c(
  payrolls        = "yoy",
  cpi             = "yoy",
  core_cpi        = "yoy",
  core_pce        = "yoy",
  indpro          = "yoy",
  retail_sales    = "yoy",
  m2              = "yoy",
  fed_balance_sht = "yoy",
  usd_broad       = "yoy",
  oil_wti         = "yoy",
  natgas          = "yoy"
)


# -----------------------------------------------------------------------------
# 2. Helper functions
# -----------------------------------------------------------------------------

transform_for <- function(name) {
  if (name %in% names(transforms)) transforms[[name]] else "level"
}

# Percent change vs the latest value at least `months` earlier.
# Works for daily, weekly and monthly data (handles weekends, uneven spacing).
pct_change <- function(df, months) {
  df |>
    mutate(prev_date = date %m-% months(months)) |>
    left_join(df |> select(prev_ref = date, prev = value),
              join_by(closest(prev_date >= prev_ref))) |>
    mutate(value = value / prev - 1) |>
    select(-prev_date, -prev_ref, -prev)
}

apply_transform <- function(df, how) {
  switch(how,
         level = df,
         yoy   = pct_change(df, 12),
         mom   = pct_change(df, 1),
         stop("Unknown transform: ", how))
}

# Daily series: value on its own date
get_daily <- function(name, id) {
  fredr(id, observation_start = fetch_start) |>
    filter(!is.na(value)) |>
    select(date, value) |>
    arrange(date) |>
    apply_transform(transform_for(name)) |>
    filter(!is.na(value)) |>
    transmute(date, !!name := value)
}

# Weekly/monthly series: first-release value placed on its release date
get_released <- function(name, id) {
  raw <- fredr(id,
               observation_start = fetch_start,
               realtime_start    = as.Date("1776-07-04"),
               realtime_end      = as.Date("9999-12-31"),
               output_type       = 4) |>        # initial release only
    filter(!is.na(value)) |>
    arrange(date)
  
  # Observations older than ALFRED's vintage history all share the first
  # vintage date. For those, estimate the release date as reference date plus
  # a typical publication lag (90th percentile of observed lags, else 45 days).
  first_vintage <- min(raw$realtime_start)
  real_lags     <- as.numeric(raw$realtime_start - raw$date)[raw$realtime_start > first_vintage]
  fallback_lag  <- if (length(real_lags) >= 5) ceiling(quantile(real_lags, 0.9, names = FALSE)) else 45
  
  raw |>
    mutate(release_date = if_else(realtime_start == first_vintage,
                                  date + fallback_lag,
                                  realtime_start)) |>
    select(date, value, release_date) |>
    apply_transform(transform_for(name)) |>   # on reference months, before release-dating
    filter(!is.na(value)) |>
    group_by(release_date) |>
    slice_max(date, n = 1) |>                 # if several came out together, keep the latest
    ungroup() |>
    transmute(date = release_date, !!name := value)
}

# Skip a series with a message instead of stopping the whole build
safely_get <- function(f) {
  function(name, id) {
    tryCatch(f(name, id), error = function(e) {
      message("Skipping ", name, " (", id, "): ", conditionMessage(e))
      NULL
    })
  }
}


# -----------------------------------------------------------------------------
# 3. Download everything and build one daily table
# -----------------------------------------------------------------------------

calendar <- tibble(date = seq(fetch_start, sample_end, by = "day"))

pieces <- c(
  imap(daily_factors,    ~ safely_get(get_daily)(.y, .x)),
  imap(released_factors, ~ safely_get(get_released)(.y, .x))
) |>
  compact()

macro <- reduce(pieces, left_join, by = "date", .init = calendar) |>
  arrange(date) |>
  fill(everything(), .direction = "down") |>   # carry forward until the next value
  filter(date >= start)

# Missing values per factor (series that start after `start` show up here)
macro |>
  summarise(across(-date, ~ sum(is.na(.x)))) |>
  pivot_longer(everything(), names_to = "factor", values_to = "n_missing") |>
  arrange(desc(n_missing)) |>
  print(n = Inf)

head(macro)
min(macro$date)
max(macro$date)


write.csv(macro, file.path(data_dir, "macro_data.csv"), row.names = FALSE)
