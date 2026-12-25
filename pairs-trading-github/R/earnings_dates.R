# =============================================================================
# Historical earnings-release dates from SEC EDGAR (free, no API key)
#
# How it works:
#   When a US public company releases earnings, it files an 8-K containing
#   Item 2.02 ("Results of Operations and Financial Condition"). This script
#   reads each company's filing history from EDGAR's free submissions API and
#   keeps every 8-K that includes Item 2.02. The filing date is the release date.
#
# Packages: httr2, jsonlite
#   install.packages(c("httr2", "jsonlite"))
#
# Usage (in RStudio or an R console):
#   source("earnings_dates.R")
#
#   # A few tickers
#   df <- get_earnings_dates(c("AAPL", "MSFT", "NVDA"),
#                            email = "you@example.com",
#                            start = "2015-01-01", end = "2024-12-31")
#
#   # Tickers from a text file (one per line)
#   tickers <- readLines("tickers.txt")
#   df <- get_earnings_dates(tickers, email = "you@example.com")
#
#   # Every company in the SEC ticker list (~10,000; roughly 30-60 minutes).
#   # Results are written to the CSV as it goes; resume = TRUE skips tickers
#   # already in the CSV, so an interrupted run picks up where it stopped.
#   df <- get_earnings_dates("ALL", email = "you@example.com", resume = TRUE)
#
# Output columns:
#   ticker, cik, company, filing_date, report_date, acceptance_datetime,
#   form, items, accession_number, filing_url
#
#   filing_date          date the 8-K was filed (= release date in almost all cases)
#   report_date          "date of report" on the 8-K (usually the same day)
#   acceptance_datetime  timestamp EDGAR accepted the filing, as EDGAR gives it;
#                        useful for telling pre-market from after-close releases
#
# SEC rules: identify yourself (your email goes in the User-Agent) and stay
# under 10 requests/second. The script throttles itself to 8/second.
# =============================================================================

library(httr2)
library(jsonlite)

.ticker_list_url <- "https://www.sec.gov/files/company_tickers.json"
.submissions_url <- "https://data.sec.gov/submissions/%s"
.archive_url     <- "https://www.sec.gov/Archives/edgar/data/%s/%s/%s"

.output_cols <- c("ticker", "cik", "company", "filing_date", "report_date",
                  "acceptance_datetime", "form", "items", "accession_number",
                  "filing_url")

# Polite GET returning parsed JSON (or NULL on 404)
.fetch_json <- function(url, user_agent) {
  resp <- request(url) |>
    req_user_agent(user_agent) |>
    req_throttle(rate = 8, realm = "sec.gov") |>
    req_retry(
      max_tries = 5,
      is_transient = function(resp) resp_status(resp) %in% c(403, 429, 500, 502, 503, 504),
      backoff = function(attempt) 2^attempt * 2
    ) |>
    req_timeout(30) |>
    req_error(is_error = function(resp) FALSE) |>
    req_perform()
  
  status <- resp_status(resp)
  if (status == 404) return(NULL)
  if (status >= 400) stop(sprintf("HTTP %s for %s", status, url))
  fromJSON(resp_body_string(resp), simplifyVector = TRUE)
}

# Data frame of ticker, cik, title from the SEC's ticker file
load_ticker_map <- function(user_agent) {
  x <- .fetch_json(.ticker_list_url, user_agent)
  data.frame(
    ticker = toupper(vapply(x, function(r) r$ticker, character(1))),
    cik    = vapply(x, function(r) as.numeric(r$cik_str), numeric(1)),
    title  = vapply(x, function(r) r$title, character(1)),
    stringsAsFactors = FALSE
  )
}

# EDGAR stores filings as parallel arrays; turn them into a data frame
.block_to_df <- function(block) {
  n <- length(block$accessionNumber)
  if (n == 0) return(NULL)
  keep <- c("accessionNumber", "filingDate", "reportDate", "acceptanceDateTime",
            "form", "items", "primaryDocument")
  cols <- lapply(keep, function(k) {
    v <- block[[k]]
    if (is.null(v) || length(v) != n) rep(NA_character_, n) else as.character(v)
  })
  names(cols) <- keep
  as.data.frame(cols, stringsAsFactors = FALSE)
}

# All 8-K Item 2.02 filings for one CIK
earnings_filings <- function(cik, user_agent, start = NULL, end = NULL,
                             include_amendments = FALSE) {
  sub <- .fetch_json(sprintf(.submissions_url, sprintf("CIK%010d.json", as.integer(cik))),
                     user_agent)
  if (is.null(sub)) return(NULL)
  
  blocks <- list(.block_to_df(sub$filings$recent))
  
  # Older filings live in extra files; only fetch ones overlapping the range
  files <- sub$filings$files
  if (!is.null(files) && length(files) > 0 && NROW(files) > 0) {
    files <- as.data.frame(files, stringsAsFactors = FALSE)
    for (i in seq_len(nrow(files))) {
      if (!is.null(start) && files$filingTo[i] < start) next
      if (!is.null(end) && files$filingFrom[i] > end) next
      extra <- .fetch_json(sprintf(.submissions_url, files$name[i]), user_agent)
      if (!is.null(extra)) blocks[[length(blocks) + 1]] <- .block_to_df(extra)
    }
  }
  
  df <- do.call(rbind, blocks)
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  forms <- if (include_amendments) c("8-K", "8-K/A") else "8-K"
  has_202 <- vapply(strsplit(ifelse(is.na(df$items), "", df$items), ","),
                    function(v) "2.02" %in% trimws(v), logical(1))
  df <- df[df$form %in% forms & has_202, , drop = FALSE]
  if (!is.null(start)) df <- df[df$filingDate >= start, , drop = FALSE]
  if (!is.null(end))   df <- df[df$filingDate <= end, , drop = FALSE]
  df <- df[!duplicated(df$accessionNumber), , drop = FALSE]
  if (nrow(df) == 0) return(NULL)
  
  attr(df, "company") <- sub$name
  df
}

# Industry code (SIC) for each ticker, from the same free SEC source. Adds only
# tickers that are not in `out` yet.
get_company_info <- function(tickers, email, out, name = "Earnings date research") {
  if (missing(email) || !nzchar(email)) stop("The SEC requires an email")
  have <- if (file.exists(out)) read.csv(out, stringsAsFactors = FALSE) else data.frame()
  todo <- setdiff(toupper(tickers), have$ticker)
  if (length(todo)) {
    ua <- paste(name, email); tmap <- load_ticker_map(ua)
    message("Looking up industry codes for ", length(todo), " stocks...")
    new <- lapply(todo, function(t) {
      cik <- tmap$cik[match(t, tmap$ticker)]
      sub <- if (is.na(cik)) NULL else tryCatch(.fetch_json(sprintf(.submissions_url, sprintf("CIK%010d.json", as.integer(cik))), ua), error = function(e) NULL)
      ok <- !is.null(sub$sic) && nzchar(sub$sic)
      data.frame(ticker = t, sic = if (ok) as.integer(sub$sic) else NA_integer_,
                 sic_industry = if (ok) as.character(sub$sicDescription) else NA_character_, stringsAsFactors = FALSE)
    })
    have <- rbind(have, do.call(rbind, new))
    write.csv(have, out, row.names = FALSE)
  }
  have
}
# Broad sectors: the Fama-French 12-industry SIC ranges
sic_sector <- function(sic) {
  r <- function(...) { v <- c(...); m <- matrix(v, 2); Reduce(`|`, lapply(seq_len(ncol(m)), function(k) sic >= m[1, k] & sic <= m[2, k])) }
  ifelse(is.na(sic), NA_character_, ifelse(
    r(100,999, 2000,2399, 2700,2749, 2770,2799, 3100,3199, 3940,3989), "Consumer nondurables", ifelse(
    r(2500,2519, 2590,2599, 3630,3659, 3710,3711, 3714,3714, 3716,3716, 3750,3751, 3792,3792, 3900,3939, 3990,3999), "Consumer durables", ifelse(
    r(2520,2589, 2600,2699, 2750,2769, 3000,3099, 3200,3569, 3580,3629, 3700,3709, 3712,3713, 3715,3715, 3717,3749, 3752,3791, 3793,3799, 3830,3839, 3860,3899), "Manufacturing", ifelse(
    r(1200,1399, 2900,2999), "Energy", ifelse(
    r(2800,2829, 2840,2899), "Chemicals", ifelse(
    r(3570,3579, 3660,3692, 3694,3699, 3810,3829, 7370,7379), "Business equipment", ifelse(
    r(4800,4899), "Telecom", ifelse(r(4900,4949), "Utilities", ifelse(
    r(5000,5999, 7200,7299, 7600,7699), "Shops", ifelse(
    r(2830,2839, 3693,3693, 3840,3859, 8000,8099), "Healthcare", ifelse(
    r(6000,6999), "Finance", "Other"))))))))))))
}

# Main entry point
get_earnings_dates <- function(tickers,
                               email,
                               start = NULL,
                               end = NULL,
                               out = "earnings_dates.csv",
                               include_amendments = FALSE,
                               resume = FALSE,
                               name = "Earnings date research") {
  if (missing(email) || !nzchar(email)) stop("The SEC requires an email: set email = ...")
  user_agent <- paste(name, email)
  
  message("Loading SEC ticker list...")
  tmap <- load_ticker_map(user_agent)
  
  tickers <- if (identical(toupper(tickers), "ALL")) sort(unique(tmap$ticker))
  else unique(toupper(trimws(tickers[nzchar(trimws(tickers))])))
  
  done <- character(0)
  if (resume && file.exists(out)) {
    done <- unique(read.csv(out, stringsAsFactors = FALSE)$ticker)
  } else if (file.exists(out)) {
    file.remove(out)
  }
  
  cik_seen <- list()  # share classes (GOOG/GOOGL) share a CIK; fetch once
  twins <- list()
  missing_tickers <- character(0)
  total <- length(tickers)
  
  for (i in seq_along(tickers)) {
    t <- tickers[i]
    if (t %in% done) next
    row <- tmap[tmap$ticker == t, ][1, ]
    if (is.na(row$cik)) { missing_tickers <- c(missing_tickers, t); next }
    key <- format(row$cik, scientific = FALSE, trim = TRUE)
    if (!is.null(cik_seen[[key]])) {
      twins[[t]] <- cik_seen[[key]]      # filled in at the end from the first share class
      next
    }
    cik_seen[[key]] <- t
    
    res <- tryCatch(
      earnings_filings(row$cik, user_agent, start, end, include_amendments),
      error = function(e) { message(sprintf("[%d/%d] %s: ERROR %s", i, total, t, conditionMessage(e))); "error" }
    )
    if (identical(res, "error")) next
    
    n <- if (is.null(res)) 0 else nrow(res)
    if (n > 0) {
      company <- attr(res, "company")
      if (is.null(company) || !nzchar(company)) company <- row$title
      outdf <- data.frame(
        ticker              = t,
        cik                 = row$cik,
        company             = company,
        filing_date         = res$filingDate,
        report_date         = res$reportDate,
        acceptance_datetime = res$acceptanceDateTime,
        form                = res$form,
        items               = res$items,
        accession_number    = res$accessionNumber,
        filing_url          = sprintf(.archive_url, key,
                                      gsub("-", "", res$accessionNumber),
                                      res$primaryDocument),
        stringsAsFactors = FALSE
      )
      write.table(outdf, out, sep = ",", row.names = FALSE, qmethod = "double",
                  col.names = !file.exists(out), append = file.exists(out))
    }
    message(sprintf("[%d/%d] %s: %d earnings filings", i, total, t, n))
  }
  
  if (length(missing_tickers) > 0) {
    message("\nNot in the SEC ticker list (delisted, renamed or non-US): ",
            paste(missing_tickers, collapse = ", "))
  }
  
  if (!file.exists(out)) {
    message("No earnings filings found.")
    return(invisible(data.frame()))
  }
  result <- read.csv(out, stringsAsFactors = FALSE, colClasses = c(cik = "numeric"))
  # GOOG and GOOGL report together: give the second share class the same dates
  for (t in names(twins)) {
    if (t %in% result$ticker) next
    x <- result[result$ticker == twins[[t]], ]
    if (nrow(x)) { x$ticker <- t; result <- rbind(result, x) }
  }
  write.csv(result, out, row.names = FALSE)
  result$filing_date <- as.Date(result$filing_date)
  result$report_date <- as.Date(result$report_date)
  message(sprintf("\nDone. %d rows written to %s", nrow(result), out))
  result
}
