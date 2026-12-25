# =============================================================================
# functions.R  -  shared maths. Nothing here downloads data or writes files.
# =============================================================================

# ---- Rolling helpers (right-aligned) -----------------------------------------
roll_sum <- function(x, w) {
  n <- length(x)
  if (n < w) return(rep(NA_real_, n))
  cs <- cumsum(x)
  c(rep(NA_real_, w - 1), cs[w:n] - c(0, cs[seq_len(n - w)]))
}
roll_mean <- function(x, w) roll_sum(x, w) / w
roll_sd <- function(x, w) {
  x <- x - mean(x)
  v <- (roll_sum(x^2, w) - roll_sum(x, w)^2 / w) / (w - 1)
  sqrt(pmax(v, 0))
}
roll_cor <- function(x, y, w) {
  x <- x - mean(x); y <- y - mean(y)
  sx <- roll_sum(x, w); sy <- roll_sum(y, w)
  vx <- roll_sum(x^2, w) - sx^2 / w
  vy <- roll_sum(y^2, w) - sy^2 / w
  ifelse(vx > 1e-14 & vy > 1e-14, (roll_sum(x * y, w) - sx * sy / w) / sqrt(vx * vy), NA_real_)
}
lag_n <- function(x, k) if (k == 0) x else c(rep(NA, min(k, length(x))), head(x, -k))

# Share of the history up to day t that is <= today's value (no future data)
expanding_pctl <- function(x, at) {
  vapply(at, function(t) if (is.na(x[t])) NA_real_ else mean(x[1:t] <= x[t], na.rm = TRUE), 0)
}

# ---- Pair maths --------------------------------------------------------------

# Expanding correlation of two price series
expanding_cor <- function(x, y) {
  x <- x - x[1]; y <- y - y[1]
  j  <- seq_along(x)
  sx <- cumsum(x); sy <- cumsum(y)
  vx <- cumsum(x^2) - sx^2 / j
  vy <- cumsum(y^2) - sy^2 / j
  out <- (cumsum(x * y) - sx * sy / j) / sqrt(vx * vy)
  out[!is.finite(out)] <- 0
  out
}

# Hedge ratio, spread and z-score on every day, using data up to that day only.
#   window = Inf : expanding, identical to refitting lm(log(a) ~ log(b) - 1) daily
#   window = 126 : rolling re-estimation
#   beta_one     : hedge ratio fixed at 1
pair_path <- function(pa, pb, window = Inf, beta_one = FALSE) {
  a <- log(pa); b <- log(pb); n <- length(a)
  if (is.finite(window)) {
    S <- function(x) roll_sum(x, window); j <- rep(window, n)
  } else {
    S <- cumsum; j <- seq_len(n)
  }
  sab <- S(a * b); sbb <- S(b^2)
  beta <- if (beta_one) rep(1, n) else sab / sbb
  m   <- (S(a) - beta * S(b)) / j
  ss  <- S(a^2) - 2 * beta * sab + beta^2 * sbb
  s   <- sqrt(pmax(ss - j * m^2, 0) / (j - 1))
  sp  <- a - beta * b
  z   <- (sp - m) / s
  z[!is.finite(z) | s < 1e-8] <- NA
  list(beta = beta, spread = sp, mean = m, sd = s, z = z)
}

# Half-life of the spread over a rolling window (same rules as compute_half_life)
roll_half_life <- function(s, width = 30) {
  w <- width - 1
  x <- s[-length(s)]; y <- diff(s)
  x <- x - mean(x)
  sx <- roll_sum(x, w); sy <- roll_sum(y, w)
  sxx <- roll_sum(x^2, w) - sx^2 / w
  sxy <- roll_sum(x * y, w) - sx * sy / w
  syy <- roll_sum(y^2, w) - sy^2 / w
  phi <- sxy / sxx
  tst <- phi / sqrt(pmax(syy - phi * sxy, 0) / (w - 2) / sxx)
  rho <- 1 + phi
  hl  <- ifelse(rho > 0 & rho < 1 & abs(tst) >= 1.5, log(2) / -log(pmin(pmax(rho, 1e-12), 1 - 1e-12)), Inf)
  c(NA, hl)
}

# Augmented Dickey-Fuller p-value. Same regression, lag rule and critical values
# as tseries::adf.test, without the lm() overhead.
.adf_T  <- c(25, 50, 100, 250, 500, 1e5)
.adf_p  <- c(.01, .025, .05, .10, .90, .95, .975, .99)
.adf_cv <- -cbind(c(4.38, 4.15, 4.04, 3.99, 3.98, 3.96), c(3.95, 3.80, 3.73, 3.69, 3.68, 3.66),
                  c(3.60, 3.50, 3.45, 3.43, 3.42, 3.41), c(3.24, 3.18, 3.15, 3.13, 3.13, 3.12),
                  c(1.14, 1.19, 1.22, 1.23, 1.24, 1.25), c(0.80, 0.87, 0.90, 0.92, 0.93, 0.94),
                  c(0.50, 0.58, 0.62, 0.64, 0.65, 0.66), c(0.15, 0.24, 0.28, 0.31, 0.32, 0.33))
adf_stat <- function(x) {                       # NA when it cannot be computed
  N <- length(x)
  if (N <= 5) return(NA_real_)
  k <- trunc((N - 1)^(1/3)) + 1
  y <- x[-1] - x[-N]; n <- N - 1
  r <- k:n; nr <- length(r)
  X <- matrix(1, nr, k + 2)
  X[, 1] <- x[r] - x[1]
  X[, 3] <- r - (k + n) / 2
  if (k > 1) for (l in 1:(k - 1)) X[, l + 3] <- y[r - l]
  df <- nr - ncol(X)
  if (df < 1) return(NA_real_)
  yy <- y[r]
  R  <- tryCatch(chol(crossprod(X)), error = function(e) NULL)
  if (is.null(R)) return(NA_real_)
  V   <- chol2inv(R)
  b   <- V %*% crossprod(X, yy)
  s2  <- sum((yy - X %*% b)^2) / df
  st  <- b[1] / sqrt(s2 * V[1, 1])
  if (is.finite(st)) st else NA_real_
}
adf_pval <- function(st, N) {
  if (is.na(st)) return(1)
  n <- N - 1
  i  <- findInterval(n, .adf_T, all.inside = TRUE)
  w  <- min(max((n - .adf_T[i]) / (.adf_T[i + 1] - .adf_T[i]), 0), 1)
  cv <- (1 - w) * .adf_cv[i, ] + w * .adf_cv[i + 1, ]
  if (st <= cv[1]) return(.01)
  if (st >= cv[8]) return(.99)
  q <- findInterval(st, cv)
  .adf_p[q] + (st - cv[q]) / (cv[q + 1] - cv[q]) * (.adf_p[q + 1] - .adf_p[q])
}
adf_p <- function(x) adf_pval(adf_stat(x), length(x))

# Cut-offs for this exact test. The published ones ignore that the hedge ratio is
# estimated and re-estimated daily. Here two stocks keep their own daily returns
# but the order of days is shuffled (the same shuffle for both), so any true
# long-run link is gone, and the test is run as in pair_signals().
sim_adf_cutoffs <- function(adj, B = 4000, sizes = c(60, 100, 150, 250, 375, 500),
                            probs = c(.001, .005, .01, .025, .05, .1, .2, .5, .9, .99)) {
  full <- which(colSums(is.na(adj)) == 0)
  L <- log(adj[, full, drop = FALSE]); R <- diff(L); sizes <- sizes[sizes <= nrow(L)]
  st <- matrix(NA_real_, B, length(sizes))
  for (b in seq_len(B)) {
    ij <- sample.int(length(full), 2); o <- sample.int(nrow(R))
    x <- L[1, ij[1]] + c(0, cumsum(R[o, ij[1]])); y <- L[1, ij[2]] + c(0, cumsum(R[o, ij[2]]))
    beta <- cumsum(x * y) / cumsum(y^2)
    for (k in seq_along(sizes)) { n <- sizes[k]; st[b, k] <- adf_stat(x[1:n] - beta[n] * y[1:n]) }
  }
  list(sizes = sizes, probs = probs, cv = apply(st, 2, quantile, probs, na.rm = TRUE, names = FALSE))
}
adf_pval_sim <- function(st, N, cut) {
  if (is.na(st)) return(1)
  k <- findInterval(N, cut$sizes, all.inside = TRUE)
  w <- min(max((N - cut$sizes[k]) / (cut$sizes[k + 1] - cut$sizes[k]), 0), 1)
  approx((1 - w) * cut$cv[, k] + w * cut$cv[, k + 1], cut$probs, st, rule = 2, ties = "ordered")$y
}

# All signal rows for one pair. Returns NULL if the pair never qualifies.
# Every column on day t uses data up to day t only.
pair_signals <- function(pa, pb, cfg) {
  n <- length(pa)
  if (n < cfg$min_history + 1) return(NULL)
  corr <- expanding_cor(pa, pb)
  cor_prop <- roll_mean(as.numeric(corr >= cfg$corr_min), 30)
  ok_cor <- cor_prop >= cfg$corr_days_prop - 1e-9
  ok_cor[is.na(ok_cor)] <- FALSE
  ok_cor[seq_len(cfg$min_history - 1)] <- FALSE
  if (!any(ok_cor)) return(NULL)

  P <- pair_path(pa, pb)
  rows <- which(ok_cor & !is.na(P$z) & abs(P$z) >= cfg$z_store)
  if (length(rows) == 0) return(NULL)

  hl    <- roll_half_life(P$spread)
  hl_ok <- is.finite(hl) & hl >= cfg$hl_range[1] & hl <= cfg$hl_range[2]

  # The ADF test is the slow step, so run it only on the days the rule looks at
  need <- sort(unique(as.vector(outer(rows, 0:29, `-`))))
  pv   <- pa2 <- rep(NA_real_, n)
  a <- log(pa); b <- log(pb)
  for (t in need) {
    st <- adf_stat(a[1:t] - P$beta[t] * b[1:t])
    pv[t]  <- adf_pval(st, t)
    pa2[t] <- adf_pval_sim(st, t, cfg$cutoffs)        # with the corrected cut-offs
  }
  p_prop <- br_prop <- rep(NA_real_, n)
  adf_ok <- adf_ok2 <- rep(FALSE, n)
  for (t in rows) {
    w <- pv[(t - 29):t]; w2 <- pa2[(t - 29):t]
    p_prop[t]  <- mean(w <= cfg$p_max)
    br_prop[t] <- mean(w >= cfg$p_break)
    adf_ok[t]  <- pv[t] <= cfg$p_max && p_prop[t] >= cfg$p_days_prop - 1e-9 && br_prop[t] <= cfg$p_break_prop
    adf_ok2[t] <- pa2[t] <= cfg$p_max && mean(w2 <= cfg$p_max) >= cfg$p_days_prop - 1e-9 && mean(w2 >= cfg$p_break) <= cfg$p_break_prop
  }
  quality <- hl_ok & corr > 0.80 & adf_ok

  # Rolling IC: does today's z predict the spread change over the next h days?
  # Outcomes are only known h days later, so the value is lagged by h.
  h  <- cfg$ic_horizon
  ic <- rep(NA_real_, n)
  if (n > h + cfg$ic_window + 5) {
    s0 <- 5:(n - h)
    zz <- P$z[s0]; zz[is.na(zz)] <- 0
    ic[s0 + h] <- roll_cor(zz, P$spread[s0 + h] - P$spread[s0], cfg$ic_window)
  }
  vol   <- roll_sd(P$spread, 51)
  # Higher score = stronger mean reversion, calmer spread, faster half-life
  score <- -ic / (vol + 1e-6) / (hl + 1e-6)

  cbind(t = rows, corr = corr[rows], corr_prop = cor_prop[rows], beta = P$beta[rows],
        spread = P$spread[rows], spread_mean = P$mean[rows], spread_sd = P$sd[rows],
        spread_z = P$z[rows], p_val = pv[rows], p_prop = p_prop[rows], p_break_prop = br_prop[rows],
        half_life = hl[rows], rolling_ic = ic[rows], vol = vol[rows],
        vol_pctl = expanding_pctl(vol, rows), score = score[rows],
        score_pctl = expanding_pctl(score, rows), quality = quality[rows],
        adf_ok = adf_ok[rows], hl_ok = hl_ok[rows], p_val_adj = pa2[rows],
        quality_adj = (hl_ok & corr > 0.80 & adf_ok2)[rows])
}

# ---- Trading rule for one pair -----------------------------------------------
# z        z-score path;  entry_ok  days on which a new position is allowed
# Returns entry day, exit day (signal days) and side: +1 = buy one / sell two
sim_trades <- function(z, entry_ok, z_entry, z_exit, max_hold) {
  n <- length(z)
  cand <- which(entry_ok & !is.na(z) & abs(z) >= z_entry)
  cand <- cand[cand < n]
  if (!length(cand)) return(NULL)
  dn <- which(z <= z_exit); up <- which(z >= -z_exit)
  E <- X <- S <- integer(length(cand)); k <- 0; last <- 0; i <- 1
  while (i <= length(cand)) {
    e <- cand[i]
    side <- if (z[e] > 0) -1L else 1L
    v <- if (side < 0) dn else up
    p <- findInterval(e, v) + 1
    x <- min(if (p <= length(v)) v[p] else n, e + max_hold, n)
    k <- k + 1; E[k] <- e; X[k] <- x; S[k] <- side
    i <- findInterval(x, cand) + 1
  }
  cbind(entry = E[1:k], exit = X[1:k], side = S[1:k])
}

# Daily return per $1 of gross exposure for one pair, and trade costs
pair_daily <- function(tr, ra, rb, legs, delay, bps) {
  n <- length(ra); r <- numeric(n)
  for (i in seq_len(nrow(tr))) {
    d <- (tr[i, 1] + delay + 1):(tr[i, 2] + delay)
    d <- d[d <= n]
    if (!length(d)) next
    g <- if (legs == "long_short") 0.5 * tr[i, 3] * (ra[d] - rb[d]) else if (tr[i, 3] > 0) ra[d] else rb[d]
    g[1] <- g[1] - bps / 1e4
    g[length(g)] <- g[length(g)] - bps / 1e4
    r[d] <- r[d] + g
  }
  r
}

# Uses `adj` (price matrix) and the settings in 00_config.R from the calling script.
# Run the entry/exit rule on a set of pairs. `entry` = rows (ia, ib, t) on which a
# new position is allowed; NULL = any day from min_history (no quality filter).
make_trades <- function(pairs, entry = NULL, ze = z_entry, zx = z_exit, hold = max_hold,
                        window = Inf, beta_one = FALSE) {
  if (!is.null(entry)) entry <- split(entry$t, factor(paste(entry$ia, entry$ib), paste(pairs$ia, pairs$ib)))
  out <- vector("list", nrow(pairs))
  for (p in seq_len(nrow(pairs))) {
    i <- pairs$ia[p]; j <- pairs$ib[p]
    ok <- which(!is.na(adj[, i]) & !is.na(adj[, j]))
    if (length(ok) < min_history + 2) next
    z  <- pair_path(adj[ok, i], adj[ok, j], window, beta_one)$z
    en <- if (is.null(entry)) seq_along(ok) >= min_history else ok %in% entry[[p]]
    tr <- sim_trades(z, en, ze, zx, hold)
    if (!is.null(tr)) out[[p]] <- cbind(p = p, ia = i, ib = j, entry = ok[tr[, 1]], exit = ok[tr[, 2]], side = tr[, 3])
  }
  tr <- as.data.frame(do.call(rbind, out))
  if (!nrow(tr)) data.frame(p = 0, ia = 0, ib = 0, entry = 0, exit = 0, side = 0)[0, ] else tr
}

# ---- Portfolio ---------------------------------------------------------------
# tr: data frame with ia, ib (column numbers in the price matrix), entry, exit
# (row numbers), side. Every open pair gets the same capital, rebalanced daily.
portfolio_daily <- function(tr, px, legs, delay = 1, exec = "close", from = 1) {
  Tn  <- nrow(px$adj)
  out <- data.frame(t = seq_len(Tn), pnl = 0, open = 0, traded = 0)
  tr  <- tr[tr$entry + delay + (exec == "close") <= Tn, , drop = FALSE]
  if (nrow(tr)) {
    first <- if (exec == "close") tr$entry + delay + 1 else tr$entry + delay
    last  <- tr$exit + delay
    lastc <- pmin(last, Tn)
    len <- lastc - first + 1
    id  <- rep(seq_len(nrow(tr)), len)
    day <- sequence(len, from = first)
    leg <- function(col) {
      r <- px$ret[cbind(day, col[id])]
      if (exec == "open") {
        op <- cbind(day, col[id])
        is1 <- day == first[id]; isl <- day == last[id]
        prev <- cbind(pmax(day - 1, 1), col[id])
        r[is1] <- px$adj[op][is1] / px$open[op][is1] - 1
        r[isl] <- px$open[op][isl] / px$adj[prev][isl] - 1
        r[is1 & isl] <- 0
      }
      r[!is.finite(r)] <- 0
      r
    }
    ra <- leg(tr$ia); rb <- leg(tr$ib); s <- tr$side[id]
    g <- if (legs == "long_short") 0.5 * s * (ra - rb) else ifelse(s > 0, ra, rb)
    trd <- (day == first[id]) + (day == last[id])
    sm <- rowsum(cbind(g, 1, trd), day)
    k  <- as.integer(rownames(sm))
    out$pnl[k] <- sm[, 1]; out$open[k] <- sm[, 2]; out$traded[k] <- sm[, 3]
  }
  out <- out[out$t >= from, ]
  out$gross     <- ifelse(out$open > 0, out$pnl / pmax(out$open, 1), 0)
  out$turnover  <- ifelse(out$open > 0, out$traded / pmax(out$open, 1), 0)
  slots         <- pmax(cummax(out$open), 1)          # committed = most pairs held so far
  out$committed <- out$pnl / slots
  out$committed_turnover <- out$traded / slots
  out
}
net_ret <- function(pf, bps) pf$gross - pf$turnover * bps / 1e4

max_drawdown <- function(r) { e <- cumprod(1 + r); min(e / cummax(pmax(e, 1)) - 1) }

perf <- function(r) {
  m <- mean(r); s <- sd(r); dd <- sqrt(mean(pmin(r, 0)^2)); mdd <- max_drawdown(r)
  c(ann_return = 252 * m, ann_vol = sqrt(252) * s,
    sharpe  = if (s > 0) sqrt(252) * m / s else NA,
    sortino = if (dd > 0) sqrt(252) * m / dd else NA,
    max_dd = mdd, calmar = if (mdd < 0) 252 * m / -mdd else NA)
}

# ---- Bootstrap and inference ---------------------------------------------------

# Politis & White (2004) block length for the stationary bootstrap,
# with the Patton, Politis & White (2009) correction
opt_block <- function(x) {
  x <- x - mean(x); n <- length(x)
  if (sd(x) == 0) return(1)
  kn <- max(5, floor(log10(n)))
  mmax <- ceiling(sqrt(n)) + kn
  bmax <- ceiling(min(3 * sqrt(n), n / 3))
  acv <- as.vector(acf(x, lag.max = mmax, type = "covariance", plot = FALSE, demean = FALSE)$acf)
  rho <- acv[-1] / acv[1]
  crit <- 2 * sqrt(log10(n) / n)
  small <- abs(rho) < crit
  mhat <- NA
  for (m in 1:(mmax - kn + 1)) if (all(small[m:(m + kn - 1)])) { mhat <- m - 1; break }
  if (is.na(mhat)) mhat <- if (any(!small)) max(which(!small)) else 0
  M <- min(2 * max(mhat, 1), mmax)
  k <- -M:M
  lam <- ifelse(abs(k) / M <= 0.5, 1, 2 * (1 - abs(k) / M))
  g <- acv[abs(k) + 1]
  G <- sum(lam * abs(k) * g); D <- 2 * sum(lam * g)^2
  if (D <= 0) return(1)
  min(max((2 * G^2 / D)^(1/3) * n^(1/3), 1), bmax)
}

# Row numbers for B stationary-bootstrap resamples of n dates (n x B)
boot_index <- function(n, B, block) {
  idx <- matrix(0L, n, B)
  cur <- sample.int(n, B, TRUE)
  idx[1, ] <- cur
  for (t in 2:n) {
    new <- runif(B) < 1 / block
    cur <- ifelse(new, sample.int(n, B, TRUE), cur %% n + 1L)
    idx[t, ] <- cur
  }
  idx
}
boot_counts <- function(idx) {                       # how often each date is drawn
  n <- nrow(idx)
  matrix(tabulate(idx + rep((seq_len(ncol(idx)) - 1L) * n, each = n), n * ncol(idx)), n)
}

boot_perf <- function(r, idx) {
  R <- matrix(r[idx], nrow(idx))
  m <- colMeans(R); s <- sqrt((colMeans(R^2) - m^2) * nrow(R) / (nrow(R) - 1))
  list(sharpe = sqrt(252) * m / s, total = colSums(R), max_dd = apply(R, 2, max_drawdown))
}
ci95 <- function(x) quantile(x, c(.025, .975), na.rm = TRUE, names = FALSE)

# Newey-West standard error of a mean
nw_lag <- function(n) floor(4 * (n / 100)^(2/9))
nw_se <- function(x, L = nw_lag(length(x))) {
  n <- length(x); x <- x - mean(x)
  v <- sum(x^2)
  for (l in seq_len(L)) v <- v + 2 * (1 - l / (L + 1)) * sum(x[-seq_len(l)] * x[seq_len(n - l)])
  sqrt(max(v, 0)) / n
}

# OLS with Newey-West t-statistics
nw_ols <- function(y, X, L = nw_lag(length(y))) {
  X <- cbind(alpha = 1, as.matrix(X))
  B <- solve(crossprod(X)); b <- drop(B %*% crossprod(X, y)); e <- drop(y - X %*% b)
  U <- X * e; S <- crossprod(U); n <- nrow(X)
  for (l in seq_len(L)) {
    G <- crossprod(U[-seq_len(l), , drop = FALSE], U[seq_len(n - l), , drop = FALSE])
    S <- S + (1 - l / (L + 1)) * (G + t(G))
  }
  se <- sqrt(diag(B %*% S %*% B))
  r2 <- 1 - sum(e^2) / sum((y - mean(y))^2)
  list(coef = b, t = b / se, adj_r2 = 1 - (1 - r2) * (n - 1) / (n - ncol(X)), n = n, L = L)
}

# Lo (2002): annualised Sharpe and standard error allowing for autocorrelation
sharpe_lo <- function(r, L = nw_lag(length(r))) {
  n <- length(r); m <- mean(r); s2 <- mean((r - m)^2); sr <- m / sqrt(s2)
  G <- cbind(r - m, (r - m)^2 - s2)
  S <- crossprod(G) / n
  for (l in seq_len(L)) {
    A <- crossprod(G[-seq_len(l), ], G[seq_len(n - l), ]) / n
    S <- S + (1 - l / (L + 1)) * (A + t(A))
  }
  d <- c(1 / sqrt(s2), -m / (2 * s2^1.5))
  c(sharpe = sr * sqrt(252), se = sqrt(drop(t(d) %*% S %*% d) / n * 252))
}

# Bailey & Lopez de Prado (2014). trial_sr = daily Sharpes of every setting tried
deflated_sharpe <- function(r, trial_sr) {
  n <- length(r); sr <- mean(r) / sd(r); x <- (r - mean(r)) / sd(r)
  N <- length(trial_sr); g <- 0.5772156649
  sr0 <- sd(trial_sr) * ((1 - g) * qnorm(1 - 1 / N) + g * qnorm(1 - 1 / (N * exp(1))))
  pnorm((sr - sr0) * sqrt(n - 1) / sqrt(1 - mean(x^3) * sr + (mean(x^4) - 1) / 4 * sr^2))
}

# White (2000) Reality Check and Hansen (2005) SPA. F = days x strategies,
# returns in excess of the benchmark
reality_check <- function(F, W) {
  n <- nrow(F); m <- colMeans(F)
  ms <- crossprod(F, W) / n                          # strategies x resamples
  om <- sqrt(n) * apply(ms, 1, sd); om[om < 1e-12] <- Inf
  rc  <- mean(apply(sqrt(n) * (ms - m), 2, max) >= max(sqrt(n) * m))
  g   <- ifelse(m >= -om / sqrt(n) * sqrt(2 * log(log(n))), m, 0)
  spa <- mean(pmax(apply(sqrt(n) * (ms - g) / om, 2, max), 0) >= max(sqrt(n) * m / om, 0))
  c(reality_check_p = rc, spa_p = spa)
}

# Clark & West (2007) and Diebold & Mariano (1995), on daily averages so that
# many pairs on one date count as one observation. L >= horizon - 1.
forecast_tests <- function(y, f, f0, day, L) {
  avg <- function(v) as.vector(tapply(v, day, mean))
  dm <- avg((y - f0)^2 - (y - f)^2)
  cw <- avg((y - f0)^2 - ((y - f)^2 - (f0 - f)^2))
  L  <- min(max(L, nw_lag(length(dm))), length(dm) - 2)
  c(oos_r2 = 1 - sum((y - f)^2) / sum((y - f0)^2),
    dm_stat = mean(dm) / nw_se(dm, L), cw_stat = mean(cw) / nw_se(cw, L),
    direction = mean(sign(f) == sign(y)), n = length(y), n_days = length(dm))
}

# ---- Overlapping, clustered data ---------------------------------------------
# Rows on one date share the market move and h-day returns overlap for h days, so
# ordinary standard errors are far too small. Driscoll-Kraay: sum the scores by
# date, then Newey-West with h lags.
dk_meat <- function(U, day, h) {
  S0 <- rowsum(U, day); d <- as.integer(rownames(S0))
  Z <- matrix(0, diff(range(d)) + 1, ncol(S0)); Z[d - min(d) + 1, ] <- S0
  S <- crossprod(Z)
  for (l in seq_len(min(h, nrow(Z) - 1))) {
    G <- crossprod(Z[-seq_len(l), , drop = FALSE], Z[seq_len(nrow(Z) - l), , drop = FALSE])
    S <- S + (1 - l / (h + 1)) * (G + t(G))
  }
  S
}
dk_mean <- function(x, day, h) {
  k <- is.finite(x); x <- x[k]; day <- day[k]
  if (length(unique(day)) < 10) return(c(mean = NA, t = NA, n = length(x), days = length(unique(day))))
  m <- mean(x); se <- sqrt(max(dk_meat(cbind(x - m), day, h)[1], 0)) / length(x)
  c(mean = m, t = m / se, n = length(x), days = length(unique(day)))
}
dk_ols <- function(y, X, day, h) {
  B <- solve(crossprod(X)); b <- drop(B %*% crossprod(X, y)); e <- drop(y - X %*% b)
  list(coef = b, se = sqrt(pmax(diag(B %*% dk_meat(X * e, day, h) %*% B), 0)), sigma = sd(e),
       r2 = 1 - sum(e^2) / sum((y - mean(y))^2), bread = B)
}

# ---- Ken French factors --------------------------------------------------------
# Cached for all dates in data/ff_factors.csv. If the download is blocked, save
# the three "Daily" CSV zips from his data library into data/ and run again.
get_factors <- function() {
  f <- file.path(algo_dir, "ff_factors.csv")
  if (!file.exists(f)) {
    old <- options(timeout = 180); on.exit(options(old))
    read_zip <- function(name, cols) {
      z <- file.path(algo_dir, name); why <- "not tried"
      for (m in c("auto", "libcurl", "curl")) {
        if (file.exists(z) && file.size(z) > 1000) break
        tmp <- tempfile(fileext = ".zip")
        why <- tryCatch({ download.file(paste0("https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/", name), tmp,
                                        mode = "wb", quiet = TRUE, method = m); "" }, error = conditionMessage, warning = conditionMessage)
        if (file.exists(tmp) && file.size(tmp) > 1000) { z <- tmp; break }
      }
      if (!file.exists(z)) stop("could not download ", name, " (", why, ")")
      x <- readLines(unzip(z, exdir = tempfile("ff"))[1], warn = FALSE)
      x <- x[grepl("^[[:space:]]*[0-9]{8}[[:space:]]*,", x)]
      if (!length(x)) stop("no daily rows found in ", name)
      d <- read.csv(text = x, header = FALSE, strip.white = TRUE)[seq_len(length(cols) + 1)]
      names(d) <- c("date", cols)
      d[cols] <- lapply(d[cols], function(v) { v <- as.numeric(v); ifelse(v <= -99, NA, v) })
      d$date <- as.Date(as.character(d$date), "%Y%m%d"); d
    }
    d <- merge(merge(read_zip("F-F_Research_Data_5_Factors_2x3_daily_CSV.zip", c("MKT", "SMB", "HML", "RMW", "CMA", "RF")),
                     read_zip("F-F_Momentum_Factor_daily_CSV.zip", "MOM"), by = "date"),
               read_zip("F-F_ST_Reversal_Factor_daily_CSV.zip", "STR"), by = "date")
    write.csv(d[d$date >= as.Date("2009-01-01"), ], f, row.names = FALSE)
  }
  d <- read.csv(f); d$date <- as.Date(d$date); d
}

# ---- Small output helpers ----------------------------------------------------
save_table <- function(x, name) {
  write.csv(x, file.path(out_dir, paste0(name, ".csv")), row.names = FALSE, na = "")
  cat("\n==== ", name, " ====\n", sep = ""); print(as.data.frame(x), row.names = FALSE)
  invisible(x)
}
fmt <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, digits = d, format = "f", big.mark = ","))
