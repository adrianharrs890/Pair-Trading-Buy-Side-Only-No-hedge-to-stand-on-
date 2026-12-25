# =============================================================================
# 05_signal_study.R  -  is the pair signal informative? Uses every signal with
# |z| >= z_entry, not only the trades. Needs 01_data_signals.R.
#
#   Table 6   what the cheap and the expensive stock did next, and gap closing
#   Table 7   the cheap stock against similar stocks with no signal that day
#   Table 7b  how close the matches are
#   Table 8   daily cross-sectional regressions (same question, all stocks)
#   Figure 7  average paths after a signal
# Entry is at the next close. Standard errors allow for shared dates and overlap.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr); library(tibble); library(ggplot2) })
if (!exists("run_mode")) source("R/00_config.R")
source(file.path(code_dir, "functions.R"))
set.seed(seed)

px      <- readRDS(file.path(data_dir, "panel.rds"))
market  <- readRDS(file.path(data_dir, "market.rds"))
signals <- readRDS(file.path(data_dir, "signals.rds"))
info    <- readRDS(file.path(data_dir, "universe.rds"))$info
adj <- px$adj; Tn <- nrow(adj); N <- ncol(adj)
spy <- market$SPY[match(px$dates, market$dates)]
H <- study_horizons; star <- function(m, t, d = 2) ifelse(is.na(m), "", sprintf("%.*f (%.2f)", d, 100 * m, t))

# ---- Forward returns from the next close (t + exec_delay) --------------------
fwd <- function(h) {                                  # days x stocks
  a <- seq_len(Tn) + exec_delay; b <- a + h
  r <- matrix(NA_real_, Tn, N); k <- b <= Tn
  r[k, ] <- adj[b[k], ] / adj[a[k], ] - 1
  r
}
fwd_spy <- function(h) { a <- seq_len(Tn) + exec_delay; b <- a + h; ifelse(b <= Tn, spy[pmin(b, Tn)] / spy[pmin(a, Tn)] - 1, NA) }

ev <- signals %>% filter(trade != "No Trade") %>% select(ia, ib, t, ibuy, isell, quality, spread_z) %>% arrange(ia, ib, t) %>%
  group_by(ia, ib) %>% mutate(fresh = is.na(lag(t)) | t - lag(t) > fresh_gap) %>% ungroup()
groups <- list(`All signals` = rep(TRUE, nrow(ev)), `New signals only` = ev$fresh, `Passed all filters` = ev$quality == 1)

# -----------------------------------------------------------------------------
# 1. Table 6: returns after the signal
# -----------------------------------------------------------------------------
study <- map_dfr(H, function(h) {
  R <- fwd(h); m <- fwd_spy(h)[ev$t]; avg <- rowMeans(R, na.rm = TRUE)[ev$t]
  tibble(t = ev$t, h = h, cheap = R[cbind(ev$t, ev$ibuy)], dear = R[cbind(ev$t, ev$isell)], spy = m, avg = avg, row = seq_len(nrow(ev)))
})
table6 <- imap_dfr(groups, function(g, nm) map_dfr(H, function(hh) {
  d <- study[study$h == hh, ][g, ]
  f <- function(x) { s <- dk_mean(x, d$t, hh); star(s["mean"], s["t"]) }
  tibble(Signals = nm, `Days held` = hh, `Cheap vs SPY (%)` = f(d$cheap - d$spy), `Cheap vs average stock (%)` = f(d$cheap - d$avg),
         `Expensive vs average stock (%)` = f(d$dear - d$avg), `Cheap minus expensive (%)` = f(d$cheap - d$dear),
         N = sum(is.finite(d$cheap)), Dates = n_distinct(d$t[is.finite(d$cheap)]))
}))
save_table(table6, "table6_after_signal")

# Does the gap close? Share of new signals whose z-score is back at z_exit within h
# days, next to random pairs that also reach |z| >= z_entry
closes <- function(e) {                               # e: ia, ib, t
  map_dfr(split(e, paste(e$ia, e$ib)), function(d) {
    ok <- which(!is.na(adj[, d$ia[1]]) & !is.na(adj[, d$ib[1]]))
    z <- pair_path(adj[ok, d$ia[1]], adj[ok, d$ib[1]])$z
    p <- match(d$t, ok)
    days <- map_dbl(p, function(q) { s <- sign(z[q]); x <- which(z[-seq_len(q)] * s <= z_exit); if (length(x)) x[1] else Inf })
    tibble(t = d$t, close_in = days, room = length(ok) - p)
  })
}
rand <- unique(t(replicate(3000, sort(sample.int(N, 2)))))
rand_ev <- map_dfr(seq_len(nrow(rand)), function(k) {
  i <- rand[k, 1]; j <- rand[k, 2]; ok <- which(!is.na(adj[, i]) & !is.na(adj[, j])); if (length(ok) < min_history + 30) return(NULL)
  z <- pair_path(adj[ok, i], adj[ok, j])$z; s <- which(abs(z) >= z_entry & seq_along(z) >= min_history)
  if (!length(s)) return(NULL)
  tibble(ia = i, ib = j, t = ok[s[c(TRUE, diff(s) > fresh_gap)]])
})
sets <- list(`New signals` = closes(ev[ev$fresh, ]), `Passed all filters` = closes(ev[ev$quality == 1 & !duplicated(paste(ev$ia, ev$ib, ev$quality)), ]), `Random pairs` = closes(rand_ev))
table6b <- imap_dfc(sets, function(d, nm) tibble(!!paste0(nm, " (%)") := map_dbl(c(5, 10, 20, 40, 60), ~ round(100 * mean(d$close_in[d$room >= .x] <= .x), 1)))) %>%
  mutate(`Gap closed within (days)` = c(5, 10, 20, 40, 60), .before = 1)
save_table(table6b, "table6b_gap_closing")

# -----------------------------------------------------------------------------
# 2. Matching: is the cheap stock any better than one that simply fell as much?
# -----------------------------------------------------------------------------
lagret <- function(k) rbind(matrix(NA, k, N), adj[(k + 1):Tn, ] / adj[seq_len(Tn - k), ] - 1)
dv <- px$close * px$volume; dv[is.na(dv)] <- 0
r0 <- px$ret; r0[is.na(r0)] <- 0
chars <- list(ret5 = lagret(5), ret21 = lagret(21), ret60 = lagret(60), vol60 = apply(r0, 2, roll_sd, w = 60), size = log(apply(dv, 2, roll_mean, w = 60) + 1))
norm01 <- function(x) { r <- rank(x, na.last = "keep"); qnorm((r - .5) / sum(!is.na(r))) }     # rank within the day, so outliers do not matter
Z <- lapply(chars, function(m) t(apply(m, 1, norm01)))
sector <- info$sector

cheap <- dear <- matrix(FALSE, Tn, N)                  # one row per stock and day, however many pairs agree
cheap[cbind(ev$t, ev$ibuy)] <- TRUE; dear[cbind(ev$t, ev$isell)] <- TRUE
qual <- matrix(FALSE, Tn, N); q <- ev[ev$quality == 1, ]; qual[cbind(q$t, q$ibuy)] <- TRUE

match_side <- function(flag, other) {
  R <- lapply(H, fwd)
  map_dfr(which(rowSums(flag) > 0), function(d) {
    C <- sapply(Z, function(m) m[d, ]); ok <- complete.cases(C)
    tr <- which(flag[d, ] & !other[d, ] & ok); ct <- which(!flag[d, ] & !other[d, ] & ok)
    if (!length(tr) || length(ct) < 3 * n_match) return(NULL)
    map_dfr(tr, function(i) {
      D <- sqrt(colSums((t(C[ct, , drop = FALSE]) - C[i, ])^2)) +
        ifelse(is.na(sector[i]) | is.na(sector[ct]) | sector[ct] != sector[i], 0.5, 0)      # prefer the same sector
      m <- ct[order(D)[seq_len(n_match)]]
      out <- c(t = d, stock = i, dist = mean(sort(D)[seq_len(n_match)]), quality = qual[d, i],
               setNames(C[i, ], paste0("x_", names(Z))), setNames(colMeans(C[m, , drop = FALSE]), paste0("m_", names(Z))))
      for (k in seq_along(H)) out[paste0("d", H[k])] <- R[[k]][d, i] - mean(R[[k]][d, m])
      as.data.frame(t(out))
    })
  })
}
message("Matching...")
M_cheap <- match_side(cheap, dear); M_dear <- match_side(dear, cheap)
good <- function(M) M$dist <= quantile(M$dist, .9)        # drop the worst 10% of matches
rowfor <- function(M, k, nm) map_dfr(H, function(h) { s <- dk_mean(M[[paste0("d", h)]][k], M$t[k], h)
  tibble(Stocks = nm, `Days held` = h, `Return above matched stocks (%)` = star(s["mean"], s["t"]), `Stock-days` = s["n"], Dates = s["days"]) })
table7 <- bind_rows(rowfor(M_cheap, rep(TRUE, nrow(M_cheap)), "Cheap, all signals"), rowfor(M_cheap, good(M_cheap), "Cheap, closest 90% of matches"),
                    rowfor(M_cheap, M_cheap$quality == 1, "Cheap, passed all filters"), rowfor(M_dear, rep(TRUE, nrow(M_dear)), "Expensive, all signals"))
save_table(table7, "table7_matched")
bal <- function(M, nm) map_dfr(names(Z), ~ tibble(Stocks = nm, Measure = .x, Signal = round(mean(M[[paste0("x_", .x)]]), 2), `Matched stocks` = round(mean(M[[paste0("m_", .x)]]), 2)))
save_table(bind_rows(bal(M_cheap, "Cheap"), bal(M_dear, "Expensive")) %>%
             mutate(Measure = recode(Measure, ret5 = "5-day return", ret21 = "21-day return", ret60 = "60-day return", vol60 = "Volatility", size = "Dollar volume")), "table7b_match_quality")

# -----------------------------------------------------------------------------
# 3. Table 8: every day, regress the next h-day return on the signal and the same
#    characteristics across all stocks; then average the daily coefficients
# -----------------------------------------------------------------------------
fm <- function(h) {
  R <- fwd(h)
  B <- map(seq(min_history, Tn - exec_delay - h), function(d) {
    X <- cbind(1, cheap = cheap[d, ], dear = dear[d, ], sapply(Z, function(m) m[d, ])); y <- R[d, ]
    k <- complete.cases(X) & is.finite(y); X <- X[k, ]; y <- y[k]
    if (sum(X[, 2]) < 3 || sum(X[, 3]) < 3 || length(y) < 50) return(NULL)
    c(day = d, qr.solve(X, y)[-1])
  }) %>% compact()
  if (length(B) < 20) return(NULL)
  B <- do.call(rbind, B); nm <- colnames(B)[-1]
  res <- sapply(nm, function(v) { s <- dk_mean(B[, v], B[, "day"], h); star(s["mean"], s["t"]) })
  tibble(Variable = c("Cheap in a pair", "Expensive in a pair", "5-day return", "21-day return", "60-day return", "Volatility", "Dollar volume", "Days"),
         !!paste(h, "days") := c(res, nrow(B)))
}
fms <- compact(map(H[H >= 5 & H <= 60], fm))
if (length(fms)) save_table(reduce(fms, left_join, by = "Variable"), "table8_cross_section")

# -----------------------------------------------------------------------------
# 4. Figure 7: average path of both stocks after a new signal
# -----------------------------------------------------------------------------
e0 <- ev[ev$fresh, ]
path <- map_dfr(1:60, function(h) { R <- fwd(h); a <- rowMeans(R, na.rm = TRUE)[e0$t]
  map_dfr(list(`Cheap stock (bought)` = e0$ibuy, `Expensive stock` = e0$isell), function(i) { s <- dk_mean(R[cbind(e0$t, i)] - a, e0$t, h)
    tibble(h = h, m = 100 * s["mean"], se = 100 * abs(s["mean"] / s["t"])) }, .id = "leg") })
g <- ggplot(path, aes(h, m, colour = leg, fill = leg)) + geom_hline(yintercept = 0, colour = "grey60", linewidth = .3) +
  geom_ribbon(aes(ymin = m - 1.96 * se, ymax = m + 1.96 * se), alpha = .15, colour = NA) + geom_line(linewidth = .8) +
  scale_colour_manual(values = c(`Cheap stock (bought)` = "#257de0", `Expensive stock` = "#f47230")) +
  scale_fill_manual(values = c(`Cheap stock (bought)` = "#257de0", `Expensive stock` = "#f47230")) +
  labs(x = "Trading days after entry", y = "Return above the average stock (%)") + theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = "top", legend.title = element_blank())
for (x in c("png", "pdf")) ggsave(file.path(out_dir, paste0("figure7_after_signal.", x)), g, width = 6.5, height = 3.8, dpi = 300, bg = "white")

saveRDS(list(study = study %>% mutate(fresh = ev$fresh[row], quality = ev$quality[row]) %>% select(-row), cheap = M_cheap, dear = M_dear), file.path(data_dir, "study.rds"))
message("Signal study finished.")
