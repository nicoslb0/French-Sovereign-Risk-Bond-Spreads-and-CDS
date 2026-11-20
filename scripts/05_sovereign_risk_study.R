# ============================================================
# 05_sovereign_risk_study.R
#
# French sovereign risk in bonds and CDS: a descriptive and
# price-discovery study, 2004-2026.
#
# Inputs (created earlier by YOUR scripts, run locally):
#   output/validated_data.rds                 (01_import.R)
#   output/production/production_indicators.csv
#   output/production/monthly_spread_context.csv
#                                              (04_production_update.R)
#
# Outputs: output/study/
#   tables/*.csv, figures/*.png, study_results.rds
#
# Packages: ggplot2, sandwich, lmtest, urca, zoo, tseries;
#           rmarkdown + knitr to render the note (no 'vars').
#
# DESIGN DECISIONS, FIXED BEFORE LOOKING AT RESULTS
#   D1  Isolated one-day reversals are FLAGGED, never deleted.
#       Flag: |change today| >= 15 bp, |change next day| >= 15 bp,
#       opposite signs, and the level the day after is within
#       half of today's jump from the level the day before.
#   D2  Historical comparisons are reported both with and
#       without flagged days.
#   D3  CDS quote quality is audited by calendar year as the
#       share of days with an exactly unchanged quote.
#       "Active-quote" sample = from 1 January of the earliest
#       year after which EVERY year has a share below 25%.
#   D4  Weekly data = last matched observation of each ISO week.
#   D5  Lead-lag: VAR in changes, lag chosen by BIC (max 4 weeks /
#       10 days), Granger tests with Newey-West (HAC) covariance,
#       Ljung-Box residual check. Results are "reliable" only if
#       both equations pass Ljung-Box at 5%.
#   D6  Johansen trace test (constant in cointegrating relation,
#       K = 2). A VECM and Gonzalo-Granger shares are reported
#       only if r = 0 is rejected at 5%.
#   D7  Predictability is not causation. Maturities (10y spread,
#       5y CDS), currencies (EUR bonds, USD CDS) and observation
#       times differ; no basis trade is implied.
# ============================================================

source(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts", "00_config.R"))
need(c("ggplot2", "sandwich", "lmtest", "urca", "zoo", "tseries"))
library(ggplot2)

IN  <- OUT                     # output/ (from config)
OUT <- OUT_STUDY               # output/study
FIG <- file.path(OUT, "figures")
TAB <- file.path(OUT, "tables")
LNK <- file.path(OUT, "linkedin")

# ---------- Fixed parameters (from 00_config.R; see design decisions) ----------
SPIKE_BP        <- PARAMS$spike_bp
STALE_THRESHOLD <- PARAMS$stale_threshold
MAX_LAG_WEEKLY  <- PARAMS$max_lag_weekly
MAX_LAG_DAILY   <- PARAMS$max_lag_daily
LB_LAGS         <- PARAMS$lb_lags
ALPHA           <- PARAMS$alpha
EPISODE_2011    <- PARAMS$episode_2011
EPISODE_2026    <- PARAMS$episode_2026

TEAL <- "#156f63"; GREY <- "#9aa5a2"; INK <- "#1f2a28"; RUST <- "#b44b24"

save_fig <- function(p, name, w = 10, h = 5.6, linkedin = FALSE) {
  ggsave(file.path(FIG, name), p, width = w, height = h, dpi = 200, bg = "white")
  # 4:5 portrait version (1080 x 1350 px) for LinkedIn document posts
  if (linkedin) {
    wrap <- function(x, w) if (is.null(x)) NULL else paste(strwrap(x, w), collapse = "\n")
    p$labels$title    <- wrap(p$labels$title, 42)
    p$labels$subtitle <- wrap(p$labels$subtitle, 60)
    p$labels$caption  <- wrap(p$labels$caption, 85)
    ggsave(file.path(LNK, sub("\\.png$", "_4x5.png", name)),
           p + theme_note(base = 15) + theme(plot.title.position = "plot"),
           width = 7.2, height = 9, dpi = 150, bg = "white")
  }
}

save_tab <- function(x, name) {
  write.csv(x, file.path(TAB, name), row.names = FALSE)
}

# ============================================================
# 0. Load locally validated data
# ============================================================

rds <- file.path(IN, "validated_data.rds")
if (!file.exists(rds)) stop("Run 01_import.R first: ", rds)
data <- readRDS(rds)

b <- data$bonds[order(data$bonds$date), ]
m <- data$matched[order(data$matched$date), ]
AS_OF <- data$as_of

stopifnot(
  !anyDuplicated(b$date), !anyDuplicated(m$date),
  all(c("date", "fr10", "de10", "sp_bp") %in% names(b)),
  all(c("date", "sp_bp", "cds5y") %in% names(m))
)

nb <- nrow(b)
cat("Bond sample:", format(min(b$date)), "to", format(max(b$date)),
    "(", nb, "obs )\n")
cat("Bond-CDS sample:", format(min(m$date)), "to", format(max(m$date)),
    "(", nrow(m), "obs )\n")

# ============================================================
# 1. Data-quality audit
# ============================================================

# --- 1a. Isolated one-day reversals in the spread (D1) ---
dsp      <- c(NA, diff(b$sp_bp))
dsp_next <- c(dsp[-1], NA)
lvl_prev <- c(NA, b$sp_bp[-nb])
lvl_next <- c(b$sp_bp[-1], NA)

b$reversal_flag <- flag_reversals(b$sp_bp, SPIKE_BP)

flagged <- b[b$reversal_flag,
             c("date", "fr10", "de10", "sp_bp")]
flagged$spread_day_before <- lvl_prev[b$reversal_flag]
flagged$spread_day_after  <- lvl_next[b$reversal_flag]
print(flagged, row.names = FALSE)
save_tab(flagged, "audit_flagged_reversals.csv")

# --- 1b. CDS quote staleness by year (D3) ---
cds <- data$cds[order(data$cds$date), ]
cds <- cds[!format(cds$date, "%m-%d") %in% TARGET_HOLIDAYS, ]   # vendor-filled holidays
cds$d <- c(NA, diff(cds$cds5y))
cds$year <- as.integer(format(cds$date, "%Y"))

stale <- do.call(rbind, lapply(split(cds, cds$year), function(x) {
  x <- x[!is.na(x$d), ]
  run <- rle(x$d == 0)
  data.frame(
    year = x$year[1],
    observations = nrow(x),
    unchanged_days = sum(x$d == 0),
    unchanged_share = mean(x$d == 0),
    longest_unchanged_run = if (any(run$values)) max(run$lengths[run$values]) else 0L
  )
}))
print(stale, row.names = FALSE)
save_tab(stale, "audit_cds_staleness.csv")

ok_year <- stale$unchanged_share < STALE_THRESHOLD
active_start_year <- NA_integer_
for (i in seq_along(ok_year)) {
  if (all(ok_year[i:length(ok_year)])) { active_start_year <- stale$year[i]; break }
}
ACTIVE_START <- if (is.na(active_start_year)) NA else as.Date(sprintf("%d-01-01", active_start_year))
cat("Active-quote CDS sample starts:", format(ACTIVE_START), "\n")

# --- 1c. Gaps ---
gap_table <- as.data.frame(table(gap_days = b$gap_days))
save_tab(gap_table, "audit_gaps.csv")

# ============================================================
# 2. The level in historical context (D2)
# ============================================================

latest <- b[nb, ]
clean  <- b[!b$reversal_flag, ]

rank_info <- function(x, value) {
  data.frame(
    observations = nrow(x),
    days_at_or_above = sum(x$sp_bp >= value),
    percentile = 100 * mean(x$sp_bp <= value)
  )
}

level_context <- rbind(
  cbind(sample = "All days", rank_info(b, latest$sp_bp)),
  cbind(sample = "Excluding flagged reversals", rank_info(clean, latest$sp_bp))
)
level_context$latest_date <- format(latest$date)
level_context$latest_spread_bp <- latest$sp_bp
print(level_context, row.names = FALSE)
save_tab(level_context, "level_context.csv")

top_days <- b[order(-b$sp_bp), c("date", "fr10", "de10", "sp_bp", "reversal_flag")][1:10, ]
print(top_days, row.names = FALSE)
save_tab(top_days, "top10_spread_days.csv")

peak_in <- function(x, window) {
  y <- x[x$date >= window[1] & x$date <= window[2], ]
  y[which.max(y$sp_bp), ]
}
peaks <- rbind(
  cbind(episode = "2011-12, all days",          peak_in(b, EPISODE_2011)[, c("date", "sp_bp")]),
  cbind(episode = "2011-12, excl. flagged days", peak_in(clean, EPISODE_2011)[, c("date", "sp_bp")]),
  cbind(episode = "2026, all days",             peak_in(b, EPISODE_2026)[, c("date", "sp_bp")])
)
print(peaks, row.names = FALSE)
save_tab(peaks, "episode_peaks.csv")

# ============================================================
# 3. Anatomy of the two episodes: which yield moved?
#    Spread change = French yield change - German yield change
# ============================================================

decompose_to <- function(x, end_date, k) {
  i <- which(x$date == end_date)
  if (length(i) != 1L || i <= k) return(NULL)
  a <- x[i - k, ]; z <- x[i, ]
  data.frame(
    end_date = format(z$date), start_date = format(a$date), observations = k,
    spread_change_bp = z$sp_bp - a$sp_bp,
    french_change_bp = 100 * (z$fr10 - a$fr10),
    german_change_bp = 100 * (z$de10 - a$de10)
  )
}

peak11 <- peak_in(clean, EPISODE_2011)$date
peak26 <- peak_in(clean, EPISODE_2026)$date
anatomy <- rbind(
  cbind(episode = "2011", do.call(rbind, lapply(c(20L, 60L, 250L), function(k) decompose_to(clean, peak11, k)))),
  cbind(episode = "2026", do.call(rbind, lapply(c(20L, 60L, 250L), function(k) decompose_to(clean, peak26, k)))),
  cbind(episode = "Latest", do.call(rbind, lapply(c(5L, 20L, 60L), function(k) decompose_to(b, latest$date, k))))
)
stopifnot(all(abs(anatomy$spread_change_bp -
                  (anatomy$french_change_bp - anatomy$german_change_bp)) < 1e-6))
print(anatomy, row.names = FALSE)
save_tab(anatomy, "episode_anatomy.csv")

# ============================================================
# 4. Bonds and CDS: levels and co-movement
# ============================================================

m$year <- as.integer(format(m$date, "%Y"))
m$gap_bp <- m$sp_bp - m$cds5y   # descriptive only (D7)

# Weekly sampling (D4)
m$week <- format(m$date, "%G-%V")
w <- do.call(rbind, lapply(split(m, m$week), function(x) x[which.max(x$date), ]))
w <- w[order(w$date), c("date", "sp_bp", "cds5y")]
w$dsp  <- c(NA, diff(w$sp_bp))
w$dcds <- c(NA, diff(w$cds5y))

periods <- list(
  "Full CDS sample" = c(min(m$date), max(m$date)),
  "Active-quote sample" = c(ACTIVE_START, max(m$date)),
  "Before active-quote sample" = c(min(m$date), ACTIVE_START - 1)
)

nw_coef <- function(fit) {
  ct <- lmtest::coeftest(fit, vcov. = sandwich::NeweyWest(fit, prewhite = FALSE))
  ct
}

comove <- do.call(rbind, lapply(names(periods), function(nm) {
  p <- periods[[nm]]
  if (anyNA(p)) return(NULL)
  x <- w[w$date >= p[1] & w$date <= p[2] & is.finite(w$dsp) & is.finite(w$dcds), ]
  if (nrow(x) < 30L) return(NULL)
  fit <- lm(dsp ~ dcds, data = x)
  ct <- nw_coef(fit)
  data.frame(
    period = nm, from = format(min(x$date)), to = format(max(x$date)),
    weeks = nrow(x),
    correlation = cor(x$dsp, x$dcds),
    beta_spread_on_cds = ct["dcds", 1],
    beta_hac_se = ct["dcds", 2],
    beta_p_value = ct["dcds", 4],
    r_squared = summary(fit)$r.squared
  )
}))
print(comove, row.names = FALSE)
save_tab(comove, "weekly_comovement.csv")

# Rolling 26-week correlation of weekly changes
wc <- w[is.finite(w$dsp) & is.finite(w$dcds), ]
wc$roll_cor <- zoo::rollapplyr(
  cbind(wc$dsp, wc$dcds), 26,
  function(z) cor(z[, 1], z[, 2]), by.column = FALSE, fill = NA
)

# Recent episode, daily
episode_days <- m[m$date >= as.Date("2026-09-25"),
                  c("date", "sp_bp", "cds5y", "gap_bp")]
save_tab(episode_days, "episode_daily_spread_cds.csv")

level_summary <- do.call(rbind, lapply(split(m, m$year), function(x) {
  data.frame(year = x$year[1],
             spread_mean_bp = mean(x$sp_bp), cds_mean_bp = mean(x$cds5y),
             gap_mean_bp = mean(x$gap_bp))
}))
save_tab(level_summary, "annual_spread_cds_levels.csv")

# ============================================================
# 5. Lead-lag (price discovery)
# ============================================================

adf_row <- function(v, label) {
  v <- v[is.finite(v)]
  t <- tseries::adf.test(v)
  data.frame(series = label, adf_statistic = unname(t$statistic),
             lag_order = unname(t$parameter), p_value = t$p.value)
}

# OLS VAR in changes with HAC Granger tests (D5)
lag_matrix <- function(y, p) {
  e <- embed(y, p + 1)
  colnames(e) <- paste0(rep(colnames(y), p + 1), "_L", rep(0:p, each = ncol(y)))
  as.data.frame(e)
}

select_bic <- function(y, pmax) {
  T_common <- nrow(y) - pmax
  bic <- sapply(1:pmax, function(p) {
    e <- lag_matrix(y, p)
    e <- e[(nrow(e) - T_common + 1):nrow(e), ]
    lhs <- paste0(colnames(y), "_L0")
    rhs <- setdiff(names(e), lhs)
    res <- sapply(lhs, function(v) residuals(lm(reformulate(rhs, v), data = e)))
    S <- crossprod(res) / T_common
    log(det(S)) + log(T_common) * (ncol(y) * (1 + ncol(y) * p)) / T_common
  })
  which.min(bic)
}

run_var <- function(y, pmax, label) {
  y <- y[stats::complete.cases(y), , drop = FALSE]
  p <- select_bic(y, pmax)
  e <- lag_matrix(y, p)
  out <- list()
  for (target in colnames(y)) {
    other <- setdiff(colnames(y), target)
    lhs <- paste0(target, "_L0")
    rhs_full <- setdiff(names(e), paste0(colnames(y), "_L0"))
    rhs_restr <- rhs_full[!startsWith(rhs_full, paste0(other, "_L"))]
    full <- lm(reformulate(rhs_full, lhs), data = e)
    restr <- lm(reformulate(rhs_restr, lhs), data = e)
    wt <- lmtest::waldtest(full, restr,
                           vcov = function(f) sandwich::NeweyWest(f, prewhite = FALSE),
                           test = "F")
    lb <- Box.test(residuals(full), lag = LB_LAGS, type = "Ljung-Box", fitdf = ncol(y) * p)
    out[[target]] <- data.frame(
      sample = label, observations = nrow(e), lag_order = p,
      hypothesis = paste(other, "helps predict", target),
      hac_F = wt$F[2], hac_p_value = wt$`Pr(>F)`[2],
      ljung_box_p = lb$p.value
    )
  }
  res <- do.call(rbind, out)
  res$residuals_ok <- all(res$ljung_box_p >= ALPHA)
  res
}

w_changes <- function(from, to) {
  x <- w[w$date >= from & w$date <= to, ]
  y <- cbind(spread = x$dsp, cds = x$dcds)
  y[stats::complete.cases(y), , drop = FALSE]
}
m$dsp_m  <- c(NA, diff(m$sp_bp))
m$dcds_m <- c(NA, diff(m$cds5y))

granger <- rbind(
  run_var(w_changes(min(w$date), max(w$date)), MAX_LAG_WEEKLY, "Weekly, full CDS sample"),
  if (!is.na(ACTIVE_START))
    run_var(w_changes(ACTIVE_START, max(w$date)), MAX_LAG_WEEKLY, "Weekly, active-quote sample"),
  if (!is.na(ACTIVE_START)) {
    x <- m[m$date >= ACTIVE_START, ]
    run_var(cbind(spread = x$dsp_m, cds = x$dcds_m), MAX_LAG_DAILY, "Daily, active-quote sample")
  }
)
granger$holm_p <- p.adjust(granger$hac_p_value, method = "holm")
print(granger, row.names = FALSE)
save_tab(granger, "lead_lag_tests.csv")

# --- Robustness of the weekly active-quote result (fixed in advance) ---
#  R1: stop before September 2026, so the October episode is excluded.
#  R2: timing check. Bond yields and CDS quotes are stamped at different
#      times of day. Sample the CDS quote one matched trading day BEFORE
#      the bond observation in each week; a lead that survives cannot
#      come from CDS being observed later in the same day.
#  Also reported: sum of the lagged CDS coefficients in the spread
#  equation (sign and size of the predictive relation).
cds_lag_sum <- function(y, p) {
  e <- lag_matrix(y[stats::complete.cases(y), , drop = FALSE], p)
  rhs <- setdiff(names(e), c("spread_L0", "cds_L0"))
  fit <- lm(reformulate(rhs, "spread_L0"), data = e)
  idx <- grep("^cds_L", names(coef(fit)))
  V <- sandwich::NeweyWest(fit, prewhite = FALSE)[idx, idx]
  s <- sum(coef(fit)[idx]); se <- sqrt(sum(V))
  c(sum = s, se = se, p = 2 * pnorm(-abs(s / se)))
}

robust <- NULL
if (!is.na(ACTIVE_START)) {
  r1 <- run_var(w_changes(ACTIVE_START, as.Date("2026-08-31")), MAX_LAG_WEEKLY,
                "R1: weekly, active-quote sample to Aug 2026")
  # R2: within each week, bond = last matched day; CDS = the day before it
  ma <- m[m$date >= ACTIVE_START, ]
  ma$cds_prev <- c(NA, ma$cds5y[-nrow(ma)])
  w2 <- do.call(rbind, lapply(split(ma, ma$week), function(x) x[which.max(x$date), ]))
  w2 <- w2[order(w2$date), ]
  y2 <- cbind(spread = c(NA, diff(w2$sp_bp)), cds = c(NA, diff(w2$cds_prev)))
  r2 <- run_var(y2, MAX_LAG_WEEKLY, "R2: weekly, CDS sampled one day earlier")
  robust <- rbind(r1, r2)
  print(robust, row.names = FALSE)
  save_tab(robust, "lead_lag_robustness.csv")

  ya <- w_changes(ACTIVE_START, max(w$date))
  p_a <- granger$lag_order[granger$sample == "Weekly, active-quote sample"][1]
  lag_sum <- data.frame(t(cds_lag_sum(ya, p_a)))
  names(lag_sum) <- c("sum_cds_lag_coefficients", "hac_se", "p_value")
  lag_sum$lag_order <- p_a
  print(lag_sum, row.names = FALSE)
  save_tab(lag_sum, "lead_lag_coefficient_sum.csv")
}

# Johansen + VECM (D6)
johansen_block <- function(from, to, label) {
  x <- w[w$date >= from & w$date <= to, c("sp_bp", "cds5y")]
  names(x) <- c("spread", "cds")
  jo <- urca::ca.jo(x, type = "trace", ecdet = "const", K = 2, spec = "transitory")
  stat_r0 <- jo@teststat[length(jo@teststat)]
  cv_r0   <- jo@cval[nrow(jo@cval), "5pct"]
  stat_r1 <- jo@teststat[1]
  cv_r1   <- jo@cval[1, "5pct"]
  res <- data.frame(
    sample = label, weeks = nrow(x),
    trace_r0 = stat_r0, cv5_r0 = cv_r0, reject_r0 = stat_r0 > cv_r0,
    trace_r1 = stat_r1, cv5_r1 = cv_r1, reject_r1 = stat_r1 > cv_r1,
    beta_cds = NA_real_, alpha_spread = NA_real_, alpha_spread_p = NA_real_,
    alpha_cds = NA_real_, alpha_cds_p = NA_real_, gg_share_cds = NA_real_
  )
  if (res$reject_r0 && !res$reject_r1) {
    v <- urca::cajorls(jo, r = 1)
    beta <- v$beta[, 1] / v$beta[1, 1]           # normalised on spread
    s <- summary(v$rlm)
    a_sp  <- s[[1]]$coefficients["ect1", ]
    a_cds <- s[[2]]$coefficients["ect1", ]
    res$beta_cds <- -beta["cds.l1"]               # spread = beta * cds + c
    res$alpha_spread <- a_sp[1];  res$alpha_spread_p <- a_sp[4]
    res$alpha_cds    <- a_cds[1]; res$alpha_cds_p    <- a_cds[4]
    # Gonzalo-Granger: weights proportional to alpha-orthogonal
    res$gg_share_cds <- a_sp[1] / (a_sp[1] - a_cds[1])
  }
  res
}

stationarity <- rbind(
  adf_row(w$sp_bp, "Spread level (weekly)"),
  adf_row(w$cds5y, "CDS level (weekly)"),
  adf_row(w$dsp, "Spread change (weekly)"),
  adf_row(w$dcds, "CDS change (weekly)")
)
save_tab(stationarity, "stationarity_weekly.csv")

cointegration <- rbind(
  johansen_block(min(w$date), max(w$date), "Weekly, full CDS sample"),
  if (!is.na(ACTIVE_START)) johansen_block(ACTIVE_START, max(w$date), "Weekly, active-quote sample")
)
print(cointegration, row.names = FALSE)
save_tab(cointegration, "cointegration_vecm.csv")

# ============================================================
# 6. Real-economy backdrop (descriptive only)
# ============================================================

prod_file <- file.path(IN, "production", "production_indicators.csv")
mspread_file <- file.path(IN, "production", "monthly_spread_context.csv")
macro <- NULL
if (file.exists(prod_file) && file.exists(mspread_file)) {
  ip <- read.csv(prod_file); ip$date <- as.Date(ip$date)
  ms <- read.csv(mspread_file); ms$month <- as.Date(ms$month)
  done_col <- intersect(c("complete_month", "completed_calendar_month"), names(ms))
  if (length(done_col)) ms <- ms[as.logical(ms[[done_col[1]]]), ]   # complete months only
  ip_bd <- ip[ip$activity == "B-D", c("date", "index", "yoy_pct", "three_on_three_pct")]
  macro <- list(
    ip_latest = ip[ip$date == max(ip$date), ],
    ip_series = ip_bd,
    monthly_spread = ms
  )
}

# ============================================================
# 7. Figures
# ============================================================

cap_bonds <- "Sources: Banque de France (TEC10), Deutsche Bundesbank. Author's calculations in R."
cap_cds   <- "Sources: Banque de France, Deutsche Bundesbank, Investing.com (France 5Y USD CDS). Author's calculations in R."

# F1 Spread history with flagged days
f1 <- ggplot(b, aes(date, sp_bp)) +
  geom_line(colour = TEAL, linewidth = 0.4) +
  geom_point(data = b[b$reversal_flag, ], colour = RUST, size = 1.8) +
  geom_hline(yintercept = latest$sp_bp, linetype = "dashed", colour = "grey40", linewidth = 0.3) +
  labs(title = "France-Germany 10-year yield differential",
       subtitle = sprintf("Daily, %s to %s. Dashed line: latest level, %.1f bp.",
                          format(min(b$date), "%b %Y"), format(latest$date, "%d %b %Y"), latest$sp_bp),
       x = NULL, y = "Basis points",
       caption = paste("Orange points: isolated one-day reversals, flagged but not removed.", cap_bonds, sep = "\n")) +
  theme_note()
save_fig(f1, "f1_spread_history.png", linkedin = TRUE)

# F2 Episode anatomy
an <- anatomy[anatomy$episode %in% c("2011", "2026") & anatomy$observations == 60L, ]
an_long <- rbind(
  data.frame(episode = an$episode, component = "French 10y yield", bp = an$french_change_bp),
  data.frame(episode = an$episode, component = "German 10y yield", bp = an$german_change_bp),
  data.frame(episode = an$episode, component = "Spread", bp = an$spread_change_bp)
)
an_long$episode <- factor(ifelse(an_long$episode == "2011",
                                 paste0("60 obs. to ", format(peak11, "%d %b %Y")),
                                 paste0("60 obs. to ", format(peak26, "%d %b %Y"))))
an_long$component <- factor(an_long$component, levels = c("French 10y yield", "German 10y yield", "Spread"),
                            labels = c("French\n10y yield", "German\n10y yield", "Spread"))
f2 <- ggplot(an_long, aes(component, bp, fill = component)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%+.0f", bp), vjust = ifelse(bp >= 0, -0.4, 1.3)), size = 3.6) +
  geom_hline(yintercept = 0, colour = "grey40") +
  facet_wrap(~ episode) +
  scale_fill_manual(values = c(TEAL, GREY, INK), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "Similar peaks, different anatomy",
       subtitle = "Change over the 60 observations before each episode's highest unflagged reading",
       x = NULL, y = "Change, basis points", caption = cap_bonds) +
  theme_note()
save_fig(f2, "f2_episode_anatomy.png", linkedin = TRUE)

# F3 Spread vs CDS levels
lv <- rbind(
  data.frame(date = m$date, series = "OAT-Bund 10y spread", bp = m$sp_bp),
  data.frame(date = m$date, series = "France 5y CDS (USD)", bp = m$cds5y)
)
f3 <- ggplot(lv, aes(date, bp, colour = series)) +
  geom_line(linewidth = 0.45) +
  scale_colour_manual(values = c("France 5y CDS (USD)" = RUST, "OAT-Bund 10y spread" = TEAL)) +
  labs(title = "Two prices of French sovereign risk",
       subtitle = "Different maturities, currencies and benchmarks: the gap is not a tradable basis",
       x = NULL, y = "Basis points", caption = cap_cds) +
  theme_note()
save_fig(f3, "f3_spread_vs_cds.png", linkedin = TRUE)

# F4 CDS staleness audit
stale$active <- if (is.na(active_start_year)) FALSE else stale$year >= active_start_year
f4 <- ggplot(stale, aes(factor(year), 100 * unchanged_share, fill = active)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 100 * STALE_THRESHOLD, linetype = "dashed", colour = "grey40") +
  geom_text(aes(label = sprintf("%.0f%%", 100 * unchanged_share)), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c(`FALSE` = GREY, `TRUE` = RUST), guide = "none") +
  labs(title = "How often did the CDS quote not change at all?",
       subtitle = sprintf("Share of days with an identical quote to the previous day. Dashed line: %.0f%% threshold for the active-quote sample.", 100 * STALE_THRESHOLD),
       x = NULL, y = "Percent of days", caption = "Source: Investing.com France 5Y USD CDS. Author's calculations in R.") +
  theme_note()
save_fig(f4, "f4_cds_staleness.png", h = 4.8)

# F5 Weekly changes scatter by period
if (!is.na(ACTIVE_START)) {
  wc$period <- ifelse(wc$date >= ACTIVE_START,
                      paste0("From ", format(ACTIVE_START, "%Y")),
                      paste0("Before ", format(ACTIVE_START, "%Y")))
  f5 <- ggplot(wc, aes(dcds, dsp, colour = period)) +
    geom_hline(yintercept = 0, colour = "grey80") + geom_vline(xintercept = 0, colour = "grey80") +
    geom_point(alpha = 0.6, size = 1.6) +
    geom_smooth(method = "lm", se = FALSE, formula = y ~ x, linewidth = 0.8) +
    scale_colour_manual(values = c(GREY, RUST)) +
    labs(title = "Weekly changes: bond spread against CDS",
         subtitle = "Each point is one week. Lines: OLS fit by period.",
         x = "Change in 5y CDS, bp", y = "Change in 10y OAT-Bund spread, bp", caption = cap_cds) +
    theme_note()
  save_fig(f5, "f5_weekly_changes.png", w = 8, h = 6, linkedin = TRUE)
}

# F7 Rolling beta and correlation (time variation, descriptive)
RW <- PARAMS$roll_weeks
wc$roll_beta <- zoo::rollapplyr(
  cbind(wc$dsp, wc$dcds), RW,
  function(z) if (var(z[, 2]) > 0) cov(z[, 1], z[, 2]) / var(z[, 2]) else NA,
  by.column = FALSE, fill = NA)
rl <- rbind(
  data.frame(date = wc$date, stat = "Rolling beta: bp of spread per bp of CDS", value = wc$roll_beta),
  data.frame(date = wc$date, stat = "Rolling correlation of weekly changes", value = wc$roll_cor))
rl <- rl[is.finite(rl$value), ]
f7 <- ggplot(rl, aes(date, value)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  { if (!is.na(ACTIVE_START)) annotate("rect", xmin = ACTIVE_START, xmax = max(rl$date),
                                       ymin = -Inf, ymax = Inf, alpha = 0.08, fill = palette_note[["rust"]]) } +
  geom_line(colour = palette_note[["teal"]], linewidth = 0.6) +
  facet_wrap(~ stat, ncol = 1, scales = "free_y") +
  labs(title = sprintf("How tightly do bonds and CDS move together? (%d-week windows)", RW),
       subtitle = "Shaded: active-quote CDS sample. Earlier values are depressed by stale CDS quotes.",
       x = NULL, y = NULL, caption = cap_cds) +
  theme_note()
save_fig(f7, "f7_rolling_beta.png", h = 6.5)
save_tab(wc[, c("date", "dsp", "dcds", "roll_cor", "roll_beta")], "weekly_rolling_stats.csv")

# F6 Real economy
if (!is.null(macro)) {
  ms <- macro$monthly_spread
  ipx <- macro$ip_series[macro$ip_series$date >= as.Date("2015-01-01"), ]
  msx <- ms[ms$month >= as.Date("2015-01-01"), ]
  panel <- rbind(
    data.frame(date = msx$month, value = msx$spread_month_mean_bp, panel = "Spread, monthly average (bp)"),
    data.frame(date = ipx$date, value = ipx$index, panel = "Industrial production, total industry (2021 = 100)")
  )
  f6 <- ggplot(panel, aes(date, value)) +
    geom_line(colour = TEAL, linewidth = 0.5) +
    facet_wrap(~ panel, ncol = 1, scales = "free_y") +
    labs(title = sprintf("The spread and industrial production (output data to %s)", format(max(ipx$date), "%B %Y")),
         subtitle = sprintf("Production to %s; spread averages (complete months) to %s.",
                            format(max(ipx$date), "%b %Y"), format(max(msx$month), "%b %Y")),
         x = NULL, y = NULL,
         caption = "Sources: Eurostat (sts_inpr_m, SCA), Banque de France, Bundesbank. Author's calculations in R.") +
    theme_note()
  save_fig(f6, "f6_real_economy.png", h = 6.5)
}

# ============================================================
# 8. Save everything for the note
# ============================================================

results <- list(
  created = Sys.time(), as_of = AS_OF,
  bond_sample = range(b$date), cds_sample = range(m$date),
  n_bonds = nb, n_matched = nrow(m), n_weeks = nrow(w),
  latest = latest, flagged = flagged, level_context = level_context,
  top_days = top_days, peaks = peaks, anatomy = anatomy,
  stale = stale, active_start = ACTIVE_START,
  comove = comove, episode_days = episode_days,
  level_summary = level_summary,
  stationarity = stationarity, granger = granger, robust = robust,
  lag_sum = if (exists("lag_sum")) lag_sum else NULL,
  cointegration = cointegration, macro = macro,
  roll_cor_latest = tail(wc$roll_cor[is.finite(wc$roll_cor)], 1),
  parameters = list(SPIKE_BP = SPIKE_BP, STALE_THRESHOLD = STALE_THRESHOLD,
                    MAX_LAG_WEEKLY = MAX_LAG_WEEKLY, MAX_LAG_DAILY = MAX_LAG_DAILY,
                    LB_LAGS = LB_LAGS, ALPHA = ALPHA),
  session = capture.output(sessionInfo())
)
saveRDS(results, file.path(OUT, "study_results.rds"))
writeLines(results$session, file.path(OUT, "sessionInfo_study.txt"))

cat("\nSTUDY COMPLETE. Outputs in:", OUT, "\n")
