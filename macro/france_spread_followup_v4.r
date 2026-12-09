
# ============================================================
# FRANCE: SOVEREIGN SPREAD, INDUSTRIAL ACTIVITY AND INFLATION  (v4)
# v4 = v3 + two robustness checks for the main result, nothing else changed:
#   (A) Italian-control variant re-estimated excluding 2020 and with a COVID dummy;
#   (B) one joint test per variant: the AVERAGE cumulative response over months 6-11,
#       estimated in a single regression (HAC lag 12), instead of 13 separate horizons.
#   Outputs are saved next to this script (output_spread_v4/), whatever the working directory.
# v3 changes vs v2 (all else identical):
#   (1) HICP from ei_cphi_m (2025-based index, continues into 2026), fallback to prc_hicp_midx;
#   (2) series end dates printed and saved BEFORE any model is estimated;
#   (3) outputs written to output_spread_v3/ so v2 results stay available for comparison;
#   (4) extra LP variant "FR spread: + IT spread control": the French spread shock holding the
#       contemporaneous Italian spread change fixed (isolates the France-specific component).
#       Reported ALONGSIDE the baseline, not instead of it.
# Fixes vs v1: sample-end diagnostics + optional ECB yield extension, Holm-adjusted
# DM p-values, SSR only for growth, shocks scaled to historical sd with prediction
# intervals, LP effects per +1 sd, COVID/ex-2020 robustness, Italy placebo.
# Run locally (internet needed). v2 information cutoff: 23 Oct 2026; v3 run: December 2026.
# ============================================================
rm(list = ls())
pk <- c("eurostat","dplyr","tidyr","lubridate","zoo","forecast","lmtest","sandwich","ggplot2")
for (p in pk) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
invisible(lapply(pk, library, character.only = TRUE))

## v4: save outputs next to the script, independent of the R working directory
script_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "")
if (script_dir == "" && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
  script_dir <- dirname(rstudioapi::getSourceEditorContext()$path)
if (script_dir == "") script_dir <- getwd()
OUT <- file.path(script_dir, "output_spread_v4"); dir.create(OUT, showWarnings = FALSE)
cat("Outputs will be saved in:", OUT, "\n")
START   <- as.Date("2004-10-01")
H_SET   <- c(1, 3, 6)
TEST_N  <- 60
WIN     <- 120
LP_H    <- 12
EXTEND_YIELDS_ECB <- TRUE     # tries to extend country yields from the ECB Data Portal (safe to fail)
SHOCK_SD <- c(Stabilise = -1, Persist = 0, Escalate_1sd = 1, Escalate_2sd = 2)  # ASSUMPTIONS, in sd units
COVID <- c(as.Date("2020-03-01"), as.Date("2020-09-01"))

# ---------- 1. DATA ----------
clean_eurostat_cache()
tcol <- function(x) intersect(c("TIME_PERIOD","time"), names(x))[1]
tidy <- function(x) { x$date <- as.Date(x[[tcol(x)]]); x[order(x$date), ] }

y_raw <- tidy(get_eurostat("irt_lt_mcby_m", time_format = "date"))
yld <- y_raw %>% filter(geo %in% c("FR","DE","IT","ES")) %>%
  select(date, geo, values) %>% pivot_wider(names_from = geo, values_from = values) %>%
  rename(y_fr = FR, y_de = DE, y_it = IT, y_es = ES)

## Optional: extend yields with the ECB Data Portal (long-term rates for convergence purposes)
if (EXTEND_YIELDS_ECB) {
  ecb_get <- function(cc) {
    u <- paste0("https://data-api.ecb.europa.eu/service/data/IRS/M.", cc,
                ".L.L40.CI.0.EUR.N.Z?format=csvdata&startPeriod=2004-01")
    z <- read.csv(u, stringsAsFactors = FALSE)
    data.frame(date = as.Date(paste0(z$TIME_PERIOD, "-01")), v = z$OBS_VALUE)
  }
  ext <- tryCatch({
    e <- lapply(c(FR="FR", DE="DE", IT="IT", ES="ES"), ecb_get)
    Reduce(function(a, b) full_join(a, b, by = "date"),
           Map(function(d, nm) setNames(d, c("date", nm)), e, c("e_fr","e_de","e_it","e_es")))
  }, error = function(z) { message("ECB extension failed (continuing with Eurostat only): ", conditionMessage(z)); NULL })
  if (!is.null(ext)) {
    yld <- full_join(yld, ext, by = "date") %>% arrange(date) %>%
      mutate(y_fr = coalesce(y_fr, e_fr), y_de = coalesce(y_de, e_de),
             y_it = coalesce(y_it, e_it), y_es = coalesce(y_es, e_es)) %>%
      select(date, y_fr, y_de, y_it, y_es)
  }
}
yld <- yld %>% mutate(s_fr = y_fr - y_de, s_it = y_it - y_de, s_es = y_es - y_de)

ip_raw <- tidy(get_eurostat("sts_inpr_m", time_format = "date"))
IP_UNIT <- sort(unique(ip_raw$unit[grepl("^I", ip_raw$unit)]), decreasing = TRUE)[1]
ip <- ip_raw %>% filter(geo == "FR", nace_r2 == "B-D", s_adj == "SCA", unit == IP_UNIT) %>%
  select(date, ip = values)

## v3: HICP from ei_cphi_m, whose 2025-based index continues into 2026.
## prc_hicp_midx (used in v2) stops in December 2025 for the old index bases,
## which cut the whole macro sample at 2025-12. Fallback keeps the script running.
get_hicp_v3 <- function() {
  e <- tidy(get_eurostat("ei_cphi_m", time_format = "date"))
  e <- e[e$geo == "FR", ]
  ind_col <- intersect(c("indic", "coicop", "indic_cp"), names(e))[1]
  e <- e[grepl("HI00$|^CP00$|^TOTAL$", e[[ind_col]]), ]
  idx_units <- sort(unique(e$unit[grepl("^HICP[0-9]{4}$", e$unit)]), decreasing = TRUE)
  if (length(idx_units) == 0) stop("no HICP index unit found in ei_cphi_m")
  u <- idx_units[1]
  cat("HICP source: ei_cphi_m |", ind_col, "=", unique(e[[ind_col]]), "| unit =", u, "\n")
  out <- e[e$unit == u, c("date", "values")]; names(out) <- c("date", "hicp")
  list(data = out[!is.na(out$hicp), ], unit = paste0("ei_cphi_m:", u))
}
hp <- tryCatch(get_hicp_v3(), error = function(z) {
  message("ei_cphi_m failed (", conditionMessage(z), "); falling back to prc_hicp_midx (ends 2025-12)")
  hp_raw <- tidy(get_eurostat("prc_hicp_midx", time_format = "date"))
  u <- if (any(hp_raw$unit == "I15")) "I15" else tail(sort(unique(hp_raw$unit[grepl("^I", hp_raw$unit)])), 1)
  list(data = hp_raw %>% filter(geo == "FR", coicop == "CP00", unit == u) %>% select(date, hicp = values),
       unit = paste0("prc_hicp_midx:", u))
})
hicp <- hp$data; HP_UNIT <- hp$unit

## DIAGNOSTIC: last available month of each series (this was the binding constraint in v1)
ends <- data.frame(series = c("FR yield","DE yield","IT yield","IP","HICP"),
                   last_obs = as.character(c(max(yld$date[!is.na(yld$y_fr)]), max(yld$date[!is.na(yld$y_de)]),
                                             max(yld$date[!is.na(yld$y_it)]), max(ip$date), max(hicp$date))))
print(ends); write.csv(ends, file.path(OUT, "series_end_dates.csv"), row.names = FALSE)
cat("Units -> IP:", IP_UNIT, "| HICP:", HP_UNIT, "\n")
cat("v3 CHECK: the macro sample ends at the EARLIEST of these dates. If HICP still shows 2025-12,\n",
    "the ei_cphi_m download failed: stop and check the message above before reading results.\n")

# ---------- 2. TRANSFORMATIONS ----------
hts  <- ts(log(hicp$hicp), frequency = 12, start = c(year(hicp$date[1]), month(hicp$date[1])))
hstl <- stl(hts, s.window = 13, robust = TRUE)
hicp$lsa <- as.numeric(hts - hstl$time.series[, "seasonal"])

lagit <- function(x, k) dplyr::lag(x, k)
dat <- yld %>% inner_join(ip, by = "date") %>% inner_join(hicp, by = "date") %>%
  filter(date >= START) %>% arrange(date) %>%
  mutate(g = 100 * c(NA, diff(log(ip))), infl = 100 * c(NA, diff(lsa)),
         ds = c(NA, diff(s_fr)), dit = c(NA, diff(s_it)), dde = c(NA, diff(y_de)),
         g_l0 = g, g_l1 = lagit(g,1), i_l0 = infl, i_l1 = lagit(infl,1),
         ds_l0 = ds, ds_l1 = lagit(ds,1), dit_l0 = dit, dit_l1 = lagit(dit,1), dde_l0 = dde,
         covid = as.numeric(date >= COVID[1] & date <= COVID[2]))
SD_DS <- sd(dat$ds, na.rm = TRUE); SD_DIT <- sd(dat$dit, na.rm = TRUE)
cat(sprintf("Macro sample: %s to %s | N = %d | sd(ds) = %.3f pp\n",
            min(dat$date), max(dat$date), nrow(dat), SD_DS))
write.csv(dat, file.path(OUT, "monthly_dataset.csv"), row.names = FALSE)

# ---------- 3. MARKET-STRESS DESCRIPTIVES (uses full yield sample, not the macro sample) ----------
mk <- yld %>% filter(date >= START, !is.na(s_fr))
cat(sprintf("Latest FR-DE monthly spread in yield data: %.2f pp (%s); percentile: %.0f%%\n",
            tail(mk$s_fr, 1), format(max(mk$date)), 100 * ecdf(mk$s_fr)(tail(mk$s_fr, 1))))
p1 <- mk %>% select(date, `FR-DE` = s_fr, `IT-DE` = s_it, `ES-DE` = s_es) %>%
  pivot_longer(-date) %>% filter(!is.na(value)) %>%
  ggplot(aes(date, value, colour = name)) + geom_line() + theme_minimal() +
  labs(title = "10Y spreads vs Germany (monthly average, pp)", x = NULL, y = "pp", colour = NULL)
ggsave(file.path(OUT, "spreads.png"), p1, width = 9, height = 4.5, dpi = 150)
print(round(cor(dat[, c("g","infl","ds","dit","dde")], use = "complete.obs"), 3))

# ---------- 4. OUT-OF-SAMPLE DIRECT FORECASTS ----------
SPEC <- list(
  g = list(M0 = c("g_l0","g_l1"), M1 = c("g_l0","g_l1","ds_l0","ds_l1"),
           M2 = c("g_l0","g_l1","ds_l0","ds_l1","dit_l0","dde_l0")),
  infl = list(M0 = c("i_l0","i_l1"), M1 = c("i_l0","i_l1","ds_l0","ds_l1"),
              M2 = c("i_l0","i_l1","ds_l0","ds_l1","dit_l0","dde_l0")))
cd <- na.omit(dat[, c("date","g","infl","g_l0","g_l1","i_l0","i_l1","ds_l0","ds_l1","dit_l0","dde_l0")])
n  <- nrow(cd)

fc_direct <- function(target, xn, h, scheme) {
  origins <- (n - TEST_N):(n - h)
  out <- data.frame(origin = origins, fc = NA_real_, act = NA_real_)
  for (k in seq_along(origins)) {
    t   <- origins[k]
    idx <- if (scheme == "recursive") 1:(t - h) else max(1, t - h - WIN + 1):(t - h)
    tr  <- cd[idx, xn, drop = FALSE]; tr$.y <- cd[[target]][idx + h]
    out$fc[k]  <- predict(lm(.y ~ ., data = tr), newdata = cd[t, xn, drop = FALSE])
    out$act[k] <- cd[[target]][t + h]
  }
  out$err <- out$act - out$fc; out
}
rmsfe <- function(e) sqrt(mean(e^2)); mafe <- function(e) mean(abs(e))

res <- list(); k <- 0
for (target in c("g","infl")) for (h in H_SET) for (sch in c("recursive","rolling")) {
  fcs <- lapply(SPEC[[target]], function(xn) fc_direct(target, xn, h, sch))
  e0  <- fcs$M0$err
  for (m in names(fcs)) {
    e <- fcs[[m]]$err
    dm <- if (m == "M0") NULL else tryCatch(dm.test(e, e0, h = h, power = 2, alternative = "two.sided"),
                                            error = function(z) NULL)
    k <- k + 1
    res[[k]] <- data.frame(target, h, scheme = sch, model = m,
      RMSFE = rmsfe(e), MAFE = mafe(e), rel_RMSFE = rmsfe(e) / rmsfe(e0),
      dir_hit = if (target == "g") mean(sign(fcs[[m]]$fc) == sign(fcs[[m]]$act)) else NA_real_,
      DM_stat = if (is.null(dm)) NA_real_ else unname(dm$statistic),
      DM_p    = if (is.null(dm)) NA_real_ else dm$p.value)
  }
}
fc_tab <- do.call(rbind, res)
fc_tab$DM_p_holm <- p.adjust(fc_tab$DM_p, method = "holm")     # multiple-testing correction
num <- c("RMSFE","MAFE","rel_RMSFE","dir_hit","DM_stat","DM_p","DM_p_holm")
fc_tab[, num] <- round(fc_tab[, num], 4)
print(fc_tab); write.csv(fc_tab, file.path(OUT, "forecast_comparison.csv"), row.names = FALSE)
cat("\nComparisons still significant after Holm correction (10%):\n")
print(subset(fc_tab, !is.na(DM_p_holm) & DM_p_holm < 0.10))
# rel_RMSFE < 1 and DM_stat < 0 => augmented model more accurate than AR benchmark (M0).

# ---------- 5. LOCAL PROJECTIONS (per +1 sd), WITH ROBUSTNESS AND PLACEBO ----------
lp_data <- dat %>% mutate(lip = 100 * log(ip), lcp = 100 * lsa)
lp_run <- function(level_var, shock = "ds", label, dummy = FALSE, excl = NULL, extra = NULL) {
  sc <- if (shock == "ds") SD_DS else SD_DIT
  do.call(rbind, lapply(0:LP_H, function(h) {
    d <- lp_data %>% mutate(y = lead(.data[[level_var]], h) - lagit(.data[[level_var]], 1),
                            sh_l1 = lagit(.data[[shock]], 1))
    cols <- c(shock, "g_l1","i_l1","sh_l1","dde") ; if (dummy) cols <- c(cols, "covid")
    if (!is.null(extra)) cols <- c(cols, extra)   # v3: additional controls (e.g. Italian spread change)
    d <- na.omit(d[, c("date","y", cols)])
    if (!is.null(excl)) d <- d[!(d$date >= excl[1] & d$date <= excl[2]), ]
    f  <- lm(reformulate(cols, "y"), data = d)
    ct <- coeftest(f, vcov = NeweyWest(f, lag = h + 1, prewhite = FALSE))
    b <- ct[shock, 1] * sc; se <- ct[shock, 2] * sc
    data.frame(variant = label, h, beta_1sd = b, lo90 = b - 1.645*se, hi90 = b + 1.645*se, p = ct[shock, 4])
  }))
}
lp_ip <- rbind(lp_run("lip", "ds", "FR spread: baseline"),
               lp_run("lip", "ds", "FR spread: + IT spread control", extra = "dit"),
               lp_run("lip", "ds", "FR spread: + COVID dummy", dummy = TRUE),
               lp_run("lip", "ds", "FR spread: excl. 2020", excl = c(as.Date("2020-02-01"), as.Date("2020-12-31"))),
               lp_run("lip", "ds", "FR + IT control: + COVID dummy", dummy = TRUE, extra = "dit"),
               lp_run("lip", "ds", "FR + IT control: excl. 2020", extra = "dit",
                      excl = c(as.Date("2020-02-01"), as.Date("2020-12-31"))),
               lp_run("lip", "dit", "PLACEBO: IT spread"))
lp_cp <- rbind(lp_run("lcp", "ds", "FR spread: baseline"),
               lp_run("lcp", "ds", "FR spread: + IT spread control", extra = "dit"),
               lp_run("lcp", "dit", "PLACEBO: IT spread"))
write.csv(lp_ip, file.path(OUT, "lp_ip.csv"), row.names = FALSE)
write.csv(lp_cp, file.path(OUT, "lp_hicp.csv"), row.names = FALSE)
lp_plot <- function(d, ttl) ggplot(d, aes(h, beta_1sd)) +
  geom_ribbon(aes(ymin = lo90, ymax = hi90), alpha = .25) + geom_line() +
  geom_hline(yintercept = 0, linetype = 2) + facet_wrap(~variant) + theme_minimal() +
  labs(title = ttl, subtitle = "Cumulative % response to a +1 sd spread change (90% HAC band); association, not causal",
       x = "Months after change", y = "%")
ggsave(file.path(OUT, "lp_ip.png"),   lp_plot(lp_ip, "Industrial production"), width = 10, height = 6, dpi = 150)
ggsave(file.path(OUT, "lp_hicp.png"), lp_plot(lp_cp, "HICP (seasonally adjusted)"), width = 10, height = 6, dpi = 150)
print(subset(lp_ip, variant %in% c("FR spread: baseline","FR spread: + IT spread control","PLACEBO: IT spread") & h %in% c(2,6,9,12)))

## ---------- 5b. v4 JOINT TEST: average cumulative response over months 6-11 ----------
## One regression per variant: dependent variable = mean of the cumulative responses at
## h = 6..11, so there is ONE coefficient and ONE p-value per variant (no multiple horizons).
lp_window <- function(level_var, shock = "ds", label, hs = 6:11, dummy = FALSE, excl = NULL, extra = NULL) {
  sc <- if (shock == "ds") SD_DS else SD_DIT
  d  <- lp_data %>% mutate(sh_l1 = lagit(.data[[shock]], 1))
  ys <- sapply(hs, function(h) dplyr::lead(d[[level_var]], h) - lagit(d[[level_var]], 1))
  d$y <- rowMeans(ys)
  cols <- c(shock, "g_l1","i_l1","sh_l1","dde"); if (dummy) cols <- c(cols, "covid")
  if (!is.null(extra)) cols <- c(cols, extra)
  d <- na.omit(d[, c("date","y", cols)])
  if (!is.null(excl)) d <- d[!(d$date >= excl[1] & d$date <= excl[2]), ]
  f  <- lm(reformulate(cols, "y"), data = d)
  ct <- coeftest(f, vcov = NeweyWest(f, lag = max(hs) + 1, prewhite = FALSE))
  b <- ct[shock, 1] * sc; se <- ct[shock, 2] * sc
  data.frame(outcome = level_var, variant = label, window = paste0(min(hs), "-", max(hs)),
             beta_1sd = b, lo90 = b - 1.645 * se, hi90 = b + 1.645 * se, p = ct[shock, 4], n = nrow(d))
}
EX20 <- c(as.Date("2020-02-01"), as.Date("2020-12-31"))
lp_win <- rbind(
  lp_window("lip", "ds", "FR spread: baseline"),
  lp_window("lip", "ds", "FR spread: + IT spread control", extra = "dit"),
  lp_window("lip", "ds", "FR + IT control: + COVID dummy", dummy = TRUE, extra = "dit"),
  lp_window("lip", "ds", "FR + IT control: excl. 2020", extra = "dit", excl = EX20),
  lp_window("lip", "dit", "PLACEBO: IT spread"),
  lp_window("lcp", "ds", "FR spread: baseline"),
  lp_window("lcp", "ds", "FR spread: + IT spread control", extra = "dit"),
  lp_window("lcp", "dit", "PLACEBO: IT spread"))
lp_win[, c("beta_1sd","lo90","hi90","p")] <- round(lp_win[, c("beta_1sd","lo90","hi90","p")], 4)
print(lp_win); write.csv(lp_win, file.path(OUT, "lp_window_6_11.csv"), row.names = FALSE)

# ---------- 6. SCALED CONDITIONAL SCENARIOS (assumptions, not predictions) ----------
rng <- range(cd$ds_l0); last <- tail(cd, 1)
cat(sprintf("\nHistorical range of monthly spread change: [%.2f, %.2f] pp; sd = %.3f\n", rng[1], rng[2], SD_DS))
scen <- do.call(rbind, lapply(c("g","infl"), function(target) do.call(rbind, lapply(H_SET, function(h) {
  xn <- SPEC[[target]]$M1
  tr <- cd[1:(n - h), xn, drop = FALSE]; tr$.y <- cd[[target]][(1 + h):n]
  fit <- lm(.y ~ ., data = tr)
  do.call(rbind, lapply(names(SHOCK_SD), function(s) {
    nd <- last[, xn, drop = FALSE]; nd$ds_l0 <- SHOCK_SD[[s]] * SD_DS; nd$ds_l1 <- 0
    pr <- predict(fit, newdata = nd, interval = "prediction", level = 0.80)
    data.frame(target, h, scenario = s, shock_pp = SHOCK_SD[[s]] * SD_DS,
               forecast = pr[1], lo80 = pr[2], hi80 = pr[3],
               inside_hist_range = (SHOCK_SD[[s]] * SD_DS >= rng[1] & SHOCK_SD[[s]] * SD_DS <= rng[2]))
  }))
}))))
scen[, c("shock_pp","forecast","lo80","hi80")] <- round(scen[, c("shock_pp","forecast","lo80","hi80")], 3)
print(scen); write.csv(scen, file.path(OUT, "scenarios.csv"), row.names = FALSE)
# Scenario intervals are wide and the AR benchmark beats the augmented model out of sample:
# use these ONLY as sensitivity illustrations.

writeLines(capture.output(sessionInfo()), file.path(OUT, "sessionInfo.txt"))
cat("\nDone. Outputs in:", normalizePath(OUT), "\n")
