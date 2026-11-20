# ============================================================
# 03_event_study.R   (replaces 03_cds_and_event.R)
# Market reaction around dated events (rating decisions etc.).
#
# Why the change: the daily CDS VAR that used to live here ran on
# CDS quotes that were unchanged on ~50-75% of days in 2020-24, which
# biases lead-lag tests. The corrected lead-lag analysis is in
# 05_sovereign_risk_study.R. This script now does one job well:
# an event table with transparent windows.
#
# For each event in EVENTS (00_config.R):
#   pre-event drift : 5 trading days before the effective date
#   day-0 reaction  : close before effective date -> effective date
#   5-day reaction  : close before effective date -> 4 days after
# for the spread, the French yield, the Bund yield and the CDS,
# in bp and in units of trailing (pre-event) daily volatility.
# Missing observations stay NA. Nothing is filled.
# Interpretation: a reaction contains ALL news in the window,
# not only the event.
# ============================================================

source(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts", "00_config.R"))
need("zoo")

data <- load_validated()
b <- data$bonds
cds <- data$cds

series <- list(
  "Spread (bp)"        = data.frame(date = b$date, v = b$sp_bp),
  "French 10y (bp)"    = data.frame(date = b$date, v = 100 * b$fr10),
  "German 10y (bp)"    = data.frame(date = b$date, v = 100 * b$de10),
  "France 5y CDS (bp)" = data.frame(date = cds$date, v = cds$cds5y)
)

window_change <- function(x, start_idx, end_idx) {
  if (start_idx < 1 || end_idx > nrow(x) || start_idx >= end_idx) return(NA_real_)
  x$v[end_idx] - x$v[start_idx]
}

rows <- list()
for (k in seq_len(nrow(EVENTS))) {
  ev <- EVENTS[k, ]
  for (nm in names(series)) {
    x <- series[[nm]]
    x <- x[order(x$date), ]
    d <- c(NA, diff(x$v))
    i0 <- which(x$date == ev$effective_date)
    base <- if (length(i0)) i0 - 1L else NA_integer_
    pre_sd <- if (!is.na(base) && base > PARAMS$vol_window) {
      sd(d[(base - PARAMS$vol_window + 1):base], na.rm = TRUE)
    } else NA_real_
    day0 <- if (length(i0)) window_change(x, base, i0) else NA_real_
    day5 <- if (length(i0)) window_change(x, base, i0 + 4L) else NA_real_
    pre  <- if (length(i0)) window_change(x, base - 5L, base) else NA_real_
    rows[[length(rows) + 1]] <- data.frame(
      event = ev$event, announced = format(ev$announced),
      effective_date = format(ev$effective_date), measure = nm,
      pre_event_5d_bp = pre, day0_bp = day0, day0_in_trailing_sd = day0 / pre_sd,
      five_day_bp = day5, five_day_in_trailing_sd = day5 / (pre_sd * sqrt(5)),
      status = if (!length(i0)) "Pending: effective date not in data"
               else if (is.na(day5)) "Partial: fewer than 5 days after event"
               else "Complete"
    )
  }
}
event_table <- do.call(rbind, rows)
print(event_table, row.names = FALSE)
write.csv(event_table, file.path(OUT_EVENT, "event_reactions.csv"), row.names = FALSE)

if (any(event_table$status != "Complete")) {
  message("Some events are pending or partial. Download data covering at least five ",
          "trading days after each effective date and move AS_OF forward in 00_config.R.")
}

cat(
  "\nInterpretation notes:\n",
  "- Reactions include all news in the window, not only the event.\n",
  "- 'in trailing sd' scales by volatility of the 250 days before the event; descriptive only.\n",
  "- CDS (5y, USD) and yields (10y, EUR) are observed at different times of day.\n",
  sep = "")
cat("\nSTEP 3 COMPLETE.\n")
