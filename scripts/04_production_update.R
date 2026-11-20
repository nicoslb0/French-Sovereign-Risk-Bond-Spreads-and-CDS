# ============================================================
# 04_production_update.R
# Latest French industrial production + monthly spread context.
# Changes vs previous version:
#   - settings from 00_config.R
#   - FIX: a month is "complete" only if the market data reach that
#     month's last weekday (October 2026 was wrongly marked complete
#     with data only to 23 October)
#   - spread taken from validated_data.rds (one source of truth)
#   - research-vintage record kept
# No HICP, no forecasting, no causal claims.
# ============================================================

source(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts", "00_config.R"))
need(c("eurostat", "ggplot2"))
library(ggplot2)

ACTIVITIES <- c("B-D", "C")
UNIT <- "I21"
START <- as.Date("2004-01-01")
LABELS <- c("B-D" = "Total industry excluding construction", "C" = "Manufacturing")

# ---------- 1. Download ----------
raw <- eurostat::get_eurostat(
  id = "sts_inpr_m",
  filters = list(geo = "FR", nace_r2 = ACTIVITIES, s_adj = "SCA", unit = UNIT),
  time_format = "date", cache = FALSE)
download_time <- Sys.time()

date_column <- intersect(c("TIME_PERIOD", "time"), names(raw))
if (length(date_column) != 1L) stop("Unexpected Eurostat date column: ", paste(names(raw), collapse = ", "))
if (!all(c("geo", "nace_r2", "s_adj", "unit", "values") %in% names(raw))) {
  stop("Unexpected Eurostat layout: ", paste(names(raw), collapse = ", "))
}
raw$date <- as.Date(raw[[date_column]])
raw <- raw[raw$geo == "FR" & raw$nace_r2 %in% ACTIVITIES & raw$s_adj == "SCA" & raw$unit == UNIT &
           !is.na(raw$date) & is.finite(raw$values) & raw$date >= START & raw$date <= AS_OF, ]
if (!nrow(raw)) stop("No observations returned for the requested filters.")
saveRDS(raw, file.path(OUT_PROD, "eurostat_download_snapshot.rds"))
write.csv(raw, file.path(OUT_PROD, "eurostat_download_snapshot.csv"), row.names = FALSE)

# ---------- 2. Indicators ----------
make_indicators <- function(activity) {
  x <- raw[raw$nace_r2 == activity, c("date", "values")]
  names(x)[2] <- "index"
  x <- x[order(x$date), ]; rownames(x) <- NULL
  if (nrow(x) < 36L) stop(activity, ": insufficient history.")
  if (anyDuplicated(x$date)) stop(activity, ": duplicate dates.")
  if (any(x$index <= 0)) stop(activity, ": non-positive index values.")
  expected <- seq(min(x$date), max(x$date), by = "month")
  if (length(expected) != nrow(x) || !all(x$date == expected)) stop(activity, ": missing months.")
  n <- nrow(x)
  x$activity <- activity
  x$mom_pct <- c(NA, 100 * (x$index[-1] / x$index[-n] - 1))
  x$yoy_pct <- c(rep(NA, 12), 100 * (x$index[13:n] / x$index[1:(n - 12)] - 1))
  x$ma3 <- as.numeric(stats::filter(x$index, rep(1 / 3, 3), sides = 1))
  x$three_on_three_pct <- c(rep(NA, 3), 100 * (x$ma3[4:n] / x$ma3[1:(n - 3)] - 1))
  x
}
production <- do.call(rbind, lapply(ACTIVITIES, make_indicators))
production <- production[order(production$activity, production$date), ]
write.csv(production, file.path(OUT_PROD, "production_indicators.csv"), row.names = FALSE)

snapshot <- do.call(rbind, lapply(ACTIVITIES, function(a) {
  last <- tail(production[production$activity == a, ], 1)
  data.frame(research_date = format(AS_OF), activity_code = a, activity = LABELS[[a]],
             latest_observation = format(last$date, "%Y-%m"), index_2021_100 = last$index,
             mom_pct = last$mom_pct, yoy_pct = last$yoy_pct,
             three_on_three_pct = last$three_on_three_pct)
}))
print(snapshot, row.names = FALSE)
write.csv(snapshot, file.path(OUT_PROD, "production_snapshot.csv"), row.names = FALSE)

# ---------- 3. Charts ----------
production$activity_label <- LABELS[production$activity]
p_level <- ggplot(production, aes(date, index)) +
  geom_line(colour = palette_note[["teal"]]) +
  facet_wrap(~ activity_label, ncol = 1) +
  labs(title = "France: industrial production",
       subtitle = paste("Seasonally and calendar adjusted; research date", AS_OF),
       x = NULL, y = "Index: 2021 = 100", caption = "Source: Eurostat, sts_inpr_m.") +
  theme_note()
ggsave(file.path(OUT_PROD, "production_levels.png"), p_level, width = 10, height = 7, dpi = 180, bg = "white")

p_growth <- ggplot(production[production$date >= as.Date("2023-01-01"), ], aes(date, mom_pct)) +
  geom_col(fill = palette_note[["teal"]], na.rm = TRUE) +
  geom_hline(yintercept = 0, colour = "grey40") +
  facet_wrap(~ activity_label, ncol = 1) +
  labs(title = "France: monthly industrial-production growth", x = NULL,
       y = "Percent month on month", caption = "Source: Eurostat. Calculations performed locally in R.") +
  theme_note()
ggsave(file.path(OUT_PROD, "production_growth_recent.png"), p_growth, width = 10, height = 7, dpi = 180, bg = "white")

# ---------- 4. Monthly spread context ----------
bonds <- load_validated()$bonds
bonds <- bonds[bonds$date <= AS_OF, ]
bonds$month <- as.Date(format(bonds$date, "%Y-%m-01"))
monthly <- do.call(rbind, lapply(split(bonds, bonds$month), function(x) {
  data.frame(month = x$month[1], spread_month_mean_bp = mean(x$sp_bp),
             spread_month_mean_excl_flagged_bp = mean(x$sp_bp[!x$reversal_flag]),
             matched_observations = nrow(x), latest_source_date = max(x$date))
}))
last_weekday <- function(m) {
  end <- seq(m, by = "month", length.out = 2)[2] - 1
  while (format(end, "%u") %in% c("6", "7")) end <- end - 1
  end
}
# A month is complete if later market data exist (so the month is over in
# the data), or if its data reach within 2 days of its last weekday.
monthly$month_last_weekday <- as.Date(vapply(monthly$month, function(m) as.numeric(last_weekday(m)), numeric(1)))
last_month_in_data <- max(monthly$month)
monthly$complete_month <- monthly$month < last_month_in_data |
  monthly$latest_source_date >= monthly$month_last_weekday - 2
write.csv(monthly, file.path(OUT_PROD, "monthly_spread_context.csv"), row.names = FALSE)

ip_total <- production[production$activity == "B-D", c("date", "index", "mom_pct", "yoy_pct", "three_on_three_pct")]
hist_spread <- monthly[monthly$complete_month, ]
names(hist_spread)[names(hist_spread) == "month"] <- "date"
panel <- merge(ip_total, hist_spread, by = "date")
write.csv(panel, file.path(OUT_PROD, "production_spread_history.csv"), row.names = FALSE)

cat("\nIncomplete months excluded from the panel:",
    paste(format(monthly$month[!monthly$complete_month], "%Y-%m"), collapse = ", "), "\n")

# ---------- 5. Vintage record ----------
writeLines(c(
  paste("Research date:", AS_OF),
  paste("Actual download time:", format(download_time)),
  "Source: Eurostat sts_inpr_m; France; B-D and C; SCA; I21.",
  "Growth rates calculated locally from index levels.",
  "The download uses the currently available revised history, not real-time vintages.",
  "Descriptive evidence only: no forecasting model, no causal claims."
), file.path(OUT_PROD, "method_and_vintage.txt"))

cat("\nSTEP 4 COMPLETE.\n")
