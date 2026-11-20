# ============================================================
# 02_market_analysis.R
# Snapshot, historical context, decomposition, recent moves,
# static and interactive charts.
# Changes vs previous version:
#   - percentile and 2011 comparison reported with AND without
#     flagged one-day reversals (the raw 2011 maximum, 225.1 bp,
#     is a one-day data reversal)
#   - recent moves scaled by trailing (lagged) 250-day volatility,
#     not by full-sample volatility
#   - object 'c' renamed (it masked base::c)
#   - optional France vs Italy spread chart
# ============================================================

source(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts", "00_config.R"))
need(c("ggplot2", "plotly", "htmlwidgets", "zoo"))
library(ggplot2)

data <- load_validated()
b <- data$bonds
cds <- data$cds
if (is.null(b$reversal_flag)) b$reversal_flag <- flag_reversals(b$sp_bp)

n <- nrow(b)
latest <- b[n, ]
clean <- b[!b$reversal_flag, ]

# ---------- 1. Snapshot ----------
last_higher <- function(x) {
  i <- which(x$sp_bp[x$date < latest$date] >= latest$sp_bp)
  if (length(i)) format(x$date[max(i)]) else "None earlier in sample"
}
snapshot <- data.frame(
  observation_date = format(latest$date),
  french_yield_pct = latest$fr10,
  german_yield_pct = latest$de10,
  spread_bp = latest$sp_bp,
  spread_change_bp = latest$dsp_bp,
  percentile_all_days = 100 * mean(b$sp_bp <= latest$sp_bp),
  percentile_excl_flagged = 100 * mean(clean$sp_bp <= latest$sp_bp),
  days_at_or_above_excl_flagged = sum(clean$sp_bp >= latest$sp_bp),
  previous_date_equal_or_higher = last_higher(clean)
)
print(snapshot, row.names = FALSE)

# ---------- 2. Comparison with 2011-2012 ----------
crisis_peak <- function(x) {
  y <- x[x$date >= PARAMS$episode_2011[1] & x$date <= PARAMS$episode_2011[2], ]
  y[which.max(y$sp_bp), ]
}
p_all <- crisis_peak(b); p_clean <- crisis_peak(clean)
crisis_comparison <- data.frame(
  basis = c("All days", "Excluding flagged one-day reversals"),
  latest_date = format(latest$date),
  latest_spread_bp = latest$sp_bp,
  crisis_peak_date = format(c(p_all$date, p_clean$date)),
  crisis_peak_bp = c(p_all$sp_bp, p_clean$sp_bp),
  difference_from_peak_bp = latest$sp_bp - c(p_all$sp_bp, p_clean$sp_bp)
)
print(crisis_comparison, row.names = FALSE)

# ---------- 3. Decomposition (matched observations) ----------
windows <- c(1L, 5L, 20L, 60L, 250L)
windows <- windows[windows < n]
decomposition <- do.call(rbind, lapply(windows, function(k) {
  e <- b[n - k, ]
  data.frame(observations_back = k, start_date = format(e$date), end_date = format(latest$date),
             spread_change_bp = latest$sp_bp - e$sp_bp,
             french_yield_change_bp = 100 * (latest$fr10 - e$fr10),
             german_yield_change_bp = 100 * (latest$de10 - e$de10))
}))
stopifnot(all(abs(decomposition$spread_change_bp -
  (decomposition$french_yield_change_bp - decomposition$german_yield_change_bp)) < 1e-8))
print(decomposition, row.names = FALSE)

# ---------- 4. Recent moves vs trailing volatility ----------
# Today's change divided by the s.d. of the previous 250 daily changes.
# Descriptive scale only: not a probability, not a crisis test.
ok <- !is.na(b$dsp_bp) & b$gap_days <= 4 & !b$reversal_flag
dsp_for_vol <- ifelse(ok, b$dsp_bp, NA)
b$trailing_sd_bp <- rolling_sd_lagged(dsp_for_vol)
b$move_in_trailing_sd <- b$dsp_bp / b$trailing_sd_bp
recent_moves <- b[b$date >= as.Date("2026-09-01"),
                  c("date", "sp_bp", "dsp_bp", "d_fr_bp", "d_de_bp",
                    "trailing_sd_bp", "move_in_trailing_sd", "gap_days")]
print(tail(recent_moves, 10), row.names = FALSE)

# ---------- 5. Static chart ----------
p <- ggplot(b, aes(date, sp_bp)) +
  geom_line(colour = palette_note[["teal"]], linewidth = 0.45) +
  geom_point(data = b[b$reversal_flag, ], colour = palette_note[["rust"]], size = 1.6) +
  labs(title = "France-Germany 10-year yield differential",
       subtitle = paste("French TEC10 minus 10-year Bund yield; latest observation:",
                        format(latest$date)),
       x = NULL, y = "Basis points",
       caption = paste("Orange points: isolated one-day reversals (flagged, not removed).",
                       "Methods and observation times differ across sources.")) +
  theme_note()
ggsave(file.path(OUT, "spread_history.png"), p, width = 11, height = 5, dpi = 180, bg = "white")

if (!is.null(b$it_sp_bp) && any(is.finite(b$it_sp_bp))) {
  cmp <- rbind(
    data.frame(date = b$date, series = "France - Germany", bp = b$sp_bp),
    data.frame(date = b$date, series = "Italy - Germany", bp = b$it_sp_bp)
  )
  cmp <- cmp[is.finite(cmp$bp) & cmp$date >= as.Date("2020-01-01"), ]
  p_it <- ggplot(cmp, aes(date, bp, colour = series)) +
    geom_line(linewidth = 0.45) +
    scale_colour_manual(values = unname(palette_note[c("teal", "rust")])) +
    labs(title = "France and Italy against Germany, 10-year",
         x = NULL, y = "Basis points",
         caption = "Italy series is optional input; sources and observation times differ.") +
    theme_note()
  ggsave(file.path(OUT, "spread_france_vs_italy.png"), p_it, width = 11, height = 5, dpi = 180, bg = "white")
}

# ---------- 6. Interactive charts ----------
interactive_spread <- plotly::plot_ly(
  b, x = ~date, y = ~sp_bp, type = "scatter", mode = "lines", name = "TEC10 minus Bund",
  line = list(color = palette_note[["teal"]]),
  hovertemplate = "%{x|%d %b %Y}<br>%{y:.1f} bp<extra></extra>")
interactive_spread <- plotly::layout(
  interactive_spread, title = "France-Germany 10-year yield differential",
  yaxis = list(title = "Basis points"),
  xaxis = list(rangeslider = list(visible = TRUE),
               rangeselector = list(buttons = list(
                 list(count = 1, label = "1Y", step = "year", stepmode = "backward"),
                 list(count = 5, label = "5Y", step = "year", stepmode = "backward"),
                 list(step = "all", label = "All")))))
htmlwidgets::saveWidget(interactive_spread, file.path(OUT, "spread_interactive.html"), selfcontained = FALSE)

interactive_cds <- plotly::plot_ly(
  cds, x = ~date, y = ~cds5y, type = "scatter", mode = "lines", name = "France 5Y USD CDS",
  line = list(color = palette_note[["rust"]]),
  hovertemplate = "%{x|%d %b %Y}<br>%{y:.2f} bp<extra></extra>")
interactive_cds <- plotly::layout(interactive_cds, title = "France 5-year USD CDS",
                                  yaxis = list(title = "Basis points"),
                                  xaxis = list(rangeslider = list(visible = TRUE)))
htmlwidgets::saveWidget(interactive_cds, file.path(OUT, "cds_interactive.html"), selfcontained = FALSE)

# ---------- 7. Save ----------
write.csv(snapshot, file.path(OUT, "snapshot.csv"), row.names = FALSE)
write.csv(crisis_comparison, file.path(OUT, "crisis_comparison.csv"), row.names = FALSE)
write.csv(decomposition, file.path(OUT, "decomposition.csv"), row.names = FALSE)
write.csv(recent_moves, file.path(OUT, "recent_moves.csv"), row.names = FALSE)

cat("\nSTEP 2 COMPLETE.\n")
