# ============================================================
# 07_macro_update.R
# December 2026 update: OAT-Bund spread through 2026 with rating
# actions and GDP releases, and French quarterly GDP underneath.
# Inputs: validated data (01_import.R), EVENTS (00_config.R),
#         data/macro/france_gdp_qoq.csv (INSEE, vintage per row).
# ============================================================
source(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts", "00_config.R"))
need(c("ggplot2", "patchwork"))
suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })

v <- readRDS(file.path(OUT, "validated_data.rds"))
bonds <- v$bonds

gdp <- read.csv(file.path(PROJECT, "data", "macro", "france_gdp_qoq.csv"))
gdp$mid <- as.Date(paste0(substr(gdp$quarter, 1, 4), "-",
                          c("02", "05", "08", "11")[as.integer(substr(gdp$quarter, 7, 7))], "-15"))

start <- as.Date("2026-01-01"); end_axis <- as.Date("2026-12-20")
b <- bonds[bonds$date >= start & bonds$date <= AS_OF, ]

ev <- EVENTS
ev$type    <- ifelse(grepl("^INSEE", ev$event), "GDP release", "Rating action")
ev$in_data <- ev$effective_date <= max(b$date)
ev$label   <- sub(" \\(.*", "", ev$event)
ev$label   <- sub("Moody's rating review", "Moody's: no action", ev$label)
ev$num     <- seq_len(nrow(ev))
ev$y       <- max(b$sp_bp, na.rm = TRUE) + 8
key <- paste0(ev$num, " ", ev$label, " (", format(ev$effective_date, "%d %b"),
              ifelse(ev$in_data, ")", ", pending)"), collapse = "   ")

p1 <- ggplot(b, aes(date, sp_bp)) +
  geom_vline(data = ev, aes(xintercept = effective_date, colour = type,
                            linetype = ifelse(in_data, "in data", "after data end")),
             linewidth = 0.5, show.legend = FALSE) +
  geom_line(colour = "#0B2545", linewidth = 0.7) +
  geom_label(data = ev, aes(x = effective_date, y = y + ifelse(num %% 2 == 0, 7, 0), label = num, fill = type),
             size = 2.8, colour = "white", linewidth = 0, label.padding = unit(0.12, "lines"), show.legend = FALSE) +
  scale_fill_manual(values = c("Rating action" = "#C62828", "GDP release" = "#2E7D32")) +
  scale_colour_manual(values = c("Rating action" = "#C62828", "GDP release" = "#2E7D32")) +
  scale_linetype_manual(values = c("in data" = "solid", "after data end" = "dotted")) +
  scale_x_date(limits = c(start, end_axis), date_labels = "%b", date_breaks = "1 month") +
  labs(title = "France 10y OAT-Bund spread in 2026, with rating actions and GDP releases",
       subtitle = paste0("Basis points, daily, to ", format(max(b$date), "%d %b %Y"),
                         ". Red: rating actions. Green: INSEE GDP releases."),
       caption = paste(strwrap(key, 150), collapse = "\n"), x = NULL, y = "Spread (bp)") +
  theme_note()

g <- gdp[gdp$mid >= as.Date("2025-04-01"), ]
p2 <- ggplot(g, aes(mid, gdp_qoq_pct, fill = gdp_qoq_pct < 0)) +
  geom_col(width = 60) +
  geom_text(aes(label = sprintf("%+.1f%%", gdp_qoq_pct), vjust = ifelse(gdp_qoq_pct < 0, 1.4, -0.4)), size = 2.8) +
  geom_hline(yintercept = 0, colour = "#5B6770", linewidth = 0.4) +
  scale_fill_manual(values = c(`FALSE` = "#5FA8D3", `TRUE` = "#C62828"), guide = "none") +
  scale_x_date(limits = c(as.Date("2025-04-01"), end_axis), date_labels = "%b %y", date_breaks = "3 months") +
  scale_y_continuous(limits = c(-0.35, 0.55)) +
  labs(title = "French real GDP, quarter on quarter",
       subtitle = "INSEE, latest vintage. Q2 2026 is +0.02% unrounded.",
       x = NULL, y = "%",
       caption = "Sources: Banque de France, Bundesbank (yields); INSEE (GDP); Scope, Moody's, Fitch, S&P announcements. Author's calculations.") +
  theme_note()

f <- file.path(OUT_STUDY, "figures", "fig_dec_update_spread_events_gdp.png")
ggsave(f, p1 / p2 + plot_layout(heights = c(2.2, 1)), width = 10, height = 7.5, dpi = 200, bg = "white")
cat("Saved", f, "\n")
