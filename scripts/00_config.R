# ============================================================
# 00_config.R
# Shared settings and helpers for the France sovereign-risk
# pipeline. Every other script sources this file first.
# Change settings HERE only.
# ============================================================

options(error = NULL, stringsAsFactors = FALSE)

# ---------- Paths ----------
# Repository root: run scripts from the repo root (or open the .Rproj).
PROJECT <- normalizePath(if (basename(getwd()) == "scripts") ".." else ".")
if (!file.exists(file.path(PROJECT, "scripts", "00_config.R"))) {
  stop("Run from the repository root (or open the .Rproj file). Current folder: ", getwd())
}

OUT       <- file.path(PROJECT, "output")
OUT_PROD  <- file.path(OUT, "production")
OUT_EVENT <- file.path(OUT, "events")
OUT_STUDY <- file.path(OUT, "study")
for (d in c(OUT, OUT_PROD, OUT_EVENT, OUT_STUDY,
            file.path(OUT_STUDY, "figures"), file.path(OUT_STUDY, "tables"),
            file.path(OUT_STUDY, "linkedin"))) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# ---------- Research edition ----------
# Fixed cut-off: observations after AS_OF never enter this edition.
# Move it forward ONLY together with fresh downloads.
AS_OF <- as.Date("2026-12-07")   # December update; previous edition: 2026-11-13

# ---------- Raw input files ----------
# Place the downloaded files in data/raw/ (see data/README.md).
# Each entry lists acceptable file names; the first one found is used.
RAW_DIRS <- c(file.path(PROJECT, "data", "raw"))
RAW_FILES <- list(
  france  = c("Webstat_Export_en_FM.D.FR.EUR.FR2.BB.FRMOYTEC10.HSTA.xlsx"),
  germany = c("bbk.csv"),
  cds     = c("FRGV5YUSAC Overview.csv", "FRGV5YUSAC-Overview.csv"),
  italy   = c("italy_10y.csv")          # OPTIONAL: Date, Price (Investing.com layout)
)

find_raw <- function(key, required = TRUE) {
  hits <- as.vector(outer(RAW_DIRS, RAW_FILES[[key]], file.path))
  hits <- hits[file.exists(hits)]
  if (!length(hits)) {
    if (required) stop("Missing raw file for '", key, "'. Expected one of: ",
                       paste(RAW_FILES[[key]], collapse = " | "))
    return(NA_character_)
  }
  hits[1]
}

# ---------- Events (edit; one row per event) ----------
# effective_date = first trading day on which markets could react.
# Announcements after the close take effect on the next trading day.
# Add an event only after checking its date against a primary source.
EVENTS <- data.frame(
  event = c(
    "Scope: downgrade AA- to A+, outlook stable (Fri, assumed after close)",
    "Moody's rating review (announced after Friday close)",
    "INSEE: Q3 GDP flash -0.1% (08:45, before open)",
    "Fitch: A+ affirmed, outlook to negative (Fri evening)",
    "INSEE: Q3 GDP revised to -0.2% (08:45, before open)",
    "S&P: A+ affirmed, outlook to negative (Fri, after close)"
  ),
  announced      = as.Date(c("2026-09-18", "2026-10-23", "2026-10-30",
                             "2026-10-30", "2026-11-27", "2026-11-27")),
  effective_date = as.Date(c("2026-09-21", "2026-10-26", "2026-10-30",
                             "2026-11-02", "2026-11-27", "2026-11-30")),
  stringsAsFactors = FALSE
)
# Sources: Scope announcement 18 Sep 2026 (scoperatings.com; no release time given);
# Fitch 30 Oct 2026 (Reuters/AFP: Friday evening); INSEE Informations Rapides
# n°263 (30 Oct) and Q3 detailed figures (27 Nov), 08:45 Paris;
# S&P 27 Nov 2026 (Reuters, 4:27pm New York time).

# ---------- Fixed analysis parameters ----------
PARAMS <- list(
  spike_bp = 15,            # one-day reversal threshold (bp)
  stale_threshold = 0.25,   # max share of unchanged CDS days for "active" years
  max_lag_weekly = 4L,
  max_lag_daily = 10L,
  lb_lags = 10L,
  alpha = 0.05,
  vol_window = 250L,        # trading days for rolling volatility
  roll_weeks = 26L,         # rolling beta / correlation window
  episode_2011 = as.Date(c("2011-01-01", "2012-12-31")),
  episode_2026 = as.Date(c("2026-01-01", "2026-12-31"))
)

# Non-trading days that some vendors fill with stale values.
TARGET_HOLIDAYS <- c("01-01", "05-01", "12-25", "12-26")

# ---------- Packages ----------
need <- function(pkgs) {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) install.packages(miss)
  invisible(TRUE)
}

# ---------- Shared helpers ----------

# Isolated one-day reversals: big move, big move back, level returns.
flag_reversals <- function(level, threshold = PARAMS$spike_bp) {
  n <- length(level)
  d <- c(NA, diff(level))
  d_next <- c(d[-1], NA)
  prev <- c(NA, level[-n])
  nxt <- c(level[-1], NA)
  !is.na(d) & !is.na(d_next) &
    abs(d) >= threshold & abs(d_next) >= threshold &
    sign(d) != sign(d_next) &
    abs(nxt - prev) < 0.5 * abs(d)
}

# Trailing rolling standard deviation of daily changes, lagged one day
# so today's move is scaled by volatility known before today.
rolling_sd_lagged <- function(x, window = PARAMS$vol_window) {
  s <- zoo::rollapplyr(x, window, sd, na.rm = TRUE, fill = NA, partial = FALSE)
  c(NA, s[-length(s)])
}

palette_note <- c(teal = "#156f63", grey = "#9aa5a2", ink = "#1f2a28", rust = "#b44b24")

theme_note <- function(base = 12) {
  ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base + 2),
      plot.subtitle = ggplot2::element_text(colour = "grey30"),
      plot.caption = ggplot2::element_text(colour = "grey35", size = base - 3.5),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.title = ggplot2::element_blank()
    )
}

load_validated <- function() {
  f <- file.path(OUT, "validated_data.rds")
  if (!file.exists(f)) stop("Run 01_import.R first: ", f)
  readRDS(f)
}

cat("Config loaded. AS_OF =", format(AS_OF), " PROJECT =", PROJECT, "\n")
