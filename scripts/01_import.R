# ============================================================
# 01_import.R
# Original files -> validated datasets.
# Changes vs previous version:
#   - settings come from 00_config.R (one AS_OF for all scripts)
#   - CDS file name accepted with or without the hyphen
#   - vendor-filled holiday rows (1 Jan, 1 May, 25-26 Dec) removed
#     from the CDS series
#   - one-day reversals flagged in the bond dataset (kept, not deleted)
#   - optional Italy 10y import for a euro-area comparison
#   - quick data-quality printout (CDS staleness, gaps)
# ============================================================

source(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts", "00_config.R"))
need(c("readxl", "zoo"))

files <- c(france = find_raw("france"), germany = find_raw("germany"), cds = find_raw("cds"))
italy_file <- find_raw("italy", required = FALSE)

require_columns <- function(x, wanted, label) {
  missing <- setdiff(wanted, names(x))
  if (length(missing)) {
    stop(label, ": missing columns: ", paste(missing, collapse = ", "),
         "\nAvailable columns: ", paste(names(x), collapse = ", "))
  }
}

numeric_values <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", ".", ":", "-", "NA", "N/A")] <- NA_character_
  suppressWarnings(as.numeric(gsub(",", "", x, fixed = TRUE)))
}

validate_series <- function(x, value_column, label) {
  x <- x[!is.na(x$date) & is.finite(x[[value_column]]), , drop = FALSE]
  x <- x[x$date <= AS_OF, , drop = FALSE]
  x <- x[!format(x$date, "%u") %in% c("6", "7"), , drop = FALSE]  # no weekends
  x <- x[order(x$date), , drop = FALSE]
  if (nrow(x) < 100L) stop(label, ": fewer than 100 usable observations.")
  if (anyDuplicated(x$date)) stop(label, ": duplicate dates. Inspect the original file.")
  if (median(as.numeric(diff(x$date))) > 3) stop(label, ": this does not appear to be daily data.")
  rownames(x) <- NULL
  x
}

read_investing_csv <- function(path, value_name, label) {
  raw <- read.csv(path, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  require_columns(raw, c("Date", "Price"), label)
  x <- data.frame(date = as.Date(raw$Date, format = "%m/%d/%Y"))
  x[[value_name]] <- numeric_values(raw$Price)
  if (mean(is.na(x$date)) > 0.5) stop(label, ": dates are not month/day/year. Check the export.")
  x
}

# ---------- France: Excel ----------
fr_raw <- readxl::read_excel(files[["france"]], sheet = 1, col_types = "text")
require_columns(fr_raw, c("time_period", "obs_value"), "French file")
fr <- validate_series(
  data.frame(date = as.Date(fr_raw$time_period, format = "%Y-%m-%d"),
             fr10 = numeric_values(fr_raw$obs_value)),
  "fr10", "France")

# ---------- Germany: CSV ----------
de_raw <- read.csv(files[["germany"]], fileEncoding = "UTF-8-BOM", check.names = FALSE)
require_columns(de_raw, c("TIME_PERIOD", "OBS_VALUE"), "German file")
de <- validate_series(
  data.frame(date = as.Date(de_raw$TIME_PERIOD, format = "%Y-%m-%d"),
             de10 = numeric_values(de_raw$OBS_VALUE)),
  "de10", "Germany")

# ---------- CDS: Investing.com CSV ----------
cds <- read_investing_csv(files[["cds"]], "cds5y", "CDS file")
cds <- validate_series(cds, "cds5y", "French CDS")
holiday_rows <- format(cds$date, "%m-%d") %in% TARGET_HOLIDAYS
cat("CDS vendor-filled holiday rows removed:", sum(holiday_rows), "\n")
cds <- cds[!holiday_rows, ]

# ---------- Italy: optional ----------
it <- NULL
if (!is.na(italy_file)) {
  it <- validate_series(read_investing_csv(italy_file, "it10", "Italy file"), "it10", "Italy")
  cat("Italy 10y imported:", format(min(it$date)), "to", format(max(it$date)), "\n")
}

# ---------- Plausibility checks (no automatic rescaling) ----------
if (any(fr$fr10 < -5 | fr$fr10 > 25)) stop("French yield values look implausible. Check units.")
if (any(de$de10 < -5 | de$de10 > 25)) stop("German yield values look implausible. Check units.")
if (any(cds$cds5y < 0 | cds$cds5y > 10000)) stop("CDS values look implausible. Check units.")
if (!is.null(it) && any(it$it10 < -5 | it$it10 > 25)) stop("Italian yield values look implausible.")

# ---------- Bond-only dataset ----------
bonds <- merge(fr, de, by = "date")
bonds <- bonds[order(bonds$date), ]
bonds$sp_bp   <- 100 * (bonds$fr10 - bonds$de10)
bonds$d_fr_bp <- c(NA_real_, 100 * diff(bonds$fr10))
bonds$d_de_bp <- c(NA_real_, 100 * diff(bonds$de10))
bonds$dsp_bp  <- c(NA_real_, diff(bonds$sp_bp))
bonds$gap_days <- c(NA_integer_, as.integer(diff(bonds$date)))
bonds$reversal_flag <- flag_reversals(bonds$sp_bp)

if (!is.null(it)) {
  bonds <- merge(bonds, it, by = "date", all.x = TRUE)
  bonds <- bonds[order(bonds$date), ]
  bonds$it_sp_bp <- 100 * (bonds$it10 - bonds$de10)
}

# ---------- CDS-matched dataset (merge levels FIRST) ----------
matched <- merge(bonds[, c("date", "fr10", "de10", "sp_bp", "reversal_flag")], cds, by = "date")
matched <- matched[order(matched$date), ]
matched$dsp_bp   <- c(NA_real_, diff(matched$sp_bp))
matched$dcds_bp  <- c(NA_real_, diff(matched$cds5y))
matched$gap_days <- c(NA_integer_, as.integer(diff(matched$date)))

if (nrow(bonds) < 100L || nrow(matched) < 100L) stop("Insufficient overlap after merging.")

# ---------- Audit ----------
coverage_row <- function(x, label) {
  data.frame(series = label, observations = nrow(x),
             first_date = format(min(x$date)), last_date = format(max(x$date)))
}
coverage <- rbind(
  coverage_row(fr, "French yield"), coverage_row(de, "German yield"),
  coverage_row(cds, "French CDS"), coverage_row(bonds, "Bond-only overlap"),
  coverage_row(matched, "Bond-CDS overlap")
)
if (!is.null(it)) coverage <- rbind(coverage, coverage_row(it, "Italian yield"))
print(coverage, row.names = FALSE)

cat("\nFlagged one-day spread reversals:", sum(bonds$reversal_flag), "\n")
print(bonds[bonds$reversal_flag, c("date", "fr10", "de10", "sp_bp")], row.names = FALSE)

cds_d <- diff(cds$cds5y)
cat("\nShare of unchanged CDS quotes, last 250 days:",
    round(mean(tail(cds_d, 250) == 0), 3), "\n")

days_since_last <- as.integer(AS_OF - max(bonds$date))
if (days_since_last > 4) {
  warning("Latest bond observation is ", days_since_last,
          " days before AS_OF. Download fresh files before publishing.")
}

# ---------- Save ----------
write.csv(bonds, file.path(OUT, "daily_yields.csv"), row.names = FALSE)
write.csv(matched, file.path(OUT, "daily_yields_with_cds.csv"), row.names = FALSE)
write.csv(coverage, file.path(OUT, "coverage.csv"), row.names = FALSE)
saveRDS(list(as_of = AS_OF, france = fr, germany = de, cds = cds, italy = it,
             bonds = bonds, matched = matched),
        file.path(OUT, "validated_data.rds"))
inputs <- c(files, italy = if (!is.na(italy_file)) italy_file)
write.csv(data.frame(file = basename(inputs), md5 = unname(tools::md5sum(inputs))),
          file.path(OUT, "input_file_hashes.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(OUT, "sessionInfo.txt"))

cat("\nSTEP 1 COMPLETE. Outputs:", OUT, "\n")
