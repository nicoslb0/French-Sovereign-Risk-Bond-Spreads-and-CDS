# ============================================================
# run_all.R
# Runs the whole France sovereign-risk pipeline in order and
# stops at the first error. Usage, in a fresh R session:
#   setwd("<path to this repository>")   # or open the .Rproj file
#   source("scripts/run_all.R")
#
# Set RUN_DOWNLOADS <- FALSE to skip the Eurostat download (04),
# e.g. when offline; the study then uses the last production files.
# ============================================================

SCRIPTS <- normalizePath(file.path(if (basename(getwd()) == "scripts") ".." else ".", "scripts"))
RUN_DOWNLOADS <- TRUE

steps <- c("01_import.R", "02_market_analysis.R", "03_event_study.R",
           if (RUN_DOWNLOADS) "04_production_update.R",
           "05_sovereign_risk_study.R", "07_macro_update.R")

log_file <- file.path(dirname(SCRIPTS), "output", "run_log.txt")
log_line <- function(...) {
  msg <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  ", ...)
  cat(msg, "\n"); cat(msg, "\n", file = log_file, append = TRUE)
}

log_line("=== Pipeline start ===")
for (s in steps) {
  t0 <- Sys.time()
  log_line("Running ", s)
  tryCatch(
    source(file.path(SCRIPTS, s), local = new.env()),
    error = function(e) {
      log_line("FAILED in ", s, ": ", conditionMessage(e))
      stop("Pipeline stopped in ", s, ": ", conditionMessage(e), call. = FALSE)
    }
  )
  log_line("Done ", s, " (", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s)")
}

if (!requireNamespace("rmarkdown", quietly = TRUE)) install.packages("rmarkdown")
if (!rmarkdown::pandoc_available()) {
  log_line("Pandoc not found: open 06_research_note.Rmd in RStudio and press Knit.")
} else {
  source(file.path(SCRIPTS, "00_config.R"), local = (cfg <- new.env()))
  rmarkdown::render(file.path(SCRIPTS, "06_research_note.Rmd"),
                    knit_root_dir = cfg$PROJECT,
                    output_file = paste0("research_note_", format(cfg$AS_OF), ".html"),
                    output_dir = cfg$OUT_STUDY, quiet = TRUE)
  log_line("Note rendered to ", cfg$OUT_STUDY)
}
log_line("=== Pipeline complete ===")
