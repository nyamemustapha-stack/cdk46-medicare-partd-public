# Runs the full analysis from the saved snapshots (no internet needed). From the repository root:
#   Rscript run_all.R
# Console output of each step is saved to <output>/logs/<step>.log.

source("R/00_setup.R")
steps <- c("01_clean.R", "02_national.R", "03_state_prescriber.R", "04_suppression.R",
           "05_tables_figures.R", "06_results_for_text.R", "07_supplement.R", "08_checks.R")
for (s in steps) {
  message("Running ", s)
  log_file <- file.path(log_dir, sub("[.]R$", ".log", s))
  con <- file(log_file, open = "wt"); sink(con, split = TRUE)
  ok <- tryCatch({ source(file.path("R", s), local = new.env()); TRUE },
                 error = function(e) { message("Error in ", s, ": ", conditionMessage(e)); FALSE })
  sink(); close(con)
  if (!ok) stop("Stopped at ", s, ". See ", log_file)
}
writeLines(capture.output(sessionInfo()), file.path(log_dir, "session_info.txt"))
message("Done. Results are in ", normalizePath(out_root))
