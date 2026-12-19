# Paths, pinned inputs and an integrity check shared by every analysis step.
#
# The analysis reads three saved snapshots and never downloads anything. Before any step
# runs, each input file is checked against the MD5 checksum recorded when it was
# downloaded, so a modified or partially copied extract stops the run.

source("config.R")
suppressPackageStartupMessages(library(digest))

cdk_dir <- file.path(raw_root, cdk_snapshot)
enr_dir <- file.path(raw_root, enrollment_snapshot)
cpi_dir <- file.path(raw_root, cpi_snapshot)
for (d in c(cdk_dir, enr_dir, cpi_dir)) if (!dir.exists(d)) stop("Input snapshot not found: ", d, " (see README)")

derived_dir <- file.path(out_root, "derived")      # analysis datasets built by 01_clean.R
res_dir     <- file.path(out_root, "results")      # result tables as CSV
supp_dir    <- file.path(res_dir, "supplement")
fig_dir     <- file.path(out_root, "figures")
tab_dir     <- file.path(out_root, "tables")
log_dir     <- file.path(out_root, "logs")
for (d in c(derived_dir, res_dir, supp_dir, fig_dir, tab_dir, log_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

years <- 2015:2024

check_inputs <- function() {
  man <- read.csv(file.path(cdk_dir, "extract_manifest.csv"))
  ok <- mapply(function(f, m) digest(file = file.path(cdk_dir, f), algo = "md5") == m, man$saved_as, man$md5)
  if (!all(ok)) stop("Checksum mismatch in CMS extract: ", paste(man$saved_as[!ok], collapse = ", "))
  for (p in list(c(enr_dir, "medicare_monthly_enrollment_state_annual.csv"), c(cpi_dir, "bls_cpi_annual.csv"))) {
    txt <- readLines(file.path(p[1], "extract_manifest.txt"))
    md5 <- sub("^md5: *", "", grep("^md5:", txt, value = TRUE))
    if (digest(file = file.path(p[1], p[2]), algo = "md5") != md5) stop("Checksum mismatch: ", p[2])
  }
  cat("Input checksums verified:", nrow(man), "CMS drug files, enrollment and CPI files\n")
}
