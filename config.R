# Local settings. Edit here or set the environment variables before running.
#
# CDK46_RAW_DIR     folder that holds the three saved snapshots named below (see README)
# CDK46_OUTPUT_DIR  where derived datasets, results, tables, figures and logs are written;
#                   use a new folder for a clean rerun
#
# The snapshot names fix the exact releases analysed in the paper. Data retrieved later
# will have a different date and may differ if CMS or BLS revises a release.

raw_root   <- Sys.getenv("CDK46_RAW_DIR", "data/raw")
out_root   <- Sys.getenv("CDK46_OUTPUT_DIR", "output")

cdk_snapshot        <- "2026-11-24_041951"              # CMS Part D drug files (01_download_cms_partd.R)
enrollment_snapshot <- "enrollment_2026-11-24_051248"   # CMS Medicare Monthly Enrollment (02_download_enrollment.R)
cpi_snapshot        <- "cpi_2026-11-24_051505"          # BLS CPI-U annual averages (03_download_cpi.R)
