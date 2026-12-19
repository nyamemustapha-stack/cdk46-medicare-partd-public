# Data retrieval (needs internet). Not part of the offline analysis run.
# New downloads are saved in a new date-stamped folder under CDK46_RAW_DIR; to analyse them,
# set the matching snapshot name in config.R. Releases may have been revised since the paper.
#
# Extract annual Medicare Part D enrollment by state, 2015-2024, as the denominator for
# state CDK4/6 inhibitor fill rates.
#
# Source: CMS Medicare Monthly Enrollment (data.cms.gov), rows with BENE_GEO_LVL = "State"
# and MONTH = "Year" (CMS's annual average). The denominator is PRSCRPTN_DRUG_TOT_BENES,
# beneficiaries enrolled in a Part D plan (stand-alone PDP or MA-PD). This is enrollment,
# not utilizers (beneficiaries with at least one Part D claim); Hammersmith et al. used
# utilizers. Enrollment is the population at risk of receiving a fill, which suits a
# population rate. Female Medicare beneficiaries (all coverage types) are kept as well
# for a sensitivity denominator, because CDK4/6 inhibitor users are almost all women.
#
# The dataset is resolved from the CMS catalog saved by 01_download_cms_partd.R; the year-specific
# distribution is used rather than the "latest" alias.
#
# Run from the repository root after 01_download_cms_partd.R:
#   Rscript data_retrieval/02_download_enrollment.R

library(jsonlite)
library(curl)
library(digest)

years <- 2015:2024
source("config.R")
# Catalog from the most recent CMS drug download in raw_root
cdk_dirs <- list.dirs(raw_root, recursive = FALSE)
cdk_extract <- tail(sort(cdk_dirs[grepl("^[0-9]{4}-", basename(cdk_dirs))]), 1)
catalog <- fromJSON(file.path(cdk_extract, "cms_data_catalog.json"), simplifyVector = FALSE)$dataset

api_url <- NULL
for (d in catalog) {
  if (!startsWith(d$title, "Medicare Monthly Enrollment")) next
  for (dist in d$distribution) {
    if (identical(dist$format, "API") && !identical(dist$description, "latest")) api_url <- dist$accessURL
  }
}
if (is.null(api_url)) stop("Medicare Monthly Enrollment API not found in the catalog.")

query <- c("filter[BENE_GEO_LVL]" = "State", "filter[MONTH]" = "Year", size = "5000")
url <- paste0(api_url, "?", paste(curl_escape(names(query)), curl_escape(query), sep = "=", collapse = "&"))
enrollment <- fromJSON(rawToChar(curl_fetch_memory(url)$content))
if (nrow(enrollment) >= 5000) stop("Page limit reached; add paging before using these data.")

enrollment <- enrollment[as.integer(enrollment$YEAR) %in% years,
                         c("YEAR", "BENE_STATE_ABRVTN", "BENE_STATE_DESC", "TOT_BENES",
                           "FEMALE_TOT_BENES", "PRSCRPTN_DRUG_TOT_BENES",
                           "PRSCRPTN_DRUG_PDP_BENES", "PRSCRPTN_DRUG_MAPD_BENES")]

# One row per state-year is expected; stop if CMS returns duplicates.
key <- paste(enrollment$YEAR, enrollment$BENE_STATE_ABRVTN)
if (any(duplicated(key))) stop("Duplicate state-year rows in the enrollment extract.")
print(table(enrollment$YEAR))

out_dir <- file.path(raw_root, paste0("enrollment_", format(Sys.time(), "%Y-%m-%d_%H%M%S")))
dir.create(out_dir, recursive = TRUE)
out_file <- file.path(out_dir, "medicare_monthly_enrollment_state_annual.csv")
write.csv(enrollment, out_file, row.names = FALSE)
writeLines(c(paste("source:", api_url), paste("query:", url),
             paste("rows:", nrow(enrollment)), paste("md5:", digest(file = out_file, algo = "md5")),
             paste("downloaded:", format(Sys.time()))),
           file.path(out_dir, "extract_manifest.txt"))
Sys.chmod(list.files(out_dir, full.names = TRUE), mode = "0444")
cat("Saved", nrow(enrollment), "state-year rows to", out_dir, "\n")
