# Data retrieval (needs internet). Not part of the offline analysis run.
# New downloads are saved in a new date-stamped folder under CDK46_RAW_DIR; to analyse them,
# set the matching snapshot name in config.R. Releases may have been revised since the paper.
#
# Extract CDK4/6 inhibitor records from the public CMS Medicare Part D files, 2015-2024.
#
# Files (data.cms.gov):
#   - Medicare Part D Prescribers by Geography and Drug  (national and state totals)
#   - Medicare Part D Prescribers by Provider and Drug   (prescriber-year records;
#     CMS suppresses records with fewer than 11 claims)
#   - Medicare Part D Spending by Drug                    (cross-check of national totals)
#
# Records are selected with the API condition Gnrc_Name CONTAINS "ciclib", which
# returns palbociclib, ribociclib (including the ribociclib/letrozole co-pack) and
# abemaciclib. The generic names actually returned are tabulated in the log, so any
# unexpected match (for example an intravenous agent) is visible before analysis.
#
# The data catalog and every API extract are saved unmodified to
# <CDK46_RAW_DIR>/<download date>/, with a manifest of URLs, row counts and
# MD5 checksums. That folder is treated as read-only after this script runs.
#
# Run from the repository root:
#   Rscript data_retrieval/01_download_cms_partd.R

library(jsonlite)
library(curl)
library(digest)

years <- 2015:2024
api_size <- 5000          # maximum page size accepted by the CMS data API
drug_condition <- c("filter[c][path]" = "Gnrc_Name",
                    "filter[c][operator]" = "CONTAINS",
                    "filter[c][value]" = "ciclib")

download_date <- format(Sys.time(), "%Y-%m-%d_%H%M%S")
source("config.R")
raw_dir <- file.path(raw_root, download_date)
if (dir.exists(raw_dir)) stop("Raw folder already exists; not overwriting: ", raw_dir)


# ---- 1. Data catalog: find the dataset identifier for each file and year ----

# The catalog is held in a temporary file until the releases are resolved, so a failed
# run does not leave a partial folder in data/raw.
catalog_file <- tempfile(fileext = ".json")
curl_download("https://data.cms.gov/data.json", catalog_file)
catalog <- fromJSON(catalog_file, simplifyVector = FALSE)$dataset

# Each yearly release is one catalog entry; its API distribution URL holds the dataset UUID.
find_releases <- function(title_prefix) {
  out <- list()
  for (d in catalog) {
    if (!startsWith(d$title, title_prefix)) next
    year <- as.integer(substr(d$temporal[[1]]$startDate, 1, 4))
    for (dist in d$distribution) {
      if (identical(dist$format, "API") && !is.null(dist$accessURL)) {
        out[[length(out) + 1]] <- data.frame(
          file = title_prefix, year = year, api_url = dist$accessURL,
          alias = identical(dist$description, "latest"),
          modified = if (is.null(dist$modified)) NA else dist$modified)
      }
    }
  }
  do.call(rbind, out)
}

releases <- rbind(
  find_releases("Medicare Part D Prescribers - by Geography and Drug"),
  find_releases("Medicare Part D Prescribers - by Provider and Drug"),
  find_releases("Medicare Part D Spending by Drug")
)
# The newest release of each file lists two API distributions: the year-specific dataset
# and a "latest" alias that will move to the next year when CMS releases it. Use the
# year-specific one so the extract stays tied to a fixed release, and stop if any
# other file-year still has more than one dataset.
releases <- releases[!duplicated(releases[, c("file", "year", "api_url")]), ]
has_fixed <- ave(!releases$alias, releases$file, releases$year, FUN = any)
releases <- releases[!(releases$alias & has_fixed), ]
dup <- duplicated(releases[, c("file", "year")]) | duplicated(releases[, c("file", "year")], fromLast = TRUE)
if (any(dup)) {
  print(releases[dup, ])
  stop("More than one API dataset for the same file and year; resolve before extracting.")
}

# Spending by Drug is one dataset covering several years in wide format, so keep its latest release only.
spending <- releases[releases$file == "Medicare Part D Spending by Drug", ]
spending <- spending[which.max(spending$year), ]
prescriber_files <- releases[releases$file != "Medicare Part D Spending by Drug" & releases$year %in% years, ]
targets <- rbind(prescriber_files, spending)
print(targets[, c("file", "year", "api_url", "modified")], row.names = FALSE)


missing_years <- setdiff(years, prescriber_files$year[prescriber_files$file == "Medicare Part D Prescribers - by Provider and Drug"])
if (length(missing_years) > 0) stop("Provider and Drug file missing for: ", paste(missing_years, collapse = ", "))

dir.create(raw_dir, recursive = TRUE)
file.copy(catalog_file, file.path(raw_dir, "cms_data_catalog.json"))


# ---- 2. Pull the CDK4/6 records, page by page ----

fetch_all <- function(api_url, condition) {
  pages <- list()
  offset <- 0
  repeat {
    query <- c(condition, size = api_size, offset = offset)
    url <- paste0(api_url, "?", paste(curl_escape(names(query)), curl_escape(query), sep = "=", collapse = "&"))
    page <- fromJSON(rawToChar(curl_fetch_memory(url)$content))
    if (length(page) == 0) break
    pages[[length(pages) + 1]] <- page
    if (nrow(page) < api_size) break
    offset <- offset + api_size
  }
  if (length(pages) == 0) return(NULL)
  do.call(rbind, pages)
}

# Spending by Drug uses Gnrc_Name too; the CONTAINS condition applies to both file types.
manifest <- list()
for (i in seq_len(nrow(targets))) {
  t <- targets[i, ]
  short <- c("Medicare Part D Prescribers - by Geography and Drug" = "geography",
             "Medicare Part D Prescribers - by Provider and Drug" = "provider",
             "Medicare Part D Spending by Drug" = "spending")[[t$file]]
  records <- fetch_all(t$api_url, drug_condition)
  if (is.null(records)) stop("No CDK4/6 records returned for ", t$file, " ", t$year)

  out_file <- file.path(raw_dir, sprintf("%s_%d.csv", short, t$year))
  write.csv(records, out_file, row.names = FALSE, na = "")
  manifest[[i]] <- data.frame(
    file = t$file, year = t$year, cms_modified = t$modified, api_url = t$api_url,
    condition = "Gnrc_Name CONTAINS ciclib", rows = nrow(records),
    generic_names = paste(sort(unique(records$Gnrc_Name)), collapse = "; "),
    saved_as = basename(out_file), md5 = digest(file = out_file, algo = "md5"))
  cat(sprintf("%-10s %d  rows = %6d  [%s]\n", short, t$year, nrow(records), manifest[[i]]$generic_names))
}

manifest <- do.call(rbind, manifest)
write.csv(manifest, file.path(raw_dir, "extract_manifest.csv"), row.names = FALSE)

# Make the raw extracts read-only on disk.
Sys.chmod(list.files(raw_dir, full.names = TRUE), mode = "0444")
cat("\nSaved", nrow(manifest), "extracts to", raw_dir, "\n")
