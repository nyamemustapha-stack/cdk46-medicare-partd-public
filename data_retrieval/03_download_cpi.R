# Data retrieval (needs internet). Not part of the offline analysis run.
# New downloads are saved in a new date-stamped folder under CDK46_RAW_DIR; to analyse them,
# set the matching snapshot name in config.R. Releases may have been revised since the paper.
#
# Download annual Consumer Price Index series from the BLS public API (v1, no key) to put
# spending in constant 2024 dollars.
#
#   CUUR0000SA0   CPI-U, all items, US city average (primary deflator)
#   CUUR0000SAM   CPI-U, medical care (sensitivity deflator)
#
# Why all-items CPI-U is primary: the question is how much Medicare and its beneficiaries
# spend on these drugs relative to general purchasing power. Deflating with a drug or
# medical price index would remove part of the very price growth the study measures.
# The medical care index is reported as a sensitivity analysis, as in Hammersmith et al.
#
# Run from the repository root:
#   Rscript data_retrieval/03_download_cpi.R

library(jsonlite)
library(curl)
library(digest)

series <- c("CUUR0000SA0", "CUUR0000SAM")
out <- list()
# The v1 API honors the year range only in a POST request, and it returns monthly values
# without the annual average (period M13). The annual average is therefore computed as the
# mean of the 12 monthly values, which is how BLS defines it; each year must have all 12.
for (s in series) {
  h <- new_handle()
  handle_setheaders(h, "Content-Type" = "application/json", "User-Agent" = "curl/8.0")
  handle_setopt(h, postfields = toJSON(list(seriesid = I(s), startyear = "2015", endyear = "2024"), auto_unbox = TRUE))
  res <- fromJSON(rawToChar(curl_fetch_memory("https://api.bls.gov/publicAPI/v1/timeseries/data/", handle = h)$content))
  if (res$status != "REQUEST_SUCCEEDED") stop("BLS request failed for ", s, ": ", paste(res$message, collapse = " "))
  d <- res$Results$series$data[[1]]
  d <- d[d$period %in% sprintf("M%02d", 1:12), ]
  months <- table(d$year)
  if (any(months != 12)) stop("Incomplete months for ", s, ": ", paste(names(months)[months != 12], collapse = ", "))
  avg <- aggregate(list(value = as.numeric(d$value)), by = list(year = as.integer(d$year)), FUN = mean)
  out[[s]] <- data.frame(series = s, year = avg$year, value = avg$value)
}
cpi <- do.call(rbind, out)
cpi <- cpi[order(cpi$series, cpi$year), ]
stopifnot(all(table(cpi$series) == 10))
print(cpi)

source("config.R")
out_dir <- file.path(raw_root, paste0("cpi_", format(Sys.time(), "%Y-%m-%d_%H%M%S")))
dir.create(out_dir, recursive = TRUE)
f <- file.path(out_dir, "bls_cpi_annual.csv")
write.csv(cpi, f, row.names = FALSE)
writeLines(c("source: BLS public API v1 (POST), series CUUR0000SA0 and CUUR0000SAM; annual average = mean of M01-M12",
             paste("md5:", digest(file = f, algo = "md5")), paste("downloaded:", format(Sys.time()))),
           file.path(out_dir, "extract_manifest.txt"))
Sys.chmod(list.files(out_dir, full.names = TRUE), mode = "0444")
