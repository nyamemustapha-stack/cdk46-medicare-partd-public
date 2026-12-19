# Build the analysis datasets for the CDK4/6 inhibitor Part D study from the raw CMS extracts.
#
# Inputs (read-only): the pinned CMS drug and enrollment snapshots (config.R)
# Outputs (<output>/derived/):
#   national_agent_year.csv  national totals by agent and year (Geography and Drug file)
#   state_agent_year.csv     state totals by agent and year, 50 states + DC, with Part D enrollment
#   provider_agent_year.csv  prescriber-year records by agent (Provider and Drug file; >= 11 claims)
#   cleaning_log.txt         every exclusion and check, with counts
#
# Units. Claims, standardized 30-day fills and gross drug cost are additive, so the two
# ribociclib products (tablets and the ribociclib/letrozole co-pack) can be summed. Prescriber
# and beneficiary counts are not: one person can appear under both products, so the summed
# ribociclib counts are upper bounds and are flagged.
#
# State numerators are the Geography and Drug rows, which CMS assigns by prescriber location.
# The denominator is Part D enrollment by beneficiary residence, so a state rate is fills
# written by that state's prescribers per 1,000 resident enrollees, not a patient-level rate.
#
# Decisions (from protocol_v1_2026-11-23.md):
#   - Agents: palbociclib; ribociclib = "Ribociclib Succinate" plus the ribociclib/letrozole
#     co-pack; abemaciclib. Trilaciclib (intravenous myeloprotection, a different indication)
#     appears in the 2023-2024 files with 11-12 claims and is excluded.
#   - Combining the two ribociclib products is valid for claims, fills, days' supply and cost,
#     which are additive. Beneficiary counts are not additive across products (a person can
#     appear under both), so the combined ribociclib beneficiary count is an upper bound and
#     is flagged.
#   - State analyses use the 50 states and DC. Territories, "Foreign Country" and "Unknown"
#     are kept in the national totals (CMS includes them there) but not in state rates.
#

if (!exists("derived_dir")) source("R/00_setup.R")
check_inputs()
out_dir <- derived_dir

log_lines <- c(paste("CDK extract:", cdk_snapshot), paste("Enrollment extract:", enrollment_snapshot), "")
note <- function(...) {
  line <- paste0(...)
  log_lines <<- c(log_lines, line)
  cat(line, "\n")
}

agent_of <- function(generic) {
  ifelse(generic == "Palbociclib", "Palbociclib",
  ifelse(generic %in% c("Ribociclib Succinate", "Ribociclib Succinate/Letrozole"), "Ribociclib",
  ifelse(generic == "Abemaciclib", "Abemaciclib", NA)))
}
num <- function(x) as.numeric(ifelse(x == "", NA, x))


# ---- 1. Geography and Drug file: national and state rows ----

geo <- do.call(rbind, lapply(years, function(y) {
  g <- read.csv(file.path(cdk_dir, sprintf("geography_%d.csv", y)), colClasses = "character")
  g$year <- y
  g
}))
note("Geography rows read: ", nrow(geo))
note("Generic names present: ", paste(sort(unique(geo$Gnrc_Name)), collapse = "; "))

geo$agent <- agent_of(geo$Gnrc_Name)
dropped <- geo[is.na(geo$agent), ]
note("Excluded geography rows (not a study agent): ", nrow(dropped), " [",
     paste(unique(dropped$Gnrc_Name), collapse = "; "), "; claims = ",
     sum(num(dropped$Tot_Clms), na.rm = TRUE), "]")
geo <- geo[!is.na(geo$agent), ]

for (v in c("Tot_Prscrbrs", "Tot_Clms", "Tot_30day_Fills", "Tot_Drug_Cst", "Tot_Benes",
            "GE65_Tot_Clms", "GE65_Tot_30day_Fills", "GE65_Tot_Drug_Cst",
            "LIS_Bene_Cst_Shr", "NonLIS_Bene_Cst_Shr")) geo[[v]] <- num(geo[[v]])

note("Blank (suppressed) beneficiary counts: national ", sum(is.na(geo$Tot_Benes[geo$Prscrbr_Geo_Lvl == "National"])),
     ", state ", sum(is.na(geo$Tot_Benes[geo$Prscrbr_Geo_Lvl == "State"])))

# Collapse the two ribociclib products to one agent. Prescriber and beneficiary counts are
# summed as well but flagged, since a prescriber or patient can appear under both products.
sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
collapse_agent <- function(d, by) {
  vals <- c("Tot_Prscrbrs", "Tot_Clms", "Tot_30day_Fills", "Tot_Drug_Cst", "Tot_Benes",
            "GE65_Tot_Clms", "GE65_Tot_30day_Fills", "GE65_Tot_Drug_Cst",
            "LIS_Bene_Cst_Shr", "NonLIS_Bene_Cst_Shr")
  out <- aggregate(d[vals], by = d[by], FUN = sum_na)   # data.frame method keeps NA rows
  n_products <- aggregate(list(n_products = d$Gnrc_Name), by = d[by], FUN = function(x) length(unique(x)))
  merge(out, n_products, by = by)
}

national <- collapse_agent(geo[geo$Prscrbr_Geo_Lvl == "National", ], c("year", "agent"))
national$counts_summed_over_products <- national$n_products > 1
national <- national[order(national$year, national$agent), ]

state_geo <- geo[geo$Prscrbr_Geo_Lvl == "State", ]
note("State-level descriptions outside 50 states + DC (kept nationally, dropped from state rates): ",
     paste(setdiff(unique(state_geo$Prscrbr_Geo_Desc), c(state.name, "District of Columbia")), collapse = "; "))
state_geo <- state_geo[state_geo$Prscrbr_Geo_Desc %in% c(state.name, "District of Columbia"), ]
state <- collapse_agent(state_geo, c("year", "Prscrbr_Geo_Desc", "agent"))
names(state)[names(state) == "Prscrbr_Geo_Desc"] <- "state"

# Check: do state rows add up to the national row? If they do not, the state file is
# itself suppressed or excludes some geographies, and the gap is reported.
geo_all_states <- collapse_agent(geo[geo$Prscrbr_Geo_Lvl == "State", ], c("year", "agent"))
chk <- merge(national[, c("year", "agent", "Tot_Clms", "Tot_30day_Fills")],
             geo_all_states[, c("year", "agent", "Tot_Clms", "Tot_30day_Fills")],
             by = c("year", "agent"), suffixes = c("_national", "_sum_states"))
chk$claims_gap <- chk$Tot_Clms_national - chk$Tot_Clms_sum_states
note("National minus sum of all state-level rows (claims), by year and agent:")
for (i in seq_len(nrow(chk))) note("  ", chk$year[i], " ", chk$agent[i], ": ", chk$claims_gap[i])


# ---- 2. Enrollment denominators ----

enr <- read.csv(file.path(enr_dir, "medicare_monthly_enrollment_state_annual.csv"), colClasses = "character")
# CMS marks suppressed counts with "*" (only the "Unknown" state row in these years).
enr[enr == "*"] <- ""
enr <- data.frame(year = as.integer(enr$YEAR), state = enr$BENE_STATE_DESC,
                  partd_enrollees = num(enr$PRSCRPTN_DRUG_TOT_BENES),
                  female_medicare_benes = num(enr$FEMALE_TOT_BENES))
enr <- enr[enr$state %in% c(state.name, "District of Columbia"), ]
stopifnot(!any(duplicated(enr[, c("year", "state")])),
          all(table(enr$year) == 51),
          all(!is.na(enr$partd_enrollees)))

# Complete state x year x agent grid (73 state-agent-years after launch have no row). The national-minus-states check above shows that
# state rows are themselves withheld when small (national exceeds the state sum by a few
# claims), so a state with no row for an agent-year had between 0 and 10 claims. These
# cells are set to 0, which understates those state rates by at most 10 claims; the
# number of such cells is logged and reported.
grid <- expand.grid(year = years, state = c(state.name, "District of Columbia"),
                    agent = c("Palbociclib", "Ribociclib", "Abemaciclib"), stringsAsFactors = FALSE)
launch <- c(Palbociclib = 2015, Ribociclib = 2017, Abemaciclib = 2017)
grid <- grid[grid$year >= launch[grid$agent], ]
state <- merge(grid, state, by = c("year", "state", "agent"), all.x = TRUE)
note("State-agent-years after launch with no geography row: ", sum(is.na(state$Tot_Clms)),
     " of ", nrow(state), " (0-10 claims, withheld; set to 0, beneficiaries left missing)")
state$withheld <- is.na(state$Tot_Clms)   # kept so 03_state_prescriber.R can treat these cells as missing in a sensitivity analysis
for (v in c("Tot_Clms", "Tot_30day_Fills", "Tot_Drug_Cst", "Tot_Prscrbrs")) state[[v]][is.na(state[[v]])] <- 0
state <- merge(state, enr, by = c("year", "state"), all.x = TRUE)
stopifnot(all(!is.na(state$partd_enrollees)))
state <- state[order(state$year, state$state, state$agent), ]


# ---- 3. Provider and Drug file ----

prov <- do.call(rbind, lapply(years, function(y) {
  p <- read.csv(file.path(cdk_dir, sprintf("provider_%d.csv", y)), colClasses = "character")
  p$year <- y
  p
}))
note("Provider rows read: ", nrow(prov))
prov$agent <- agent_of(prov$Gnrc_Name)
note("Excluded provider rows (not a study agent): ", sum(is.na(prov$agent)))
prov <- prov[!is.na(prov$agent), ]
for (v in c("Tot_Clms", "Tot_30day_Fills", "Tot_Day_Suply", "Tot_Drug_Cst", "Tot_Benes")) prov[[v]] <- num(prov[[v]])
note("Minimum claims in a provider record (CMS threshold is 11): ", min(prov$Tot_Clms))
stopifnot(min(prov$Tot_Clms) >= 11)

# Specialty groups for oncology prescribing. CMS assigns Prscrbr_Type from the
# predominant Part B specialty, otherwise from the NPPES taxonomy.
onc <- c("Hematology-Oncology", "Hematology/Oncology", "Medical Oncology", "Hematology")
prov$specialty_group <- ifelse(prov$Prscrbr_Type %in% onc, "Hematology/oncology physician",
                        ifelse(prov$Prscrbr_Type == "Nurse Practitioner", "Nurse practitioner",
                        ifelse(prov$Prscrbr_Type == "Physician Assistant", "Physician assistant",
                        ifelse(prov$Prscrbr_Type == "Internal Medicine", "Internal medicine", "Other"))))
note("Specialty group counts (prescriber-agent-years):")
tab <- table(prov$specialty_group)
for (k in names(tab)) note("  ", k, ": ", tab[[k]])

# A prescriber with both ribociclib products in a year has two records; combine them so the
# prescriber-agent-year is the unit. Record-level suppression applies to each product
# separately, so a combined record can include a product record of exactly 11+ claims only.
prov_agent <- aggregate(prov[c("Tot_Clms", "Tot_30day_Fills", "Tot_Day_Suply", "Tot_Drug_Cst")],
                        by = prov[c("year", "Prscrbr_NPI", "agent", "Prscrbr_State_Abrvtn",
                                    "Prscrbr_Type", "specialty_group")],
                        FUN = sum)
note("Prescriber-agent-year records after combining ribociclib products: ", nrow(prov_agent),
     " (from ", nrow(prov), ")")
note("Unique prescribers (NPI) across all years: ", length(unique(prov_agent$Prscrbr_NPI)))


# ---- 4. Save ----

write.csv(national, file.path(out_dir, "national_agent_year.csv"), row.names = FALSE)
write.csv(state, file.path(out_dir, "state_agent_year.csv"), row.names = FALSE)
write.csv(prov_agent, file.path(out_dir, "provider_agent_year.csv"), row.names = FALSE)
writeLines(log_lines, file.path(out_dir, "cleaning_log.txt"))
cat("\nSaved analysis datasets to", out_dir, "\n")
