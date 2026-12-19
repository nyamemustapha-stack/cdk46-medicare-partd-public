# Structural checks on the derived data and results. Each check stops the run if it fails.

if (!exists("derived_dir")) source("R/00_setup.R")
nat <- read.csv(file.path(derived_dir, "national_agent_year.csv"))
st  <- read.csv(file.path(derived_dir, "state_agent_year.csv"))
pv  <- read.csv(file.path(derived_dir, "provider_agent_year.csv"))
tab <- read.csv(file.path(res_dir, "national_agent_year_table.csv"))
sb  <- read.csv(file.path(res_dir, "share_bias_prescriber_file.csv"))
su  <- read.csv(file.path(res_dir, "suppression_by_agent.csv"))
dec <- read.csv(file.path(res_dir, "decomposition_lmdi.csv"))
check <- function(label, ok) { cat(sprintf("%-75s %s\n", label, if (ok) "pass" else "FAIL")); if (!ok) stop(label) }

check("National: one row per agent-year, 2015-2024, agents only after launch",
      !any(duplicated(nat[, c("year", "agent")])) && nrow(nat) == 10 + 8 + 8)
check("State: one row per state-agent-year, 51 jurisdictions",
      !any(duplicated(st[, c("year", "state", "agent")])) && length(unique(st$state)) == 51)
check("State: Part D enrollment denominator present and positive", all(st$partd_enrollees > 0))
check("Prescriber: one row per NPI-agent-year after combining ribociclib products",
      !any(duplicated(pv[, c("year", "Prscrbr_NPI", "agent")])))
check("Prescriber: every released record has at least 11 claims", min(pv$Tot_Clms) >= 11)
check("Costs are nonnegative (national, state, prescriber)",
      all(nat$Tot_Drug_Cst >= 0) && all(st$Tot_Drug_Cst >= 0) && all(pv$Tot_Drug_Cst >= 0))
check("Agent shares of national fills sum to 1 in every year",
      all(abs(tapply(tab$share_fills, tab$year, sum) - 1) < 1e-12))
check("Prescriber-file and national shares each sum to 1 in every year 2018-2024",
      all(abs(tapply(sb$share_complete, sb$year, sum) - 1) < 1e-12) &&
      all(abs(tapply(sb$share_prescriber_file, sb$year, sum) - 1) < 1e-12))
check("Sign convention: diff_pp = 100 x (prescriber-file share - national share)",
      all(abs(sb$diff_pp - 100 * (sb$share_prescriber_file - sb$share_complete)) < 1e-9))
check("Visible claims and cost never exceed national totals",
      all(su$claims_observed <= su$claims_total) && all(su$cost_observed <= su$cost_total))
steps <- dec[nchar(dec$period) == 9 & as.integer(substr(dec$period, 6, 9)) - as.integer(substr(dec$period, 1, 4)) == 1, ]
check("LMDI: annual components add to the change in every year (additive identity)",
      all(abs(steps$change - (steps$volume + steps$mix + steps$price)) < 1))
check("LMDI: 2018-2024 total equals the sum of the six chained annual steps",
      abs(dec$change[dec$period == "2018-2024"] - sum(steps$change)) < 1)   # dollars; floating-point sums of billions
check("Real 2024 dollars equal nominal dollars in 2024", all(abs(tab$cost_real[tab$year == 2024] - tab$Tot_Drug_Cst[tab$year == 2024]) < 1e-6))
