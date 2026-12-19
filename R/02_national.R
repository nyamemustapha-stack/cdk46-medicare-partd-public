# National use, market share, cost per fill and decomposition of spending growth for
# CDK4/6 inhibitors in Medicare Part D, 2015-2024 (Aims A and B).
#
# Input:  <output>/derived/national_agent_year.csv (01_clean.R) and the pinned BLS CPI snapshot
# Output: <output>/results/
#   national_agent_year_table.csv   Table 1 source: counts, gross cost, cost per fill
#   market_share.csv                agent share of class 30-day fills and of gross cost
#   decomposition_lmdi.csv          volume, agent-mix and price components of spending change
#   decomposition_counterfactual.csv Seiger-style split, for comparison with prior work
#
# The national figures are complete counts of Part D prescription drug events (the
# Geography and Drug file is not subject to prescriber-level suppression), so they carry
# no sampling error and are reported without confidence intervals.
#
# Spending decomposition. Class gross cost in year t is
#     S_t = sum_i F_t * s_it * p_it
# where F_t is total class 30-day fills, s_it agent i's share of fills and p_it agent i's
# real gross cost per 30-day fill. The change between two years is split additively and
# exactly (no residual) with the logarithmic mean Divisia index (LMDI-I):
#     volume = sum_i L_i * ln(F_1 / F_0)
#     mix    = sum_i L_i * ln(s_i1 / s_i0)
#     price  = sum_i L_i * ln(p_i1 / p_i0)
# with weights L_i = (S_i1 - S_i0) / (ln S_i1 - ln S_i0). LMDI needs every agent present
# in both years, so the decomposition starts in 2018, the first full year with all three
# agents on the market. Annual decompositions are chained and summed over each period.
#

if (!exists("derived_dir")) source("R/00_setup.R")
out_dir <- res_dir

nat <- read.csv(file.path(derived_dir, "national_agent_year.csv"))
cpi <- read.csv(file.path(cpi_dir, "bls_cpi_annual.csv"))

# Deflators to 2024 dollars
cpi_all <- cpi[cpi$series == "CUUR0000SA0", ]
cpi_med <- cpi[cpi$series == "CUUR0000SAM", ]
nat$deflator_all <- cpi_all$value[cpi_all$year == 2024] / cpi_all$value[match(nat$year, cpi_all$year)]
nat$deflator_med <- cpi_med$value[cpi_med$year == 2024] / cpi_med$value[match(nat$year, cpi_med$year)]
stopifnot(!anyNA(nat$deflator_all), !anyNA(nat$deflator_med))

nat$cost_real <- nat$Tot_Drug_Cst * nat$deflator_all
nat$cost_per_fill_nominal <- nat$Tot_Drug_Cst / nat$Tot_30day_Fills
nat$cost_per_fill_real <- nat$cost_real / nat$Tot_30day_Fills
nat$cost_per_fill_real_med <- nat$Tot_Drug_Cst * nat$deflator_med / nat$Tot_30day_Fills
nat$fills_per_claim <- nat$Tot_30day_Fills / nat$Tot_Clms
nat$ge65_share_fills <- nat$GE65_Tot_30day_Fills / nat$Tot_30day_Fills
# Beneficiary cost sharing: CMS reports total beneficiary cost share separately for
# low-income-subsidy (LIS) and non-LIS beneficiaries.
nat$bene_cost_share <- nat$LIS_Bene_Cst_Shr + nat$NonLIS_Bene_Cst_Shr
nat$bene_share_of_gross <- nat$bene_cost_share / nat$Tot_Drug_Cst


# ---- Class totals and market share ----

class_tot <- aggregate(cbind(Tot_Clms, Tot_30day_Fills, Tot_Drug_Cst, cost_real) ~ year, data = nat, FUN = sum)
names(class_tot)[-1] <- paste0("class_", names(class_tot)[-1])
nat <- merge(nat, class_tot, by = "year")
nat$share_fills <- nat$Tot_30day_Fills / nat$class_Tot_30day_Fills
nat$share_claims <- nat$Tot_Clms / nat$class_Tot_Clms
nat$share_cost <- nat$Tot_Drug_Cst / nat$class_Tot_Drug_Cst
stopifnot(all(abs(tapply(nat$share_fills, nat$year, sum) - 1) < 1e-12))

nat <- nat[order(nat$year, match(nat$agent, c("Palbociclib", "Ribociclib", "Abemaciclib"))), ]
write.csv(nat, file.path(out_dir, "national_agent_year_table.csv"), row.names = FALSE)
write.csv(nat[, c("year", "agent", "Tot_30day_Fills", "share_fills", "share_claims", "share_cost")],
          file.path(out_dir, "market_share.csv"), row.names = FALSE)

cat("\nClass totals by year (real = 2024 dollars, CPI-U all items):\n")
print(transform(class_tot, class_cost_real_bn = round(class_cost_real / 1e9, 3))[, c("year", "class_Tot_30day_Fills", "class_cost_real_bn")])
cat("\nShare of class 30-day fills:\n")
print(round(xtabs(share_fills ~ year + agent, data = nat), 3))
cat("\nReal gross cost per 30-day fill (2024 $):\n")
print(round(xtabs(cost_per_fill_real ~ year + agent, data = nat)))


# ---- LMDI decomposition, chained annually from 2018 ----

logmean <- function(a, b) ifelse(abs(a - b) < 1e-9 * pmax(a, b), a, (a - b) / (log(a) - log(b)))

lmdi_step <- function(d0, d1) {
  m <- merge(d0, d1, by = "agent", suffixes = c("_0", "_1"))
  stopifnot(nrow(m) == 3)
  w <- logmean(m$cost_real_1, m$cost_real_0)
  data.frame(
    year_from = d0$year[1], year_to = d1$year[1],
    change = sum(m$cost_real_1) - sum(m$cost_real_0),
    volume = sum(w * log(m$class_Tot_30day_Fills_1 / m$class_Tot_30day_Fills_0)),
    mix = sum(w * log(m$share_fills_1 / m$share_fills_0)),
    price = sum(w * log(m$cost_per_fill_real_1 / m$cost_per_fill_real_0)))
}

steps <- do.call(rbind, lapply(2018:2023, function(y) lmdi_step(nat[nat$year == y, ], nat[nat$year == y + 1, ])))
stopifnot(all(abs(steps$change - (steps$volume + steps$mix + steps$price)) < 1))   # exact to rounding

period_sum <- function(from, to) {
  s <- steps[steps$year_from >= from & steps$year_to <= to, ]
  data.frame(period = paste0(from, "-", to), change = sum(s$change), volume = sum(s$volume),
             mix = sum(s$mix), price = sum(s$price))
}
decomp <- rbind(period_sum(2018, 2024), period_sum(2018, 2021), period_sum(2021, 2024), period_sum(2018, 2023))
decomp$volume_pct <- 100 * decomp$volume / decomp$change
decomp$mix_pct <- 100 * decomp$mix / decomp$change
decomp$price_pct <- 100 * decomp$price / decomp$change
write.csv(rbind(transform(steps, period = paste0(year_from, "-", year_to))[, c("period", "change", "volume", "mix", "price")],
                decomp[, c("period", "change", "volume", "mix", "price")]),
          file.path(out_dir, "decomposition_lmdi.csv"), row.names = FALSE)
cat("\nLMDI decomposition of change in real class gross cost (2024 $ millions):\n")
print(transform(decomp, change = round(change / 1e6, 1), volume = round(volume / 1e6, 1),
                mix = round(mix / 1e6, 1), price = round(price / 1e6, 1),
                volume_pct = round(volume_pct, 1), mix_pct = round(mix_pct, 1), price_pct = round(price_pct, 1)))


# ---- Counterfactual split used by Seiger et al. (for comparison only) ----
# 2024 spending if (a) cost per fill had stayed at its 2018 level, (b) fills had stayed at
# 2018 levels. This two-scenario split leaves an interaction term, which is reported.

d18 <- nat[nat$year == 2018, ]; d24 <- nat[nat$year == 2024, ]
m <- merge(d18, d24, by = "agent", suffixes = c("_18", "_24"))
s18 <- sum(m$cost_real_18); s24 <- sum(m$cost_real_24)
due_volume <- sum(m$Tot_30day_Fills_24 * m$cost_per_fill_real_18) - s18
due_price <- sum(m$Tot_30day_Fills_18 * m$cost_per_fill_real_24) - s18
cf <- data.frame(period = "2018-2024", change = s24 - s18, due_volume = due_volume, due_price = due_price,
                 interaction = (s24 - s18) - due_volume - due_price)
write.csv(cf, file.path(out_dir, "decomposition_counterfactual.csv"), row.names = FALSE)
cat("\nCounterfactual split, 2018-2024 (2024 $ millions):\n")
print(round(cf[, -1] / 1e6, 1))
