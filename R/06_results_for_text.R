# Collect every number cited in the manuscript text into one file, so the text can be
# checked line by line against analysis output (no hand-typed estimates).
#
# Output: <output>/results/results_for_text.txt

if (!exists("derived_dir")) source("R/00_setup.R")
d <- res_dir
nat <- read.csv(file.path(d, "national_agent_year_table.csv"))
out <- character()
say <- function(...) out <<- c(out, sprintf(...))
fm <- function(x, k = 0) formatC(x, format = "f", digits = k, big.mark = ",")

# National class totals
cls <- aggregate(cbind(Tot_Clms, Tot_30day_Fills, Tot_Drug_Cst, cost_real, bene_cost_share) ~ year, data = nat, FUN = sum)
cls$cost_per_fill_real <- cls$cost_real / cls$Tot_30day_Fills
say("== Class totals ==")
for (i in seq_len(nrow(cls))) say("%d: claims %s; fills %s; gross cost nominal $%s M; real 2024 $%s M; real cost/fill $%s; beneficiary cost share $%s M (%.2f%% of gross)",
  cls$year[i], fm(cls$Tot_Clms[i]), fm(cls$Tot_30day_Fills[i], 1), fm(cls$Tot_Drug_Cst[i] / 1e6, 1),
  fm(cls$cost_real[i] / 1e6, 1), fm(cls$cost_per_fill_real[i]), fm(cls$bene_cost_share[i] / 1e6, 1),
  100 * cls$bene_cost_share[i] / cls$Tot_Drug_Cst[i])
say("Cumulative gross cost 2015-2024: nominal $%s B; real 2024 $%s B",
    fm(sum(cls$Tot_Drug_Cst) / 1e9, 2), fm(sum(cls$cost_real) / 1e9, 2))
say("Fills 2024 vs 2015: ratio %.1f; 2024 vs 2018: %.2f; 2024 vs 2023: %+.1f%%; 2021 vs 2020: %+.1f%%",
    cls$Tot_30day_Fills[cls$year == 2024] / cls$Tot_30day_Fills[cls$year == 2015],
    cls$Tot_30day_Fills[cls$year == 2024] / cls$Tot_30day_Fills[cls$year == 2018],
    100 * (cls$Tot_30day_Fills[cls$year == 2024] / cls$Tot_30day_Fills[cls$year == 2023] - 1),
    100 * (cls$Tot_30day_Fills[cls$year == 2021] / cls$Tot_30day_Fills[cls$year == 2020] - 1))

say("")
say("== By agent ==")
for (i in seq_len(nrow(nat))) say("%d %-11s prescribers %s; benes %s%s; claims %s; fills %s; share fills %.1f%%; share cost %.1f%%; real cost/fill $%s (nominal $%s; med-CPI $%s); 65+ share of fills %.1f%%",
  nat$year[i], nat$agent[i], fm(nat$Tot_Prscrbrs[i]), fm(nat$Tot_Benes[i]), ifelse(nat$counts_summed_over_products[i], "*", ""),
  fm(nat$Tot_Clms[i]), fm(nat$Tot_30day_Fills[i], 1), 100 * nat$share_fills[i], 100 * nat$share_cost[i],
  fm(nat$cost_per_fill_real[i]), fm(nat$cost_per_fill_nominal[i]), fm(nat$cost_per_fill_real_med[i]), 100 * nat$ge65_share_fills[i])
for (a in unique(nat$agent)) {
  x <- nat[nat$agent == a, ]
  say("%s fills change 2020->2021: %+.1f%%; peak fills year %d", a,
      if (all(c(2020, 2021) %in% x$year)) 100 * (x$Tot_30day_Fills[x$year == 2021] / x$Tot_30day_Fills[x$year == 2020] - 1) else NA,
      x$year[which.max(x$Tot_30day_Fills)])
}

say("")
say("== Decomposition (LMDI, 2024 $M) ==")
dec <- read.csv(file.path(d, "decomposition_lmdi.csv"))
for (i in seq_len(nrow(dec))) say("%s: change %s; volume %s (%.1f%%); mix %s (%.1f%%); price %s (%.1f%%)",
  dec$period[i], fm(dec$change[i] / 1e6, 1), fm(dec$volume[i] / 1e6, 1), 100 * dec$volume[i] / dec$change[i],
  fm(dec$mix[i] / 1e6, 1), 100 * dec$mix[i] / dec$change[i], fm(dec$price[i] / 1e6, 1), 100 * dec$price[i] / dec$change[i])
cf <- read.csv(file.path(d, "decomposition_counterfactual.csv"))
say("Counterfactual 2018-2024: change %s; volume %s (%.1f%%); price %s (%.1f%%); interaction %s",
    fm(cf$change / 1e6, 1), fm(cf$due_volume / 1e6, 1), 100 * cf$due_volume / cf$change,
    fm(cf$due_price / 1e6, 1), 100 * cf$due_price / cf$change, fm(cf$interaction / 1e6, 1))

say("")
say("== States ==")
g <- read.csv(file.path(d, "state_gini.csv"))
for (i in seq_len(nrow(g))) say("Gini %d: %.3f (%.3f-%.3f)", g$year[i], g$gini[i], g$lcl[i], g$ucl[i])
sr <- read.csv(file.path(d, "state_rates.csv"))
cls_st <- unique(sr[, c("year", "state", "fills_per_1000_class")])
for (y in c(2015, 2019, 2024)) {
  r <- cls_st$fills_per_1000_class[cls_st$year == y]
  say("State class rate %d: median %.2f (IQR %.2f-%.2f); range %.2f (%s) to %.2f (%s); max/min ratio %.1f",
      y, median(r), quantile(r, .25), quantile(r, .75), min(r), cls_st$state[cls_st$year == y][which.min(r)],
      max(r), cls_st$state[cls_st$year == y][which.max(r)], max(r) / min(r))
}
w <- reshape(cls_st[cls_st$year %in% c(2019, 2024), ], idvar = "state", timevar = "year", direction = "wide")
say("States with lower rate in 2024 than 2019: %s", paste(w$state[w$fills_per_1000_class.2024 < w$fills_per_1000_class.2019], collapse = ", "))
say("Withheld state-agent-year cells (0-10 claims): see cleaning_log.txt")
o <- read.csv(file.path(d, "state_outliers.csv"))
say("Outliers |modZ|>3.5: %s", paste(sprintf("%s %d (%.2f per 1,000; Z %.1f)", o$state, o$year, o$fills_per_1000, o$mod_z), collapse = "; "))
s24 <- read.csv(file.path(d, "state_agent_share_2024.csv"))
for (a in c("Palbociclib", "Ribociclib", "Abemaciclib")) {
  x <- s24[s24$agent == a, ]
  say("2024 state share %s: median %.1f%% (IQR %.1f-%.1f); min %.1f%% (%s); max %.1f%% (%s)", a,
      100 * median(x$share), 100 * quantile(x$share, .25), 100 * quantile(x$share, .75),
      100 * min(x$share), x$state[which.min(x$share)], 100 * max(x$share), x$state[which.max(x$share)])
}
sv <- read.csv(file.path(d, "state_sensitivity_withheld_missing.csv"))
for (y in c(2015, 2019, 2024)) {
  x <- sv[sv$year == y, ]
  say("Sensitivity (withheld as missing) %d: %d jurisdictions; median rate %.2f (IQR %.2f-%.2f) vs %.2f with zeros; Gini %.3f vs %.3f",
      y, x$n_jurisdictions, x$median_rate, x$q1, x$q3, x$median_rate_zero, x$gini, x$gini_zero)
}
say("Sensitivity (withheld as missing), Gini range across years: %.3f-%.3f (with zeros %.3f-%.3f)",
    min(sv$gini), max(sv$gini), min(sv$gini_zero), max(sv$gini_zero))
ss <- read.csv(file.path(d, "state_share_2024_withheld_missing.csv"))
for (i in seq_len(nrow(ss))) say("Sensitivity (withheld as missing) 2024 state share %s: %d jurisdictions; median %.1f%% (IQR %.1f-%.1f)",
    ss$agent[i], ss$n_jurisdictions[i], 100 * ss$median[i], 100 * ss$q1[i], 100 * ss$q3[i])

say("")
say("== Prescribers (observable, >= 11 claims) ==")
sp <- read.csv(file.path(d, "specialty_share.csv"))
for (y in c(2015, 2018, 2024)) {
  x <- sp[sp$year == y, ]
  say("%d: %s", y, paste(sprintf("%s %.1f%% of fills (%s prescribers)", x$specialty_group, 100 * x$share, fm(x$prescribers)), collapse = "; "))
}
sa <- read.csv(file.path(d, "specialty_agent_share.csv"))
for (y in c(2018, 2021, 2024)) {
  x <- sa[sa$year == y & sa$agent == "Palbociclib", ]
  say("Palbociclib share within specialty %d: %s", y, paste(sprintf("%s %.1f%%", x$specialty_group, 100 * x$share), collapse = "; "))
}
pv <- read.csv(file.path(derived_dir, "provider_agent_year.csv"))
say("Provider records %s; unique NPIs %s; median claims per record %s (IQR %s-%s)",
    fm(nrow(pv)), fm(length(unique(pv$Prscrbr_NPI))), fm(median(pv$Tot_Clms)), fm(quantile(pv$Tot_Clms, .25)), fm(quantile(pv$Tot_Clms, .75)))
irr <- read.csv(file.path(d, "intensity_models.csv"))
for (i in seq_len(nrow(irr))) say("IRR %s: ordinary %.2f (%.2f-%.2f); truncated %.2f (%.2f-%.2f)", irr$term[i],
  irr$irr_ordinary[i], irr$lcl_ordinary[i], irr$ucl_ordinary[i], irr$irr_truncated[i], irr$lcl_truncated[i], irr$ucl_truncated[i])

say("")
say("== Suppression ==")
su <- read.csv(file.path(d, "suppression_by_agent.csv"))
tot <- colSums(su[, c("prescribers_total", "prescribers_observed", "claims_total", "claims_observed", "cost_total", "cost_observed")])
say("All years: prescriber-agent-years visible %.1f%%; claims %.1f%%; gross cost %.1f%%",
    100 * tot["prescribers_observed"] / tot["prescribers_total"], 100 * tot["claims_observed"] / tot["claims_total"],
    100 * tot["cost_observed"] / tot["cost_total"])
say("Hidden gross cost all years: $%s B nominal", fm((tot["cost_total"] - tot["cost_observed"]) / 1e9, 2))
for (a in c("Palbociclib", "Ribociclib", "Abemaciclib")) {
  x <- su[su$agent == a & su$year >= 2018, ]
  say("%s 2018-2024 claims visible: %.1f%%-%.1f%%; 2024 %.1f%%; prescribers visible 2024 %.1f%%", a,
      min(x$pct_claims_observed), max(x$pct_claims_observed), x$pct_claims_observed[x$year == 2024],
      x$pct_prescribers_observed[x$year == 2024])
}
sb <- read.csv(file.path(d, "share_bias_prescriber_file.csv"))
for (y in c(2018, 2022, 2024)) {
  x <- sb[sb$year == y, ]
  say("Share error from prescriber file %d: %s", y, paste(sprintf("%s %+.1f pp (%.1f%% vs %.1f%%)", x$agent, x$diff_pp,
      100 * x$share_prescriber_file, 100 * x$share_complete), collapse = "; "))
}
# Range over every year in which all three agents were marketed (2018-2024), taken from all
# seven years rather than from selected years.
for (a in c("Palbociclib", "Ribociclib", "Abemaciclib")) {
  x <- sb[sb$agent == a & sb$year >= 2018, ]
  say("Share error from prescriber file 2018-2024, %s: %+.1f to %+.1f pp (min in %d, max in %d)", a,
      min(x$diff_pp), max(x$diff_pp), x$year[which.min(x$diff_pp)], x$year[which.max(x$diff_pp)])
}
tnb <- readRDS(file.path(d, "truncated_nb_fit.rds"))
say("Truncated NB implied P(>=11) %.3f vs observed %.3f", tnb$p_obs_mean, tot["prescribers_observed"] / tot["prescribers_total"])

writeLines(out, file.path(d, "results_for_text.txt"))
cat(out, sep = "\n")
