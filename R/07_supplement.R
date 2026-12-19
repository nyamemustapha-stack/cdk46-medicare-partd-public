# Supplement 1 tables for the CDK4/6 inhibitor Part D manuscript.
#
# eTable 1  Prescribing-intensity models: ordinary negative binomial (primary) against the
#           negative binomial left-truncated at 11 claims, with the external check that led
#           us to set the truncated model aside.
# eTable 2  Sensitivity of real cost per fill and of the LMDI spending decomposition to the
#           price index: CPI-U all items (primary) against CPI-U medical care.
#
# Inputs:  <output>/results/ from steps 02 to 04
# Outputs: <output>/results/supplement/eTable1_intensity_models.csv
#          <output>/results/supplement/eTable2_cpi_sensitivity_cost_per_fill.csv
#          <output>/results/supplement/eTable2_cpi_sensitivity_lmdi.csv
#          <output>/results/supplement/supplement_numbers.txt  (every number in the supplement text)
#
# The LMDI code repeats 03_national.R with the deflator swapped; the all-items run is
# recomputed here and checked against decomposition_lmdi.csv so the two cannot drift apart.
#

if (!exists("derived_dir")) source("R/00_setup.R")
d <- res_dir
out_dir <- supp_dir
txt <- character()
say <- function(...) txt <<- c(txt, sprintf(...))
fm <- function(x, k = 0) formatC(x, format = "f", digits = k, big.mark = ",")
ci <- function(e, l, u) sprintf("%.2f (%.2f-%.2f)", e, l, u)


# ---- eTable 1: intensity models ----

im <- read.csv(file.path(d, "intensity_models.csv"))
fit <- readRDS(file.path(d, "truncated_nb_fit.rds"))
stopifnot(!is.null(fit$theta_ord))

labels <- c(
  "specialty_groupNurse practitioner" = "Nurse practitioner",
  "specialty_groupPhysician assistant" = "Physician assistant",
  "specialty_groupInternal medicine" = "Internal medicine",
  "specialty_groupOther" = "Other specialty",
  "agentRibociclib" = "Ribociclib",
  "agentAbemaciclib" = "Abemaciclib",
  "regionNortheast" = "Northeast",
  "regionNorth Central" = "North Central (Midwest)",
  "regionWest" = "West",
  "regionOther" = "Territories or unknown")
group <- ifelse(grepl("^specialty", im$term), "Specialty (reference: hematology/oncology physician)",
         ifelse(grepl("^agent", im$term), "Agent (reference: palbociclib)",
                "Census region (reference: South)"))
et1 <- data.frame(
  group = group,
  covariate = labels[im$term],
  ordinary_nb_irr_95ci = ci(im$irr_ordinary, im$lcl_ordinary, im$ucl_ordinary),
  truncated_nb_irr_95ci = ci(im$irr_truncated, im$lcl_truncated, im$ucl_truncated))
stopifnot(!anyNA(et1$covariate))
write.csv(et1, file.path(out_dir, "eTable1_intensity_models.csv"), row.names = FALSE)

# Observed visibility of prescriber-agent-years, from the suppression analysis
sup <- read.csv(file.path(d, "suppression_by_agent.csv"))
say("== eTable 1 ==")
say("Records %s; prescribers (NPI clusters) %s", fm(fit$n_records), fm(fit$n_clusters))
say("Dispersion theta: ordinary NB %.3f; truncated NB %.3f", fit$theta_ord, fit$theta_trunc)
say("Observed mean claims per record %.1f; truncated NB implied untruncated mean %.1f", fit$mean_y, fit$mean_mu_trunc)
say("Truncated NB implied mean P(claims >= 11) %.3f", fit$p_obs_mean)
for (i in seq_len(nrow(et1))) say("%s | %s | ordinary %s | truncated %s", et1$group[i], et1$covariate[i],
                                  et1$ordinary_nb_irr_95ci[i], et1$truncated_nb_irr_95ci[i])


# ---- eTable 2: price index sensitivity ----

nat <- read.csv(file.path(d, "national_agent_year_table.csv"))
nat$cost_real_med <- nat$Tot_Drug_Cst * nat$deflator_med
stopifnot(all(abs(nat$cost_real_med / nat$Tot_30day_Fills - nat$cost_per_fill_real_med) < 1e-6))

et2a <- nat[, c("year", "agent", "cost_per_fill_nominal", "cost_per_fill_real", "cost_per_fill_real_med")]
write.csv(et2a, file.path(out_dir, "eTable2_cpi_sensitivity_cost_per_fill.csv"), row.names = FALSE)

# Change in real cost per fill 2018 -> 2024 under each index
say("")
say("== eTable 2 ==")
for (a in c("Palbociclib", "Ribociclib", "Abemaciclib")) {
  x <- nat[nat$agent == a, ]
  for (y in sort(x$year)) say("%d %-11s nominal $%s; all-items $%s; medical $%s", y, a,
    fm(x$cost_per_fill_nominal[x$year == y]), fm(x$cost_per_fill_real[x$year == y]), fm(x$cost_per_fill_real_med[x$year == y]))
  say("%s change in real cost per fill 2018-2024: all-items %+.1f%%; medical %+.1f%%", a,
      100 * (x$cost_per_fill_real[x$year == 2024] / x$cost_per_fill_real[x$year == 2018] - 1),
      100 * (x$cost_per_fill_real_med[x$year == 2024] / x$cost_per_fill_real_med[x$year == 2018] - 1))
}

logmean <- function(a, b) ifelse(abs(a - b) < 1e-9 * pmax(a, b), a, (a - b) / (log(a) - log(b)))

# LMDI-I with a chosen deflator, as in 03_national.R
lmdi <- function(cost_col) {
  dd <- nat
  dd$cr <- dd[[cost_col]]
  dd$cpf <- dd$cr / dd$Tot_30day_Fills
  steps <- do.call(rbind, lapply(2018:2023, function(y) {
    m <- merge(dd[dd$year == y, ], dd[dd$year == y + 1, ], by = "agent", suffixes = c("_0", "_1"))
    stopifnot(nrow(m) == 3)
    w <- logmean(m$cr_1, m$cr_0)
    data.frame(year_from = y, year_to = y + 1, change = sum(m$cr_1) - sum(m$cr_0),
               volume = sum(w * log(m$class_Tot_30day_Fills_1 / m$class_Tot_30day_Fills_0)),
               mix = sum(w * log(m$share_fills_1 / m$share_fills_0)),
               price = sum(w * log(m$cpf_1 / m$cpf_0)))
  }))
  stopifnot(all(abs(steps$change - (steps$volume + steps$mix + steps$price)) < 1))
  do.call(rbind, lapply(list(c(2018, 2024), c(2018, 2021), c(2021, 2024)), function(p) {
    s <- steps[steps$year_from >= p[1] & steps$year_to <= p[2], ]
    data.frame(period = paste0(p[1], "-", p[2]), change = sum(s$change), volume = sum(s$volume),
               mix = sum(s$mix), price = sum(s$price))
  }))
}
l_all <- lmdi("cost_real")
l_med <- lmdi("cost_real_med")

# Check the all-items run against the primary output of 03_national.R
prim <- read.csv(file.path(d, "decomposition_lmdi.csv"))
for (p in l_all$period) stopifnot(abs(prim$change[prim$period == p] - l_all$change[l_all$period == p]) < 1,
                                  abs(prim$price[prim$period == p] - l_all$price[l_all$period == p]) < 1)

et2b <- rbind(cbind(index = "CPI-U all items (primary)", l_all), cbind(index = "CPI-U medical care", l_med))
for (k in c("volume", "mix", "price")) et2b[[paste0(k, "_pct")]] <- 100 * et2b[[k]] / et2b$change
write.csv(et2b, file.path(out_dir, "eTable2_cpi_sensitivity_lmdi.csv"), row.names = FALSE)
for (i in seq_len(nrow(et2b))) say("LMDI %s %s: change $%s M; volume $%s M (%.1f%%); mix $%s M (%.1f%%); price $%s M (%.1f%%)",
  et2b$index[i], et2b$period[i], fm(et2b$change[i] / 1e6, 1), fm(et2b$volume[i] / 1e6, 1), et2b$volume_pct[i],
  fm(et2b$mix[i] / 1e6, 1), et2b$mix_pct[i], fm(et2b$price[i] / 1e6, 1), et2b$price_pct[i])
say("Cumulative real gross cost 2015-2024: all-items $%s B; medical $%s B",
    fm(sum(nat$cost_real) / 1e9, 2), fm(sum(nat$cost_real_med) / 1e9, 2))

writeLines(txt, file.path(out_dir, "supplement_numbers.txt"))
cat(txt, sep = "\n")
