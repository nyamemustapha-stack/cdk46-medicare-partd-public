# Supplementary tables for the CDK4/6 inhibitor Part D manuscript.
#
# Supplementary Table 1  Prescriber file compared with national totals, by drug and year:
#                        fills captured and each drug's share of fills in each file.
# Supplementary Table 2  Sensitivity of real cost per fill and of the LMDI spending decomposition
#                        to the price index: CPI-U all items (primary) against CPI-U medical care.
# Supplementary Table 3  Complete results of the ordinary and the left-truncated (at 11 claims)
#                        negative binomial models of published claim counts per prescriber.
#
# Inputs:  <output>/results/ from steps 02 to 04
# Outputs: <output>/results/supplement/SupplementaryTable1_file_comparison.csv
#          <output>/results/supplement/SupplementaryTable2_cpi_sensitivity_cost_per_fill.csv
#          <output>/results/supplement/SupplementaryTable2_cpi_sensitivity_lmdi.csv
#          <output>/results/supplement/SupplementaryTable3_negative_binomial_models.csv
#          <output>/results/supplement/supplement_numbers.txt  (every number in the supplement text)
#
# The LMDI code repeats 02_national.R with the deflator swapped; the all-items run is
# recomputed here and checked against decomposition_lmdi.csv so the two cannot drift apart.
#

if (!exists("derived_dir")) source("R/00_setup.R")
d <- res_dir
out_dir <- supp_dir
txt <- character()
say <- function(...) txt <<- c(txt, sprintf(...))
fm <- function(x, k = 0) formatC(x, format = "f", digits = k, big.mark = ",")
ci <- function(e, l, u) sprintf("%.2f (%.2f-%.2f)", e, l, u)


# ---- Supplementary Table 1: prescriber file compared with national totals ----

sup <- read.csv(file.path(d, "suppression_by_agent.csv"))
sup <- sup[sup$year >= 2018, ]
st1 <- do.call(rbind, lapply(split(sup, sup$year), function(x) data.frame(
  year = x$year,
  drug = x$agent,
  national_fills = x$fills_total,
  published_fills = x$fills_observed,
  fills_captured_pct = 100 * x$fills_observed / x$fills_total,
  national_share_pct = 100 * x$fills_total / sum(x$fills_total),
  published_share_pct = 100 * x$fills_observed / sum(x$fills_observed))))
st1$difference_pp <- st1$published_share_pct - st1$national_share_pct
st1 <- st1[order(st1$year, match(st1$drug, c("Palbociclib", "Ribociclib", "Abemaciclib"))), ]
stopifnot(nrow(st1) == 21)
write.csv(st1, file.path(out_dir, "SupplementaryTable1_file_comparison.csv"), row.names = FALSE)
say("== Supplementary Table 1 ==")
for (i in seq_len(nrow(st1))) say("%d %-11s national %s; published %s; captured %.1f%%; shares %.2f%% vs %.2f%%; difference %+.2f points",
  st1$year[i], st1$drug[i], fm(st1$national_fills[i], 1), fm(st1$published_fills[i], 1), st1$fills_captured_pct[i],
  st1$national_share_pct[i], st1$published_share_pct[i], st1$difference_pp[i])


# ---- Supplementary Table 3: negative binomial models, all terms ----

im <- read.csv(file.path(d, "intensity_models_full.csv"))
fit <- readRDS(file.path(d, "truncated_nb_fit.rds"))
stopifnot(!is.null(fit$theta_ord))

labels <- c(
  "(Intercept)" = "Intercept",
  "specialty_groupNurse practitioner" = "Nurse practitioner",
  "specialty_groupPhysician assistant" = "Physician assistant",
  "specialty_groupInternal medicine" = "Internal medicine physician",
  "specialty_groupOther" = "Other prescriber",
  "agentRibociclib" = "Ribociclib",
  "agentAbemaciclib" = "Abemaciclib",
  "regionNortheast" = "Northeast",
  "regionNorth Central" = "North Central",
  "regionWest" = "West",
  "regionOther" = "Territories or unknown")
years <- grepl("^year_f", im$term)
labels_all <- ifelse(years, sub("^year_f", "", im$term), labels[im$term])
group <- ifelse(im$term == "(Intercept)", "Intercept",
         ifelse(grepl("^specialty", im$term), "Specialty (reference: hematology or oncology physician)",
         ifelse(grepl("^agent", im$term), "Drug (reference: palbociclib)",
         ifelse(years, "Calendar year (reference: 2015)", "Census region (reference: South)"))))
st3 <- data.frame(
  group = group,
  covariate = labels_all,
  ordinary_nb_ratio_95ci = ci(im$irr_ordinary, im$lcl_ordinary, im$ucl_ordinary),
  truncated_nb_ratio_95ci = ci(im$irr_truncated, im$lcl_truncated, im$ucl_truncated))
stopifnot(!anyNA(st3$covariate), nrow(st3) == 20)

# The reported terms must equal the summary table written by 03_state_prescriber.R
short <- read.csv(file.path(d, "intensity_models.csv"))
chk <- merge(short, im, by = "term", suffixes = c("_short", ""))
stopifnot(nrow(chk) == nrow(short), max(abs(chk$irr_ordinary_short - chk$irr_ordinary)) < 1e-10,
          max(abs(chk$irr_truncated_short - chk$irr_truncated)) < 1e-10)
write.csv(st3, file.path(out_dir, "SupplementaryTable3_negative_binomial_models.csv"), row.names = FALSE)

say("")
say("== Supplementary Table 3 ==")
say("Records %s; prescribers (NPI clusters) %s", fm(fit$n_records), fm(fit$n_clusters))
say("Dispersion theta: ordinary NB %.3f; truncated NB %.3f", fit$theta_ord, fit$theta_trunc)
say("Observed mean claims per record %.1f; truncated NB implied untruncated mean %.1f", fit$mean_y, fit$mean_mu_trunc)
say("Truncated NB implied mean P(claims >= 11) %.3f", fit$p_obs_mean)
for (i in seq_len(nrow(st3))) say("%s | %s | ordinary %s | truncated %s", st3$group[i], st3$covariate[i],
                                  st3$ordinary_nb_ratio_95ci[i], st3$truncated_nb_ratio_95ci[i])


# ---- Supplementary Table 2: price index sensitivity ----

nat <- read.csv(file.path(d, "national_agent_year_table.csv"))
nat$cost_real_med <- nat$Tot_Drug_Cst * nat$deflator_med
stopifnot(all(abs(nat$cost_real_med / nat$Tot_30day_Fills - nat$cost_per_fill_real_med) < 1e-6))

et2a <- nat[, c("year", "agent", "cost_per_fill_nominal", "cost_per_fill_real", "cost_per_fill_real_med")]
write.csv(et2a, file.path(out_dir, "SupplementaryTable2_cpi_sensitivity_cost_per_fill.csv"), row.names = FALSE)

# Change in real cost per fill 2018 -> 2024 under each index
say("")
say("== Supplementary Table 2 ==")
for (a in c("Palbociclib", "Ribociclib", "Abemaciclib")) {
  x <- nat[nat$agent == a, ]
  for (y in sort(x$year)) say("%d %-11s nominal $%s; all-items $%s; medical $%s", y, a,
    fm(x$cost_per_fill_nominal[x$year == y]), fm(x$cost_per_fill_real[x$year == y]), fm(x$cost_per_fill_real_med[x$year == y]))
  say("%s change in real cost per fill 2018-2024: all-items %+.1f%%; medical %+.1f%%", a,
      100 * (x$cost_per_fill_real[x$year == 2024] / x$cost_per_fill_real[x$year == 2018] - 1),
      100 * (x$cost_per_fill_real_med[x$year == 2024] / x$cost_per_fill_real_med[x$year == 2018] - 1))
}

logmean <- function(a, b) ifelse(abs(a - b) < 1e-9 * pmax(a, b), a, (a - b) / (log(a) - log(b)))

# LMDI-I with a chosen deflator, as in 02_national.R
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

# Check the all-items run against the primary output of 02_national.R
prim <- read.csv(file.path(d, "decomposition_lmdi.csv"))
for (p in l_all$period) stopifnot(abs(prim$change[prim$period == p] - l_all$change[l_all$period == p]) < 1,
                                  abs(prim$price[prim$period == p] - l_all$price[l_all$period == p]) < 1)

et2b <- rbind(cbind(index = "CPI-U all items (primary)", l_all), cbind(index = "CPI-U medical care", l_med))
for (k in c("volume", "mix", "price")) et2b[[paste0(k, "_pct")]] <- 100 * et2b[[k]] / et2b$change
write.csv(et2b, file.path(out_dir, "SupplementaryTable2_cpi_sensitivity_lmdi.csv"), row.names = FALSE)
for (i in seq_len(nrow(et2b))) say("LMDI %s %s: change $%s M; volume $%s M (%.1f%%); mix $%s M (%.1f%%); price $%s M (%.1f%%)",
  et2b$index[i], et2b$period[i], fm(et2b$change[i] / 1e6, 1), fm(et2b$volume[i] / 1e6, 1), et2b$volume_pct[i],
  fm(et2b$mix[i] / 1e6, 1), et2b$mix_pct[i], fm(et2b$price[i] / 1e6, 1), et2b$price_pct[i])
say("Cumulative real gross cost 2015-2024: all-items $%s B; medical $%s B",
    fm(sum(nat$cost_real) / 1e9, 2), fm(sum(nat$cost_real_med) / 1e9, 2))

writeLines(txt, file.path(out_dir, "supplement_numbers.txt"))
cat(txt, sep = "\n")
