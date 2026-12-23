# State variation and prescriber patterns for CDK4/6 inhibitors in Medicare Part D (Aim C).
#
# Inputs: <output>/derived/state_agent_year.csv, provider_agent_year.csv
# Outputs (<output>/results/):
#   state_rates.csv            class and agent fills per 1,000 Part D enrollees, by state-year
#   state_gini.csv             Gini of state class rates by year, percentile bootstrap 95% CI
#   state_outliers.csv         high- and low-rate states by modified Z-score (|Z| > 3.5)
#   state_agent_share_2024.csv agent share of fills by state in 2024, and its spread
#   specialty_share.csv        share of observable fills by prescriber specialty group, by year
#   specialty_agent_share.csv  agent share of fills within each specialty group, by year
#   intensity_models.csv       incidence rate ratios from the truncated and ordinary NB models
#
# State numerators come from the Geography and Drug file (state rows withheld only when a
# state-agent-year had 0-10 claims), not from summing the suppressed prescriber file.
# Prescriber analyses use the Provider and Drug file, which contains only prescriber-agent-
# years with at least 11 claims; results describe that observable population.
#
# Prescribing-intensity model. The outcome, claims per prescriber-agent-year, is observed
# only when it is 11 or more. Two models are fitted:
#   (a) an ordinary NB2 model with NPI-clustered standard errors (as in Hammersmith et al.),
#       interpreted conditionally: intensity among prescriber-agent-years above the threshold;
#   (b) an NB2 model left-truncated at 11,
#           log L_j = log f_NB(y_j; mu_j, theta) - log P(Y >= 11; mu_j, theta),
#       with NPI-clustered sandwich errors (scores by central differences), which in
#       principle recovers the untruncated mean.
# Model (b) was planned as primary. It failed an external check made in 04_suppression.R:
# it implies that 4.8% of prescriber-agent-years reach 11 claims, whereas the Geography and
# Drug file shows that 39.4% of prescribers do. Its correction depends entirely on the NB
# shape below 11, which the data cannot inform, so it extrapolates badly. Model (a), with its
# conditional interpretation, is therefore reported as primary and (b) is reported in the
# supplement with this check. This change was made on the basis of the validation result,
# not the direction of the estimates (both models give IRRs on the same side of 1).
#

library(MASS)
library(sandwich)

if (!exists("derived_dir")) source("R/00_setup.R")
out_dir <- res_dir
agents <- c("Palbociclib", "Ribociclib", "Abemaciclib")


# ---- 1. State rates per 1,000 Part D enrollees ----

st <- read.csv(file.path(derived_dir, "state_agent_year.csv"))
class_st <- aggregate(cbind(Tot_30day_Fills, Tot_Drug_Cst) ~ year + state + partd_enrollees + female_medicare_benes,
                      data = st, FUN = sum)
class_st$fills_per_1000 <- 1000 * class_st$Tot_30day_Fills / class_st$partd_enrollees
class_st$fills_per_1000_female <- 1000 * class_st$Tot_30day_Fills / class_st$female_medicare_benes
st$fills_per_1000 <- 1000 * st$Tot_30day_Fills / st$partd_enrollees
write.csv(merge(st, class_st[, c("year", "state", "fills_per_1000")], by = c("year", "state"),
                suffixes = c("_agent", "_class")),
          file.path(out_dir, "state_rates.csv"), row.names = FALSE)

cat("State class rate (fills per 1,000 Part D enrollees), median [IQR] and range by year:\n")
for (y in sort(unique(class_st$year))) {
  r <- class_st$fills_per_1000[class_st$year == y]
  cat(sprintf("  %d  %.2f [%.2f-%.2f]  range %.2f-%.2f\n", y, median(r), quantile(r, .25), quantile(r, .75), min(r), max(r)))
}

# Gini across the 51 jurisdictions. The bootstrap resamples jurisdictions, so its interval
# shows sensitivity to the mix of jurisdictions, not sampling error in a complete national count. Each state is one unit (unweighted), so the Gini
# describes inequality in state rates, not in individual access.
gini <- function(x) {
  x <- sort(x); n <- length(x)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
}
set.seed(20261124)   # for the bootstrap resampling of states below
gini_tab <- do.call(rbind, lapply(sort(unique(class_st$year)), function(y) {
  r <- class_st$fills_per_1000[class_st$year == y]
  boot <- replicate(2000, gini(sample(r, replace = TRUE)))
  data.frame(year = y, gini = gini(r), lcl = quantile(boot, .025), ucl = quantile(boot, .975))
}))
write.csv(gini_tab, file.path(out_dir, "state_gini.csv"), row.names = FALSE)
cat("\nGini of state rates (95% bootstrap CI):\n"); print(round(gini_tab, 3), row.names = FALSE)

# Outlying states by modified Z-score (Iglewicz and Hoaglin), |Z| > 3.5
outl <- do.call(rbind, lapply(sort(unique(class_st$year)), function(y) {
  d <- class_st[class_st$year == y, ]
  med <- median(d$fills_per_1000); mad_raw <- median(abs(d$fills_per_1000 - med))
  d$mod_z <- 0.6745 * (d$fills_per_1000 - med) / mad_raw
  d[abs(d$mod_z) > 3.5, c("year", "state", "fills_per_1000", "mod_z")]
}))
write.csv(outl, file.path(out_dir, "state_outliers.csv"), row.names = FALSE)
cat("\nOutlying state-years (|modified Z| > 3.5):\n"); print(outl, row.names = FALSE)

# Agent share by state in 2024: how evenly did the shift reach states?
s24 <- st[st$year == 2024, ]
tot24 <- aggregate(Tot_30day_Fills ~ state, data = s24, FUN = sum)
s24 <- merge(s24, tot24, by = "state", suffixes = c("", "_class"))
s24$share <- s24$Tot_30day_Fills / s24$Tot_30day_Fills_class
write.csv(s24[, c("state", "agent", "Tot_30day_Fills", "Tot_30day_Fills_class", "share")],
          file.path(out_dir, "state_agent_share_2024.csv"), row.names = FALSE)
cat("\nAgent share across states, 2024: median [IQR], min-max\n")
for (a in agents) {
  x <- s24$share[s24$agent == a]
  cat(sprintf("  %-12s %.3f [%.3f-%.3f]  %.3f-%.3f\n", a, median(x), quantile(x, .25), quantile(x, .75), min(x), max(x)))
}

# Sensitivity: withheld state-agent-years (0-10 claims) treated as missing instead of 0.
# A state-year with any withheld agent cell has no class rate and is left out of that year's
# median and Gini; a state with any withheld cell in 2024 is left out of the 2024 shares.
held_sy <- unique(st[st$withheld, c("year", "state")])
held_key <- paste(held_sy$year, held_sy$state)
cs_m <- class_st[!(paste(class_st$year, class_st$state) %in% held_key), ]
sens <- do.call(rbind, lapply(sort(unique(class_st$year)), function(y) {
  r <- cs_m$fills_per_1000[cs_m$year == y]
  data.frame(year = y, n_jurisdictions = length(r), median_rate = median(r),
             q1 = quantile(r, .25), q3 = quantile(r, .75), gini = gini(r),
             median_rate_zero = median(class_st$fills_per_1000[class_st$year == y]),
             gini_zero = gini(class_st$fills_per_1000[class_st$year == y]))
}))
s24_m <- s24[!(s24$state %in% held_sy$state[held_sy$year == 2024]), ]
sens_share <- do.call(rbind, lapply(agents, function(a) {
  x <- s24_m$share[s24_m$agent == a]
  data.frame(agent = a, n_jurisdictions = length(x), median = median(x), q1 = quantile(x, .25), q3 = quantile(x, .75))
}))
write.csv(sens, file.path(out_dir, "state_sensitivity_withheld_missing.csv"), row.names = FALSE)
write.csv(sens_share, file.path(out_dir, "state_share_2024_withheld_missing.csv"), row.names = FALSE)
cat("\nSensitivity, withheld cells treated as missing (state-years with any withheld cell excluded):\n")
print(round(sens, 3), row.names = FALSE); print(sens_share, row.names = FALSE)


# ---- 2. Prescriber specialty ----

pv <- read.csv(file.path(derived_dir, "provider_agent_year.csv"))
pv$agent <- factor(pv$agent, levels = agents)
pv$specialty_group <- factor(pv$specialty_group,
  levels = c("Hematology/oncology physician", "Nurse practitioner", "Physician assistant", "Internal medicine", "Other"))

spec <- aggregate(Tot_30day_Fills ~ year + specialty_group, data = pv, FUN = sum)
spec_tot <- aggregate(Tot_30day_Fills ~ year, data = pv, FUN = sum)
spec <- merge(spec, spec_tot, by = "year", suffixes = c("", "_year"))
spec$share <- spec$Tot_30day_Fills / spec$Tot_30day_Fills_year
n_npi <- aggregate(Prscrbr_NPI ~ year + specialty_group, data = pv, FUN = function(x) length(unique(x)))
names(n_npi)[3] <- "prescribers"
spec <- merge(spec, n_npi, by = c("year", "specialty_group"))
write.csv(spec, file.path(out_dir, "specialty_share.csv"), row.names = FALSE)
cat("\nShare of observable fills by specialty group:\n")
print(round(xtabs(share ~ year + specialty_group, data = spec), 3))

# Did the agent shift differ by who prescribes? Agent share within specialty group.
sa <- aggregate(Tot_30day_Fills ~ year + specialty_group + agent, data = pv, FUN = sum)
sa <- merge(sa, aggregate(Tot_30day_Fills ~ year + specialty_group, data = pv, FUN = sum),
            by = c("year", "specialty_group"), suffixes = c("", "_group"))
sa$share <- sa$Tot_30day_Fills / sa$Tot_30day_Fills_group
write.csv(sa, file.path(out_dir, "specialty_agent_share.csv"), row.names = FALSE)
cat("\nPalbociclib share of fills within specialty group, selected years:\n")
print(round(xtabs(share ~ year + specialty_group, data = sa[sa$agent == "Palbociclib" & sa$year %in% c(2018, 2021, 2024), ]), 3))


# ---- 3. Prescribing intensity: NB2 left-truncated at 11 ----

# Census region from prescriber state (DC assigned to South; territories and unknown to "Other")
region_of <- setNames(as.character(state.region), state.abb)
region_of["DC"] <- "South"
pv$region <- region_of[pv$Prscrbr_State_Abrvtn]
pv$region[is.na(pv$region)] <- "Other"
pv$region <- factor(pv$region, levels = c("South", "Northeast", "North Central", "West", "Other"))
pv$year_f <- factor(pv$year)
cat("\nPrescriber-agent-years by region:\n"); print(table(pv$region))

X <- model.matrix(~ specialty_group + agent + year_f + region, data = pv)
y <- pv$Tot_Clms
trunc_at <- 11

# Per-record log-likelihood; parameters are beta and log(theta)
loglik_i <- function(par) {
  beta <- par[-length(par)]; theta <- exp(par[length(par)])
  mu <- exp(drop(X %*% beta))
  dnbinom(y, size = theta, mu = mu, log = TRUE) -
    pnbinom(trunc_at - 1, size = theta, mu = mu, lower.tail = FALSE, log.p = TRUE)
}
negll <- function(par) -sum(loglik_i(par))
n_warn <- 0   # warnings raised during optimization (NaN at trial parameter values)

# Start from the ordinary NB fit, which is also the comparison model
nb_ord <- glm.nb(Tot_Clms ~ specialty_group + agent + year_f + region, data = pv)
start <- c(coef(nb_ord), log(nb_ord$theta))
fit <- withCallingHandlers(
  optim(start, negll, method = "BFGS", control = list(maxit = 2000, reltol = 1e-12), hessian = TRUE),
  warning = function(w) { n_warn <<- n_warn + 1; invokeRestart("muffleWarning") })
cat("\nTruncated NB: convergence code", fit$convergence, " log-likelihood", round(-fit$value, 1),
    " theta", round(exp(fit$par[length(fit$par)]), 3), "\n")
cat("Ordinary NB: theta", round(nb_ord$theta, 3), "\n")
if (fit$convergence != 0) stop("Truncated NB did not converge.")

# Cluster-robust sandwich: per-record scores by central differences, summed within NPI
# (the prescriber is the cluster because one prescriber contributes several agent-years)
eps <- 1e-5
scores <- sapply(seq_along(fit$par), function(k) {
  up <- fit$par; dn <- fit$par
  up[k] <- up[k] + eps; dn[k] <- dn[k] - eps
  (loglik_i(up) - loglik_i(dn)) / (2 * eps)
})
score_cl <- rowsum(scores, pv$Prscrbr_NPI)
G <- nrow(score_cl)
bread <- solve(fit$hessian)
meat <- crossprod(score_cl) * G / (G - 1)
vc_trunc <- bread %*% meat %*% bread
se_trunc <- sqrt(diag(vc_trunc))

vc_ord <- vcovCL(nb_ord, cluster = ~ Prscrbr_NPI)
se_ord <- sqrt(diag(vc_ord))

keep <- grepl("^specialty_group|^agent|^region", names(coef(nb_ord)))
irr <- data.frame(
  term = names(coef(nb_ord))[keep],
  irr_truncated = exp(fit$par[seq_along(coef(nb_ord))][keep]),
  lcl_truncated = exp(fit$par[seq_along(coef(nb_ord))][keep] - 1.96 * se_trunc[seq_along(coef(nb_ord))][keep]),
  ucl_truncated = exp(fit$par[seq_along(coef(nb_ord))][keep] + 1.96 * se_trunc[seq_along(coef(nb_ord))][keep]),
  irr_ordinary = exp(coef(nb_ord)[keep]),
  lcl_ordinary = exp(coef(nb_ord)[keep] - 1.96 * se_ord[keep]),
  ucl_ordinary = exp(coef(nb_ord)[keep] + 1.96 * se_ord[keep]))
write.csv(irr, file.path(out_dir, "intensity_models.csv"), row.names = FALSE)

# Complete results: every model term, including the intercept and calendar years
k <- length(coef(nb_ord))
b_trunc <- fit$par[seq_len(k)]
irr_full <- data.frame(
  term = names(coef(nb_ord)),
  irr_ordinary = exp(coef(nb_ord)),
  lcl_ordinary = exp(coef(nb_ord) - 1.96 * se_ord),
  ucl_ordinary = exp(coef(nb_ord) + 1.96 * se_ord),
  irr_truncated = exp(b_trunc),
  lcl_truncated = exp(b_trunc - 1.96 * se_trunc[seq_len(k)]),
  ucl_truncated = exp(b_trunc + 1.96 * se_trunc[seq_len(k)]),
  row.names = NULL)
write.csv(irr_full, file.path(out_dir, "intensity_models_full.csv"), row.names = FALSE)
cat("\nIncidence rate ratios for claims per prescriber-agent-year (reference: hem/onc physician, palbociclib, South):\n")
print(data.frame(term = irr$term, round(irr[, -1], 3)), row.names = FALSE)

# Diagnostic (a reason not to extrapolate, not a formal calibration test): the truncated model implies, for each observed record, the probability that a
# prescriber-agent-year with those covariates reaches the 11-claim threshold. Its average
# can be checked against the share of prescribers CMS counts in the Geography and Drug file
# that appear in the Provider and Drug file (04_suppression.R).
par_hat <- fit$par
mu_hat <- exp(drop(X %*% par_hat[-length(par_hat)]))
p_obs <- pnbinom(trunc_at - 1, size = exp(par_hat[length(par_hat)]), mu = mu_hat, lower.tail = FALSE)
cat("
Truncated NB: mean implied P(claims >= 11) among observed records:", round(mean(p_obs), 3),
    "; mean implied untruncated mean claims:", round(mean(mu_hat), 1), "
")
cat("Observed mean claims among records:", round(mean(y), 1), "
")
saveRDS(list(par = fit$par, vcov = vc_trunc, p_obs_mean = mean(p_obs),
             theta_trunc = exp(fit$par[length(fit$par)]), theta_ord = nb_ord$theta,
             loglik_trunc = -fit$value, loglik_ord = as.numeric(logLik(nb_ord)),
             n_records = nrow(pv), n_clusters = G, mean_mu_trunc = mean(mu_hat), mean_y = mean(y)),
        file.path(out_dir, "truncated_nb_fit.rds"))
cat("\nRecords:", nrow(pv), " prescribers (clusters):", G, "\n")
