# How much CDK4/6 inhibitor use does prescriber-level suppression hide? (Aim D)
#
# The Geography and Drug file reports national totals of claims, 30-day fills, cost and the
# number of prescribers for each drug, including prescribers below the 11-claim reporting
# threshold. The Provider and Drug file lists only prescriber-drug records with 11 or more
# claims. Comparing the two, product by product (the level at which CMS applies the
# threshold), gives the share of prescribers, claims, fills and cost that a prescriber-level
# analysis cannot see.
#
# This also provides an external check on the truncated NB model in 04_state_prescriber.R:
# that model implies a share of prescriber-agent-years reaching 11 claims, which can be
# compared with the observed share of prescribers that appear in the Provider file.
#
# Units differ between the two numbers compared at the end: the model probability is averaged
# over the covariates of released records, whereas the observed coverage counts prescriber-
# product-years nationally (the covariates of withheld records are unknown).

if (!exists("derived_dir")) source("R/00_setup.R")
out_dir <- res_dir
num <- function(x) as.numeric(ifelse(x == "", NA, x))
agent_of <- function(g) ifelse(g == "Palbociclib", "Palbociclib",
                        ifelse(grepl("^Ribociclib", g), "Ribociclib",
                        ifelse(g == "Abemaciclib", "Abemaciclib", NA)))

rows <- list()
for (y in years) {
  g <- read.csv(file.path(cdk_dir, sprintf("geography_%d.csv", y)), colClasses = "character")
  g <- g[g$Prscrbr_Geo_Lvl == "National" & !is.na(agent_of(g$Gnrc_Name)), ]
  p <- read.csv(file.path(cdk_dir, sprintf("provider_%d.csv", y)), colClasses = "character")
  for (prod in g$Gnrc_Name) {
    gp <- g[g$Gnrc_Name == prod, ]
    pp <- p[p$Gnrc_Name == prod, ]
    rows[[length(rows) + 1]] <- data.frame(
      year = y, product = prod, agent = agent_of(prod),
      prescribers_total = num(gp$Tot_Prscrbrs), prescribers_observed = length(unique(pp$Prscrbr_NPI)),
      claims_total = num(gp$Tot_Clms), claims_observed = sum(num(pp$Tot_Clms)),
      fills_total = num(gp$Tot_30day_Fills), fills_observed = sum(num(pp$Tot_30day_Fills)),
      cost_total = num(gp$Tot_Drug_Cst), cost_observed = sum(num(pp$Tot_Drug_Cst)))
  }
}
sup <- do.call(rbind, rows)

# Agent level (ribociclib products added; prescriber counts summed across products are an
# upper bound for distinct prescribers, so prescriber shares are reported by product too).
agent_sup <- aggregate(sup[, c("prescribers_total", "prescribers_observed", "claims_total", "claims_observed",
                               "fills_total", "fills_observed", "cost_total", "cost_observed")],
                       by = sup[c("year", "agent")], FUN = sum)
for (d in c("sup", "agent_sup")) {
  x <- get(d)
  x$pct_prescribers_observed <- 100 * x$prescribers_observed / x$prescribers_total
  x$pct_claims_observed <- 100 * x$claims_observed / x$claims_total
  x$pct_fills_observed <- 100 * x$fills_observed / x$fills_total
  x$pct_cost_observed <- 100 * x$cost_observed / x$cost_total
  assign(d, x)
}
stopifnot(all(sup$claims_observed <= sup$claims_total), all(sup$prescribers_observed <= sup$prescribers_total))

write.csv(sup, file.path(out_dir, "suppression_by_product.csv"), row.names = FALSE)
write.csv(agent_sup, file.path(out_dir, "suppression_by_agent.csv"), row.names = FALSE)

cat("Percent of national totals visible in the Provider and Drug file:\n")
print(agent_sup[order(agent_sup$agent, agent_sup$year),
                c("year", "agent", "prescribers_total", "prescribers_observed",
                  "pct_prescribers_observed", "pct_claims_observed", "pct_fills_observed", "pct_cost_observed")],
      row.names = FALSE, digits = 3)

overall <- colSums(agent_sup[, c("prescribers_total", "prescribers_observed", "claims_total", "claims_observed",
                                  "fills_total", "fills_observed", "cost_total", "cost_observed")])
cat(sprintf("\nAll years and agents: prescriber-agent-years observed %.1f%%; claims %.1f%%; fills %.1f%%; cost %.1f%%\n",
            100 * overall["prescribers_observed"] / overall["prescribers_total"],
            100 * overall["claims_observed"] / overall["claims_total"],
            100 * overall["fills_observed"] / overall["fills_total"],
            100 * overall["cost_observed"] / overall["cost_total"]))

# Hidden claims per hidden prescriber: the average volume of the prescribers CMS withholds,
# which must lie between 1 and 10 if the threshold is applied as documented.
agent_sup$hidden_claims_per_hidden_prescriber <-
  (agent_sup$claims_total - agent_sup$claims_observed) / (agent_sup$prescribers_total - agent_sup$prescribers_observed)
cat("\nHidden claims per hidden prescriber (should be between 1 and 10):\n")
print(range(agent_sup$hidden_claims_per_hidden_prescriber, na.rm = TRUE))

# External check of the truncated NB model
tnb <- readRDS(file.path(out_dir, "truncated_nb_fit.rds"))
cat(sprintf("\nTruncated NB implied P(>= 11 claims): %.3f; observed share of prescribers above threshold: %.3f\n",
            tnb$p_obs_mean, overall["prescribers_observed"] / overall["prescribers_total"]))
