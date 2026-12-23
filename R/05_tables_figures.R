# Publication tables and figures for the CDK4/6 inhibitor Part D study.
#
# Inputs: <output>/results/*.csv from steps 02 to 04
# Outputs: <output>/figures/ (PNG at 600 dpi and PDF), <output>/tables/ (Word tables and CSV copies),
#          <output>/results/share_bias_prescriber_file.csv
#
# Figure conventions: one fixed colour per agent everywhere (palbociclib blue #2a78d6,
# ribociclib orange #eb6834, abemaciclib aqua #1baf7a; palette checked with the dataviz
# validator, which passed CVD and normal-vision separation, with a contrast warning for aqua
# that is met by direct labels and distinct line types/markers). Arial, thin marks, light
# grid, direct labels instead of legends where there are three series.
#
# Milestone markers on Figure 1 are FDA approval and journal publication dates (see the
# Figure 1 legend in the paper for sources); they are not dates on which clinicians learned a result.
# A calendar year y spans [y - 0.5, y + 0.5] on the x axis, so an event in month m of
# year y is drawn at y - 0.5 + (m - 0.5) / 12.
#

library(ggplot2)
library(patchwork)
library(ggrepel)
library(flextable)
library(officer)

if (!exists("derived_dir")) source("R/00_setup.R")
in_dir <- res_dir

agents <- c("Palbociclib", "Ribociclib", "Abemaciclib")
agent_col <- c(Palbociclib = "#2a78d6", Ribociclib = "#eb6834", Abemaciclib = "#1baf7a")
agent_lty <- c(Palbociclib = "solid", Ribociclib = "longdash", Abemaciclib = "dotdash")
agent_shp <- c(Palbociclib = 16, Ribociclib = 17, Abemaciclib = 15)
ink <- "#333333"; ink2 <- "#6b6b6b"; grid_col <- "#e6e6e3"

theme_pub <- theme_minimal(base_family = "Arial", base_size = 9) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = grid_col, linewidth = 0.3),
        axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink),
        plot.title = element_text(face = "bold", colour = ink, size = 9.5),
        plot.subtitle = element_text(colour = ink2, size = 8.5),
        legend.position = "none", plot.margin = margin(6, 10, 6, 6))
save_fig <- function(p, name, w, h) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = w, height = h, dpi = 600, bg = "white")
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p, width = w, height = h, device = cairo_pdf, bg = "white")
}

nat <- read.csv(file.path(in_dir, "national_agent_year_table.csv"))
nat$agent <- factor(nat$agent, levels = agents)


# ---- Figure 1: agent share of class 30-day fills, with evidence milestones ----

# Calendar-time x axis: tick y marks 1 January of year y; each annual total is drawn at
# mid-year (y + 0.5); an event in month m of year y is drawn at y + (m - 0.5) / 12.
ev <- data.frame(
  n = 1:6,
  x = c(2017 + 2.5 / 12, 2017 + 8.5 / 12, 2019 + 6.5 / 12, 2021 + 9.5 / 12, 2022 + 2.5 / 12, 2024 + 8.5 / 12))
ev_caption <- paste(
  "Milestones: (1) ribociclib approved, March 2017; (2) abemaciclib approved, September 2017;",
  "(3) first overall survival benefits reported for ribociclib (MONALEESA-7, 2019; MONALEESA-3, 2020) and abemaciclib (MONARCH 2, 2020);",
  "(4) abemaciclib approved for high-risk early breast cancer, October 2021; (5) MONALEESA-2 overall survival published, March 2022;",
  "(6) ribociclib approved for early breast cancer, September 2024. Annual totals are plotted at mid-year.")

share <- nat[, c("year", "agent", "share_fills")]
# Ribociclib and abemaciclib entered the market in 2017. Give them a zero share in the earlier
# years so the stacked areas are drawn over every year and sum to 100% throughout.
all_years <- expand.grid(year = sort(unique(share$year)), agent = agents, stringsAsFactors = FALSE)
share <- merge(all_years, share, by = c("year", "agent"), all.x = TRUE)
share$share_fills[is.na(share$share_fills)] <- 0
share <- share[order(share$year, match(share$agent, agents)), ]
share$x <- share$year + 0.5
share$agent <- factor(share$agent, levels = rev(agents))   # palbociclib at the bottom of the stack
s24 <- share[share$year == 2024, ]
s24 <- s24[match(agents, s24$agent), ]
end_lab <- data.frame(agent = s24$agent,
                      ymid = c(s24$share_fills[1] / 2,
                               s24$share_fills[1] + s24$share_fills[2] / 2,
                               s24$share_fills[1] + s24$share_fills[2] + s24$share_fills[3] / 2),
                      text = sprintf("%s %.0f%%", s24$agent, 100 * s24$share_fills))

f1 <- ggplot(share, aes(x, share_fills, fill = agent)) +
  geom_area(colour = "white", linewidth = 0.5, position = "stack") +
  geom_vline(data = ev, aes(xintercept = x), colour = ink, linewidth = 0.3, linetype = "dashed", alpha = 0.7) +
  geom_point(data = ev, aes(x = x, y = 1.045), inherit.aes = FALSE, shape = 21, size = 4.2,
             fill = "white", colour = ink, stroke = 0.4) +
  geom_text(data = ev, aes(x = x, y = 1.045, label = n), inherit.aes = FALSE, family = "Arial",
            size = 2.4, colour = ink) +
  geom_text(data = end_lab, aes(x = 2024.9, y = ymid, label = text), inherit.aes = FALSE,
            hjust = 0, family = "Arial", size = 2.7, colour = ink) +
  scale_fill_manual(values = agent_col) +
  scale_x_continuous(breaks = 2015:2025, limits = c(2015, 2026.6), expand = c(0, 0)) +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%"), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, 1), clip = "off") +
  labs(x = NULL, y = "Share of CDK4/6 inhibitor 30-day fills",
       title = "Figure 1. Share of Medicare Part D CDK4/6 inhibitor use by agent, 2015-2024",
       subtitle = "Standardized 30-day fills. Numbered markers: regulatory and evidence milestones (see note)
",
       caption = paste(strwrap(ev_caption, 128), collapse = "
")) +
  theme_pub + theme(panel.grid.major.y = element_blank(),
                    plot.caption = element_text(family = "Arial", size = 7, colour = ink2, hjust = 0))
# JAMA Network Open: figure titles and notes go in the manuscript legends, not in the image
f1 <- f1 + labs(title = NULL, subtitle = NULL, caption = NULL) +
  theme(plot.margin = margin(t = 26, r = 6, b = 4, l = 4))   # room for the milestone markers above the panel
save_fig(f1, "Figure2_market_share", 7.2, 4.6)


# ---- Figure 2: volume and real cost per fill by agent ----

f2a <- ggplot(nat, aes(year, Tot_30day_Fills / 1000, colour = agent, linetype = agent, shape = agent)) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  geom_text_repel(data = nat[nat$year == 2024, ], aes(label = agent), family = "Arial", size = 2.7,
                  nudge_x = 0.6, hjust = 0, direction = "y", segment.colour = NA) +
  scale_colour_manual(values = agent_col) + scale_linetype_manual(values = agent_lty) +
  scale_shape_manual(values = agent_shp) +
  scale_x_continuous(breaks = seq(2015, 2024, 3), limits = c(2015, 2026.6)) +
  labs(x = NULL, y = "30-day fills (thousands)", title = "A. Standardized 30-day fills") + theme_pub

f2b <- ggplot(nat[nat$Tot_30day_Fills > 0 & !(nat$year == 2017 & nat$agent != "Palbociclib"), ],
              aes(year, cost_per_fill_real / 1000, colour = agent, linetype = agent, shape = agent)) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  scale_colour_manual(values = agent_col) + scale_linetype_manual(values = agent_lty) +
  scale_shape_manual(values = agent_shp) +
  scale_x_continuous(breaks = seq(2015, 2024, 3), limits = c(2015, 2024.4)) +
  labs(x = NULL, y = "Gross cost per 30-day fill\n(thousands of 2024 US$)",
       title = "B. Real gross cost per 30-day fill") + theme_pub
f2 <- (f2a | f2b)   # titles and notes are in the manuscript legends
save_fig(f2, "SupplementaryFigure2_fills_and_cost_per_fill", 7.2, 3.4)


# ---- Figure 3: state rates, 2019 and 2024 (dot plot; easier to read than a choropleth) ----

sr <- read.csv(file.path(in_dir, "state_rates.csv"))
cls <- unique(sr[sr$year %in% c(2019, 2024), c("year", "state", "fills_per_1000_class")])
w <- reshape(cls, idvar = "state", timevar = "year", direction = "wide")
w <- w[order(w$fills_per_1000_class.2024), ]
w$state <- factor(w$state, levels = w$state)
f3 <- ggplot(w) +
  geom_segment(aes(x = fills_per_1000_class.2019, xend = fills_per_1000_class.2024, y = state, yend = state),
               colour = grid_col, linewidth = 0.6) +
  geom_point(aes(fills_per_1000_class.2019, state), colour = "#9ec5f4", size = 1.6) +
  geom_point(aes(fills_per_1000_class.2024, state), colour = "#184f95", size = 1.6) +
  annotate("text", x = max(w$fills_per_1000_class.2024) * 0.98, y = 3, label = "2024", colour = "#184f95",
           family = "Arial", size = 2.8, hjust = 1) +
  annotate("text", x = max(w$fills_per_1000_class.2024) * 0.98, y = 5, label = "2019", colour = "#6da7ec",
           family = "Arial", size = 2.8, hjust = 1) +
  labs(x = "CDK4/6 inhibitor 30-day fills per 1,000 Part D enrollees", y = NULL,
       title = "Supplementary Figure 1. State rates of CDK4/6 inhibitor use in Medicare Part D, 2019 and 2024") +
  theme_pub + theme(axis.text.y = element_text(size = 6.3), panel.grid.major.y = element_blank(),
                    panel.grid.major.x = element_line(colour = grid_col, linewidth = 0.3))
f3 <- f3 + labs(title = NULL)   # title is in the supplement heading
save_fig(f3, "SupplementaryFigure1_state_rates", 6.0, 7.6)


# ---- Figure 4: what the prescriber-level file shows versus the complete totals ----

sup <- read.csv(file.path(in_dir, "suppression_by_agent.csv"))
sup <- sup[sup$year >= 2018, ]
sup$agent <- factor(sup$agent, levels = agents)
f4a <- ggplot(sup, aes(year, pct_claims_observed / 100, colour = agent, linetype = agent, shape = agent)) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  geom_text_repel(data = sup[sup$year == 2024, ], aes(label = agent), family = "Arial", size = 2.7,
                  nudge_x = 0.35, hjust = 0, direction = "y", segment.colour = NA) +
  scale_colour_manual(values = agent_col) + scale_linetype_manual(values = agent_lty) +
  scale_shape_manual(values = agent_shp) +
  scale_x_continuous(breaks = 2018:2024, limits = c(2018, 2025.7)) +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%"), limits = c(0, 1)) +
  labs(x = NULL, y = "Claims visible in prescriber-level file", title = "A. Share of national claims visible") + theme_pub

# Agent shares computed from the prescriber-level file versus the complete national file.
# diff_pp = prescriber-file share minus national share: positive values mean the prescriber
# file overstates the agent's share.
obs_share <- do.call(rbind, lapply(split(sup, sup$year), function(d)
  data.frame(year = d$year, agent = d$agent,
             share_complete = d$fills_total / sum(d$fills_total),
             share_prescriber_file = d$fills_observed / sum(d$fills_observed))))
obs_share$diff_pp <- 100 * (obs_share$share_prescriber_file - obs_share$share_complete)
write.csv(obs_share, file.path(in_dir, "share_bias_prescriber_file.csv"), row.names = FALSE)
f4b <- ggplot(obs_share, aes(year, diff_pp, colour = agent, linetype = agent, shape = agent)) +
  geom_hline(yintercept = 0, colour = ink2, linewidth = 0.3) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  scale_colour_manual(values = agent_col) + scale_linetype_manual(values = agent_lty) +
  scale_shape_manual(values = agent_shp) +
  scale_x_continuous(breaks = 2018:2024) +
  labs(x = NULL, y = "Percentage points", title = "B. Error in agent share if computed\nfrom the prescriber-level file") + theme_pub
f4 <- (f4a | f4b)   # titles and notes are in the manuscript legends
save_fig(f4, "Figure1_suppression", 7.2, 3.4)


# ---- Tables (Word) ----

fmt_n <- function(x) formatC(round(x), big.mark = ",", format = "d")
fmt_m <- function(x) formatC(x / 1e6, big.mark = ",", format = "f", digits = 1)
sel_years <- c(2015, 2018, 2021, 2024)
t1 <- nat[nat$year %in% sel_years, ]
cls <- aggregate(cbind(Tot_Clms, Tot_30day_Fills, cost_real) ~ year, data = nat[nat$year %in% sel_years, ], FUN = sum)
t1_tab <- rbind(
  data.frame(Year = t1$year, Agent = as.character(t1$agent),
             Prescribers = fmt_n(t1$Tot_Prscrbrs),
             Beneficiaries = ifelse(t1$counts_summed_over_products, paste0(fmt_n(t1$Tot_Benes), "*"), fmt_n(t1$Tot_Benes)),
             Claims = fmt_n(t1$Tot_Clms), `30-day fills` = fmt_n(t1$Tot_30day_Fills),
             `Gross cost, 2024 US$ millions` = fmt_m(t1$cost_real),
             `Cost per 30-day fill, 2024 US$` = fmt_n(t1$cost_per_fill_real),
             `Share of fills, %` = sprintf("%.1f", 100 * t1$share_fills), check.names = FALSE),
  data.frame(Year = cls$year, Agent = "All CDK4/6 inhibitors", Prescribers = "", Beneficiaries = "",
             Claims = fmt_n(cls$Tot_Clms), `30-day fills` = fmt_n(cls$Tot_30day_Fills),
             `Gross cost, 2024 US$ millions` = fmt_m(cls$cost_real),
             `Cost per 30-day fill, 2024 US$` = fmt_n(cls$cost_real / cls$Tot_30day_Fills),
             `Share of fills, %` = "100.0", check.names = FALSE))
t1_tab <- t1_tab[t1_tab$Claims != "0", ]
t1_tab <- t1_tab[order(t1_tab$Year, match(t1_tab$Agent, c(agents, "All CDK4/6 inhibitors"))), ]

dec <- read.csv(file.path(in_dir, "decomposition_lmdi.csv"))
dec <- dec[dec$period %in% c("2018-2021", "2021-2024", "2018-2024", "2018-2023"), ]
dec$period <- factor(dec$period, levels = c("2018-2021", "2021-2024", "2018-2024", "2018-2023"))
dec <- dec[order(dec$period), ]
t2_tab <- data.frame(Period = as.character(dec$period),
                     `Change in gross cost` = fmt_m(dec$change),
                     `Volume (total fills)` = sprintf("%s (%.1f%%)", fmt_m(dec$volume), 100 * dec$volume / dec$change),
                     `Agent mix` = sprintf("%s (%.1f%%)", fmt_m(dec$mix), 100 * dec$mix / dec$change),
                     `Cost per fill` = sprintf("%s (%.1f%%)", fmt_m(dec$price), 100 * dec$price / dec$change),
                     check.names = FALSE)

# CSV copies of the formatted tables
write.csv(t1_tab, file.path(tab_dir, "Table1.csv"), row.names = FALSE)
write.csv(t2_tab, file.path(tab_dir, "Table2.csv"), row.names = FALSE)

ft <- function(df, caption, note) {
  flextable(df) |> font(fontname = "Arial", part = "all") |> fontsize(size = 8, part = "all") |>
    bold(part = "header") |> set_caption(caption) |> add_footer_lines(note) |>
    fontsize(size = 7, part = "footer") |> autofit() |> theme_booktabs()
}
doc <- read_docx()
doc <- body_add_flextable(doc, ft(t1_tab,
  "Table 1. CDK4/6 inhibitor use and gross cost in Medicare Part D, selected years",
  paste("Source: CMS Medicare Part D Prescribers by Geography and Drug, national rows. Gross cost includes Medicare, plan and",
        "beneficiary payments and excludes manufacturer rebates; deflated to 2024 dollars with CPI-U (all items).",
        "*Ribociclib tablets and ribociclib/letrozole co-pack summed; beneficiary and prescriber counts may double count.")))
doc <- body_add_par(doc, "")
doc <- body_add_flextable(doc, ft(t2_tab,
  "Table 2. Decomposition of the change in real gross CDK4/6 inhibitor spending, 2024 US$ millions",
  paste("Logarithmic mean Divisia index (LMDI-I), chained annually; components sum exactly to the change.",
        "Volume = total class 30-day fills; agent mix = shifts in agent shares; cost per fill = real gross cost per 30-day fill.",
        "2018-2023 excludes 2024, the first year of the Part D catastrophic-phase change.")))
print(doc, target = file.path(tab_dir, "CDK46_PartD_tables.docx"))
cat("Saved figures to", fig_dir, "and tables to", tab_dir, "\n")
print(obs_share[obs_share$year %in% c(2018, 2021, 2024), ], row.names = FALSE, digits = 3)
