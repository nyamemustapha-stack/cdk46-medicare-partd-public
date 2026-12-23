# CDK4/6 inhibitors in Medicare Part D, 2015–2024

Analysis code for:

> Prescriber data suppression and estimates of CDK4/6 inhibitor dispensing and spending in Medicare Part D. *Manuscript submitted for publication.*

The study describes national use and gross spending for palbociclib, ribociclib and abemaciclib in Medicare Part D, divides spending growth into fill volume, drug mix and cost per fill, describes state rates and prescriber specialty, and measures how much use the public prescriber-level file omits because CMS withholds prescriber-drug records with fewer than 11 claims.

## Data

All inputs are public. The repository does not contain them. The paper analysed three snapshots saved on 24 November 2026:

| Snapshot folder | Source | Retrieval script |
|---|---|---|
| `2026-11-24_041951` | CMS data API (data.cms.gov): Medicare Part D Prescribers by Geography and Drug and by Provider and Drug, data years 2015–2024 (records with generic name containing "ciclib"), and Medicare Part D Spending by Drug. The CMS catalog and a manifest of API URLs, row counts and MD5 checksums are saved with the files | `data_retrieval/01_download_cms_partd.R` |
| `enrollment_2026-11-24_051248` | CMS Medicare Monthly Enrollment, state rows, annual averages, 2015–2024 | `data_retrieval/02_download_enrollment.R` |
| `cpi_2026-11-24_051505` | BLS public API v1, CPI-U all items (CUUR0000SA0) and medical care (CUUR0000SAM), annual averages of the 12 monthly values | `data_retrieval/03_download_cpi.R` |

The retrieval scripts record the exact dataset identifiers of each release. A new download gets a new date-stamped folder and may differ from the paper if CMS or BLS has revised a release. To analyse a new download, put its folder names in `config.R`. The analysis checks every input file against the MD5 checksum recorded at download and stops on a mismatch.

## Running the analysis

Place the three snapshot folders in `data/raw/` (or point `CDK46_RAW_DIR` at their location) and run from the repository root:

```
Rscript run_all.R
```

Optional settings (or edit `config.R`):

```
CDK46_RAW_DIR=/path/to/snapshots
CDK46_OUTPUT_DIR=/path/to/new/output/folder
```

The run takes about 4 minutes and needs no internet. Outputs:

| Folder | Contents |
|---|---|
| `output/derived/` | national, state and prescriber analysis datasets and the cleaning log |
| `output/results/` | every result as CSV (unrounded), `results_for_text.txt` with each number cited in the paper, and `supplement/` |
| `output/tables/`, `output/figures/` | Tables 1 and 2, Figures 1 and 2, and Supplementary Figures 1 and 2 (PNG and PDF) |
| `output/logs/` | console output of each step and `session_info.txt` |

## Scripts

| Script | What it does | Paper |
|---|---|---|
| `R/00_setup.R` | pinned inputs, output folders, checksum check | |
| `R/01_clean.R` | agent definitions, ribociclib products combined, state grid and enrollment denominators, prescriber-agent-year records | Methods |
| `R/02_national.R` | national counts, cost per fill in 2024 dollars, shares, LMDI and counterfactual spending decompositions | Tables 1 and 2, Figure 2, Supplementary Figure 2 |
| `R/03_state_prescriber.R` | state rates, Gini with bootstrap, outliers, specialty shares, ordinary and truncated negative binomial models (summary and complete results) | State and prescriber results, Supplementary Table 3, Supplementary Figure 1 |
| `R/04_suppression.R` | share of national prescribers, claims, fills and cost visible in the prescriber file | Figure 1A, comparison of the two files |
| `R/05_tables_figures.R` | tables, figures, prescriber-file versus national shares | Tables 1 and 2, Figures 1 and 2, Supplementary Figures 1 and 2 |
| `R/06_results_for_text.R` | every number cited in the text | Results |
| `R/07_supplement.R` | comparison of the two files by drug and year, CPI sensitivity analysis, complete model results | Supplementary Tables 1 to 3 |
| `R/08_checks.R` | keys, denominators, nonnegative costs, shares summing to 1, sign convention, additive decomposition | |

## Analytic decisions

Each decision is explained in the code where it is made. In brief:

- **Units.** CMS standardized 30-day fills are the primary measure. Claims, fills and gross cost are additive across the two ribociclib products (tablets and the ribociclib/letrozole co-pack). Prescriber and beneficiary counts are not, because one person can appear under both products, so summed ribociclib counts are upper bounds. Gross cost excludes rebates and is expressed in nominal dollars or in 2024 dollars with CPI-U all items; medical-care CPI-U is a sensitivity analysis.
- **Suppression.** CMS withholds prescriber-product-years with fewer than 11 claims. The rule is applied to each product separately, and visible records are combined across ribociclib products only afterwards, so a prescriber's combined ribociclib record omits any product that fell below 11 claims.
- **States.** Numerators are Geography and Drug rows by prescriber location; denominators are Part D enrollment by beneficiary residence. 73 state-agent-years after launch have no row because CMS withholds state rows with 0 to 10 claims; they are set to 0. The bootstrap for the Gini coefficient resamples the 51 jurisdictions (seed 20261124) and describes sensitivity to their composition.
- **Prescriber model.** The truncated negative binomial model was planned as primary. It implied that 4.8% of observed prescriber-agent-year profiles would reach 11 claims, against 39.4% national prescriber-product-year coverage. The two numbers have different units, so this is a reason not to extrapolate rather than a formal test; the ordinary model, with clustered standard errors by prescriber, describes released records and is reported as primary.
- **Spending decomposition.** LMDI-I, chained annually from 2018 (the first full year with all three drugs); the volume, mix and cost-per-fill components add exactly to the change.

## Software

Tested with R 4.5.2 on Windows 11 with MASS 7.3.66, sandwich 3.1.3, ggplot2 4.0.3, patchwork 1.3.2, ggrepel 0.9.8, flextable 0.10.1, officer 0.7.6, digest 0.6.39, jsonlite 2.0.0 and curl 8.0.0 (the last two for retrieval only). Figures use the Arial font. `output/logs/session_info.txt` records the full session of the tested run.

## Citation and licence

Citation details and a licence will be added when the repository is released.
