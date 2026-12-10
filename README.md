# Empirically calibrated confidence intervals for target trial emulations

Code and data for: *Empirically calibrated confidence intervals for target trial emulations: meta-epidemiological meta-regression of 106 emulation-trial pairs* (Woolf, Deas, Arnold, Hartwig, Davey Smith, Hamilton).

Every figure, table and number in the paper and supplement can be reproduced from the files in `data/` with:

```r
source("run_all.R")   # run from the repository folder; takes about 15 seconds
```

Requires R (4.6) with `ggplot2`, `patchwork` and `metafor`. Outputs are written to `output/`, and each script also writes a short text file of the numbers it produces.

## Data (`data/`)

| File | Contents |
|---|---|
| `pairs_106.csv` | The 106 emulation-trial pairs from the systematic review (Wang et al, BMJ 2026; corrected dataset): RCT and TTE estimates with 95% CIs |
| `pairs_new_26.csv` | The 26 new pairs (locked validation set, published 1 October 2025 to 21 October 2026), including search source (`how_found`) and pre-October 2025 abstract/preprint disclosure flag (`prior_disclosure_pre_oct2025`) |
| `cochrane_rcts.csv` | One dichotomous efficacy estimate (log ratio and SE) for each of 27,468 RCTs in the Cochrane Database, from the dataset of Schwab, Kreiliger and Held |
| `review_adjudication_log.csv`, `review_rules.csv`, `review_verification_comparison.csv` | Reviewers' decisions for the new pairs, the rules used to resolve disagreements, and the blind re-extraction check |
| `search_flow.csv` | Record counts for the flow diagram |

`benefit_direction` is −1 when a ratio below 1 indicates benefit. All analyses use log ratios oriented so that values below 0 favour the first-listed treatment; SEs are calculated from the 95% CIs. `data-raw/make_data.R` shows how these files were made from the source datasets.

## Outputs

| Output | Script |
|---|---|
| Results: pairs, agreement, meta-regression, calibrated intervals, leave-one-study-out validation; **table S3** | `R/01_model.R` |
| Distribution of true effects in Cochrane trials (box 1, supplementary methods) | `R/02_cochrane_prior.R` |
| **Figure 1**, **figure 2**, **figure 3**, **box 1 figure**, **table 2** | `R/03_main_figures_tables.R` |
| Validation in the 26 new pairs (including sensitivity analyses); **figure S4** | `R/04_validation.R` |
| Supplementary note 1 and **figure S1**; relation between TTE and RCT estimates and **figure S3**; **table S4** | `R/05_supplement.R` |
| **Figure S2** (flow diagram) | `R/07_flow_figure.R` |
| Sensitivity analysis with proportional error only (τ = 0); **table S5** | `R/08_proportional_only.R` |

Table 1 (benchmarking metrics) and table S1 are descriptive and involve no calculation. Table S2 lists the search strategies.

`R/functions.R` holds the shared code: the meta-regression likelihood, calibration, agreement and the distribution of true effects.

## The model in brief

For pair *i*, the RCT log ratio is the true effect plus sampling error, and the TTE log ratio is the true effect plus sampling error plus additional error, *b<sub>i</sub>* ~ N(0, τ² + λ²SE²). The additional error has a constant part (τ) and a part proportional to the TTE's reported SE (λ). True effects are normally distributed across pairs. The calibrated standard error of a TTE is

  √((1 + λ²) × SE² + τ²),  with τ = 0.092 and λ = 1.90 estimated in the 106 pairs,

and its calibrated 95% confidence interval is the estimate ± 1.96 calibrated SEs on the log scale.

## Earlier versions and archived analyses

The simulation study from an earlier draft (dropped from the paper and supplement) is archived in `archive/simulation/`. The code for earlier versions of the analysis is kept under the git tag `archive-2026-08`.

## Licence

MIT (code). The pair-level data are derived from published studies; the Cochrane data are from Schwab, Kreiliger and Held.
