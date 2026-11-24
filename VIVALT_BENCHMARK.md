# Vivalt 2026 mixed-model benchmark

This branch adds a leakage-safe statistical comparator for Eva Vivalt's *Can Artificial Intelligence Forecast Treatment Effects in Economics?*

## Why

The headline paper compares LLM forecasts principally with predicting zero and with the leave-one-paper-out unconditional mean. The relevant statistical question is stronger: how well does a hierarchical model predict a **completely unseen paper** when it can use only structure known before the result?

The script `R/09_vivalt_benchmark.R` implements that test.

## Model and validation

For each held-out paper it fits a cross-classified mixed model to all other papers,

```
effect ~ 1 + (1 | paper) + (1 | intervention) + (1 | outcome)
```

using whichever intervention/outcome grouping columns are present. The held-out paper is never used in fitting. Its paper random effect is therefore zero at prediction time; intervention/outcome BLUPs transfer only when categories recur across papers. Optional pre-result covariates can be added with `VIVALT_FIXED_COLS`.

The evaluation reproduces Vivalt's headline weighting: square errors within each paper, then give each paper equal weight.

It reports:
- always-zero benchmark;
- leave-one-paper-out mean;
- leave-one-paper-out mixed model;
- Astra, if an Astra forecast column is present;
- paired paper-level MSE differences.

## Run

Place the replication extract at:

```
data/vivalt_replication.csv
```

then:

```bash
Rscript R/09_vivalt_benchmark.R
```

or:

```bash
Rscript R/09_vivalt_benchmark.R --data=/path/to/file.csv
```

The script auto-detects common column names. Overrides:

```bash
VIVALT_PAPER_COL=paper_id \
VIVALT_EFFECT_COL=standardized_effect \
VIVALT_INTERVENTION_COL=intervention_group \
VIVALT_OUTCOME_COL=outcome_group \
VIVALT_ASTRA_COL=astra_forecast \
Rscript R/09_vivalt_benchmark.R --data=/path/to/file.csv
```

Optional forecast-time covariates:

```bash
VIVALT_FIXED_COLS="followup_group,outcome_type" Rscript R/09_vivalt_benchmark.R
```

Do **not** include information only observable after results exist (reported SEs, p-values, significance, etc.) as predictors.

## Current blocker

Vivalt's paper states that a replication package preserves the source documents, extracted questions/results, matching decisions and forecasts, but as of 24 November 2026 a public package URL is not discoverable from the paper, author site, GitHub/OSF/Zenodo searches, or indexed discussion. Consequently this branch deliberately contains no fabricated/reconstructed outcome data.

Once the replication CSV is available, this analysis can be run without changing the validation logic.
