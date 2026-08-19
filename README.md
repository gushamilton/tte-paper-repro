# TTE paper reproducibility pack

Purpose: reproduce every analysis figure, main table, supplementary table and
registered numerical claim in the final TTE benchmarking paper from one
validated 106-pair input.

The repository deliberately does **not** rebuild the Word manuscript. Figures
and tables are standalone, inspectable deliverables. Main-figure numbering is
fixed here as Figures 1–5: the former folded Bland–Altman Figure 4 is omitted
from the paper, the probability workflow becomes Figure 4, and the probability
strip plot becomes Figure 5. The folded display remains a diagnostic only.

## Inputs

- `data/derived/analysis_input_106_pairs.csv`: canonical analysis table.
- `data/reference/benefit_direction_map.csv`: explicit outcome orientation.
- `data/reference/bmj_corrected_table_b_published_values.csv`: values at the
  precision published in the corrected BMJ appendix, used only for validation.
- `data/reference/trial_design_targets_adjudicated.csv` and
  `data/reference/trial_target_family_links.csv`: adjudicated target/margin
  references used only for ST3 and Supplementary Figure S1.

Read `data/PROVENANCE.md` before redistributing any input. The preliminary
author-shared source and publisher PDFs are intentionally excluded.

## How to run

R package versions are pinned in `renv.lock`; restore them with
`renv::restore()` before rebuilding. Node and `@oai/artifact-tool` versions are
pinned in `package.json`; the latter is a private Codex workspace dependency,
so the workspace dependency runtime must be available rather than fetched from
the public npm registry. `make node-check` verifies the resolved runtime before
building the workbook.
From the repository root:

```sh
make all
```

Individual scripts under `scripts/figures/` and `scripts/tables/` each create
one obvious paper deliverable. Every script resolves the repository root from
its own path, so it can be called from any working directory.

## Outputs

- `results/figures/`: main Figures 1–5 (`.png` and `.pdf`).
- `results/supplementary/`: Supplementary Figures S1–S6 and the single
  `Supplementary_Tables_ST1-ST5.xlsx` workbook with sheets ST1–ST5.
- `results/workbook_sources/`: stable, flat ST1–ST5 CSV inputs consumed by the
  workbook builder; each row includes `record_type`, `source`, and `note`.
- `results/tables/`: main Tables 1–2 as CSV.
- `results/data/`: analysis-ready probabilities, numerical summaries and the
  machine-readable metric registry used for verification.
- `results/diagnostics/`: folded Bland–Altman and other non-paper diagnostics.
- `references/zotero_citation_manifest.csv`: ordered live-Word citation numbers,
  Zotero item keys and identifiers used in the final manuscript copy.

The five workbook sheets consolidate the manuscript's earlier S1–S8 tables:

1. ST1: pair-level practical null, directional and all-pair findings.
2. ST2: reverse conditioning, close emulations and unregularised sensitivities.
3. ST3: trial targets/margins and exact-endpoint sensitivity.
4. ST4: van Zwet mixture specification and graded prior sensitivity.
5. ST5: 2×2 regularisation diagnostic, explicitly labelled estimand-changing.

## Verification

```sh
make verify
```

This validates corrected-data provenance, rebuilds every deliverable (including
the combined Excel workbook), checks
all values in `config/paper_claims.csv`, verifies the corrected study-level
clustering (49 source studies, not 106 pair identifiers), checks Excel sheet
contracts, and writes `results/verification_report.txt`. A non-zero exit status
means the pack must not be used for the manuscript.

`make deliver-workbook` explicitly copies the verified workbook to
`../outputs/final_submission`. Normal builds and `make verify` write only inside
this repository.
