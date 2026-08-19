# Project instructions

- Read `README.md` and `data/PROVENANCE.md` before working.
- Treat files under `data/` as immutable provenance-controlled inputs.
- Do not copy the author-shared preliminary dataset or publisher PDFs here.
- Keep reusable analysis code in `R/`; keep paper-output entry points thin and
  one-per-deliverable under `scripts/figures/` and `scripts/tables/`.
- Generated work belongs under `results/`; scratch work belongs under `.local/`.
- Main command: `make all`.
- Verification command: `make verify`.
- The meta-analysis must cluster on `source_study_id` (49 levels) and `pair_id`
  (106 levels). Never substitute the legacy processed `study_id`, which was a
  duplicated pair identifier.
- Main figures are numbered 1–5. The folded Bland–Altman plot is diagnostic,
  not a numbered paper figure.
- ST5 regularisation of TTE estimates is diagnostic only because it changes the
  selected estimand under an unestablished cross-design prior.
- Do not create or push a GitHub repository without Fergus's explicit approval.
