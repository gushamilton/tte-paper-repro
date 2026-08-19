# Corrected BMJ data provenance

The canonical analysis input contains 106 target-trial-emulation–randomised-controlled-trial pairs. It was derived mechanically from the 106-pair dataset shared by the review authors on 7 June 2026. That source file was labelled preliminary and is deliberately not included in this repository.

After the formal BMJ correction was published on 22 July 2026, the six published numeric fields for every pair—RCT point estimate and lower and upper 95% confidence limits, and TTE point estimate and lower and upper 95% confidence limits—were checked against replacement Supplementary Table B. All 636 values matched at the two-decimal precision published by BMJ. The corrected dataset contains 62 close emulations; RESONATE-2 was absent.

The public BMJ replacement is a PDF appendix rather than a machine-readable, unrounded dataset. The publisher PDF is not redistributed here. `data/reference/bmj_corrected_table_b_published_values.csv` contains only the six published numeric fields transcribed from corrected Table B for deterministic validation. The full analytical dataset remains available from the original authors on reasonable request under the article's data-sharing statement.

The benefit orientation is explicit in `data/reference/benefit_direction_map.csv`: `1` means a higher ratio favours treatment and `-1` means a lower ratio favours treatment. The canonical table repeats these fields for convenient downstream use, and the validator requires the two representations to agree exactly.

Run `Rscript scripts/01_validate_data.R` from any directory. It verifies file checksums, schema, 106 unique sequential pair identifiers, 49 source-study clusters, 62 close emulations, absence of RESONATE-2, valid positive confidence intervals, the orientation map, and all 636 published numeric cells.

## Separate trial-design target audit

`data/reference/trial_design_targets_adjudicated.csv` and `data/reference/trial_target_family_links.csv` are separate, manually adjudicated reference inputs for Supplementary Table ST3 and Figure S1. They are not part of the corrected BMJ 106-pair extraction source. The target table contains 73 trial-level design thresholds recovered from primary trial reports, protocols, or supplements; each row retains its source URL, source location, conversion status, evidence confidence, and adjudication notes. The family-link table conservatively maps all 106 pair IDs and 103 raw trial labels to 82 index-trial families.

The repository copies use LF line endings, so their checksums differ from the CRLF-formatted upstream working files. Both upstream and repository-copy SHA-256 values are recorded in `config/data_sources.yml`. No standalone licence accompanied these locally adjudicated files; they should remain project-internal until redistribution rights are reviewed. Linked source publications retain their own terms.

## Suggested manuscript wording

> Analyses used the 106-pair extraction dataset shared by the review authors on 7 June 2026 and subsequently validated against the replacement supplementary appendix published with the formal BMJ correction on 22 July 2026. All 106 pair identifiers and all six published RCT and TTE point-estimate and 95% confidence-limit fields matched the corrected appendix at published precision, and the dataset contained the corrected total of 62 close emulations. RESONATE-2 was absent from the corrected source. We therefore used the author-shared values directly and did not apply earlier post hoc manual correction rules. Published estimates were available to two-decimal precision; the full analytical dataset remains available from the original authors on reasonable request.

## Official sources

- Corrected article: <https://www.bmj.com/content/393/bmj-2025-086810>
- Formal correction: <https://www.bmj.com/content/394/bmj-2026-100303>
- Data-supplement listing: <https://www.bmj.com/content/393/bmj-2025-086810/related#datasupp>
- Replacement corrected appendix: <https://www.bmj.com/highwire/filestream/1123150/field_highwire_adjunct_files/0/waca086810.ww1.pdf>
