# Builds the files in data/ from the project's source files. Run once; the outputs are committed.
# Sources: the corrected 106-pair dataset shared by the review authors (Wang et al, BMJ 2026),
# the locked validation set (26 new pairs), and the Cochrane effect-estimate dataset of Schwab, Kreiliger and Held (CDSR.RData).
P <- "/Users/fh6520/projects/tte/outputs"
p <- read.csv(file.path(P, "final_analyses/framings/pairs.csv")); p <- p[p$dataset == "BMJ106", ]
out <- data.frame(pair_id = p$pair_id, study_id = p$source_study_id, trial = p$trial_name, outcome = p$outcome, area = p$area,
  close_emulation = p$close_emulation, benefit_direction = p$benefit_direction,
  rct_est = p$rct_estimate, rct_lo = p$rct_ci_lower, rct_hi = p$rct_ci_upper, tte_est = p$tte_estimate, tte_lo = p$tte_ci_lower, tte_hi = p$tte_ci_upper)
write.csv(out, "data/pairs_106.csv", row.names = FALSE)
v <- read.csv(file.path(P, "validation_locked/validation_pairs_locked.csv"))
prior_studies <- c(
  U92 = "ISPE 2025 oral abstract 6E-03 (Aug 2025)",
  U70 = "medRxiv preprint 10.1101/2024.11.28.24317254 (Nov 2024)",
  U73 = "Irish Association of Pharmacologists 2024 abstract T-02 (Nov 2024)",
  U77 = "ELCC 2025 abstract 20P / BWCR poster (Mar 2025)",
  U71 = "medRxiv preprint 10.1101/2025.06.16.25329708 (Jun 2025)",
  U85 = "SSRN precursor 10.2139/ssrn.5801897 (2025) / conference abstract",
  U67 = "ISPE 2025 oral abstract 6C-03 (Aug 2025)"
)
out <- data.frame(pair_id = v$pair_id, study_id = v$source_study_id, trial = v$trial, outcome = v$outcome, measures = v$measure_tte_vs_rct,
  tte_author = v$tte_first_author, tte_year = v$tte_year, tte_doi = v$tte_doi, publication_type = v$tte_publication_type, how_found = v$how_found,
  prior_disclosure_pre_oct2025 = as.integer(v$source_study_id %in% names(prior_studies)),
  prior_disclosure_note = ifelse(v$source_study_id %in% names(prior_studies), unname(prior_studies[v$source_study_id]), ""),
  rct_reference = v$rct_reference, benefit_direction = v$benefit_direction,
  rct_est = v$rct_estimate, rct_lo = v$rct_ci_lower, rct_hi = v$rct_ci_upper, tte_est = v$tte_estimate, tte_lo = v$tte_ci_lower, tte_hi = v$tte_ci_upper)
write.csv(out, "data/pairs_new_26.csv", row.names = FALSE)
a <- read.csv(file.path(P, "validation_locked/adjudication_log.csv"))           # decisions only; reviewers' informal notes are not included
write.csv(a[, setdiff(names(a), c("BW_notes", "GD_notes"))], "data/review_adjudication_log.csv", row.names = FALSE)
for (f in c("rules.csv", "verification_comparison.csv")) file.copy(file.path(P, "validation_locked", f), file.path("data", paste0("review_", f)), overwrite = TRUE)
load(file.path(P, "data_external/cochrane_cdsr/CDSR.RData")); d <- as.data.frame(data)
x <- d[d$RCT == "yes" & d$outcome.flag == "DICH" & d$outcome.group == "efficacy" & is.finite(d$effect.es) & d$effect.es > 0 &
       is.finite(d$effect.se) & d$effect.se > 0.01 & d$effect.se < 5, ]
x <- x[order(x$id, x$study.name, x$comparison.nr, x$outcome.nr), ]; x <- x[!duplicated(paste(x$id, x$study.name)), ]
write.csv(data.frame(review = x$id, log_effect = signif(log(x$effect.es), 8), se = signif(x$effect.se, 8)), "data/cochrane_rcts.csv", row.names = FALSE)
cat(nrow(x), "Cochrane RCTs\n")
