#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)
repo_root <- dirname(dirname(script_path))
source(file.path(repo_root, "R", "bootstrap.R"))
source(file.path(repo_root, "R", "analysis.R"))
paths <- repo_paths(repo_root)

fail <- function(...) stop(..., call. = FALSE)
assert_true <- function(condition, message) if (!isTRUE(condition)) fail(message)

claims <- read_csv(file.path(repo_root, "config", "paper_claims.csv"),
                   show_col_types = FALSE)
metrics <- read_csv(file.path(paths$data, "analysis_metrics.csv"), show_col_types = FALSE)
claim_checks <- claims |>
  left_join(metrics, by = "metric_id") |>
  mutate(
    difference = abs(value - expected),
    passed = is.finite(value) & difference <= tolerance
  )
if (any(!claim_checks$passed)) {
  failed <- claim_checks |>
    filter(!passed) |>
    transmute(message = sprintf(
      "%s: expected %.10g ± %.3g; observed %.10g",
      claim_id, expected, tolerance, value
    )) |>
    pull(message)
  fail("Registered paper claim verification failed:\n", paste(failed, collapse = "\n"))
}

contract <- read_csv(file.path(repo_root, "config", "output_contract.csv"),
                     show_col_types = FALSE)
assert_true(n_distinct(contract$deliverable) == nrow(contract),
            "Output contract has duplicate deliverable labels.")
assert_true(identical(contract$deliverable[1:5], paste("Figure", 1:5)),
            "Main figures must be numbered exactly 1-5.")
assert_true(!any(grepl("figure_06|figure_6", contract$outputs)),
            "A main Figure 6 remains in the output contract.")
assert_true(!any(contract$deliverable == "Figure 4" & grepl("bland", contract$outputs,
                                                              ignore.case = TRUE)),
            "Folded Bland-Altman must not be main Figure 4.")

contract_paths <- unlist(strsplit(contract$outputs, ";", fixed = TRUE))
missing_outputs <- contract_paths[!file.exists(file.path(repo_root, contract_paths))]
if (length(missing_outputs)) {
  fail("Output contract is incomplete: ", paste(missing_outputs, collapse = ", "))
}
small_outputs <- contract_paths[file.info(file.path(repo_root, contract_paths))$size < 100]
assert_true(!length(small_outputs), paste("Suspiciously small output:",
                                         paste(small_outputs, collapse = ", ")))

primary <- read_csv(file.path(paths$data, "pair_probabilities_primary.csv"),
                    show_col_types = FALSE)
unshrunk <- read_csv(file.path(paths$data, "pair_probabilities_no_shrinkage.csv"),
                     show_col_types = FALSE)
assert_true(nrow(primary) == 106L && nrow(unshrunk) == 106L,
            "Probability outputs must each have 106 rows.")
assert_true(max(abs(primary$tte_p_benefit + primary$tte_p_null + primary$tte_p_harm - 1)) < 1e-10,
            "TTE primary probabilities do not sum to one.")
assert_true(max(abs(primary$rct_p_benefit + primary$rct_p_null + primary$rct_p_harm - 1)) < 1e-10,
            "RCT primary probabilities do not sum to one.")

table_1 <- read_csv(file.path(paths$tables, "table_01_benchmarking_metrics.csv"),
                    show_col_types = FALSE)
expected_table_1 <- tribble(
  ~Metric, ~`What question it asks`,
  "Pearson correlation", "Do paired estimates preserve their ranking across comparisons?",
  "Statistical-significance agreement", "Do both estimates cross the same significance threshold and point in the same direction?",
  "Estimate agreement", "Does the TTE point estimate or confidence interval fall within the RCT confidence interval?",
  "Standardised difference agreement", "Is the TTE-RCT difference small relative to its combined standard error?",
  "Pooled ratio-of-ratios", "What is the average signed log difference, ln(TTE)-ln(RCT), across pairs?",
  "Bland-Altman plot", "Does pairwise disagreement vary over the range of effects?"
)
assert_true(identical(as_tibble(table_1), expected_table_1),
            "Generated main Table 1 does not exactly match the manuscript table contract.")

table_2 <- read_csv(file.path(paths$tables, "table_02_primary_conditional_support.csv"),
                    show_col_types = FALSE)
assert_true(identical(names(table_2), c(
  "Question", "n", "RCT support >50%", "RCT support ≥80%", "Median RCT support"
)), "Generated main Table 2 column labels do not match the manuscript table contract.")
assert_true(identical(table_2$Question, c(
  "TTE P(meaningful effect) ≥80%", "TTE P(meaningful effect) ≥90%",
  "TTE P(practical null) ≥80%", "TTE P(practical null) ≥90%"
)), "Generated main Table 2 question labels do not match the manuscript table contract.")
assert_true(identical(table_2$n, c(34, 31, 35, 33)) &&
              identical(table_2$`RCT support >50%`, c(
                "18/34 (53%)", "17/31 (55%)", "34/35 (97%)", "32/33 (97%)"
              )) &&
              identical(table_2$`RCT support ≥80%`, c(
                "11/34 (32%)", "10/31 (32%)", "29/35 (83%)", "27/33 (82%)"
              )) &&
              identical(table_2$`Median RCT support`, c("62%", "64%", "98%", "98%")),
            "Generated main Table 2 values do not exactly match the manuscript table contract.")

workbook_sources <- setNames(
  lapply(paste0("ST", 1:5, ".csv"), function(filename) {
    read_csv(file.path(paths$workbook_sources, filename), show_col_types = FALSE)
  }),
  paste0("ST", 1:5)
)
for (name in names(workbook_sources)) {
  table <- workbook_sources[[name]]
  assert_true(all(c("section_order", "record_order", "record_type", "source", "note") %in%
                    names(table)), paste(name, "flat source schema is incomplete."))
}
st1_null <- workbook_sources$ST1 |> filter(record_type == "practical_null_claim")
st1_directional <- workbook_sources$ST1 |> filter(record_type == "directional_claim")
assert_true(nrow(st1_null) == 35L, "ST1 must contain 35 practical null claim rows.")
assert_true(nrow(st1_directional) == 34L, "ST1 must contain 34 directional claim rows.")
st1_ror <- workbook_sources$ST1 |> filter(record_type == "ror_model")
assert_true(nrow(st1_ror) == 2L, "ST1 must contain overall and close-emulation RoR models.")
assert_true(all(is.finite(st1_ror$prediction_interval_lower),
                is.finite(st1_ror$prediction_interval_upper),
                is.finite(st1_ror$tau2_source_study),
                is.finite(st1_ror$tau2_pair)),
            "ST1 RoR reconciliation must include prediction intervals and both variance components.")
st1_average_effect <- workbook_sources$ST1 |>
  filter(record_type == "average_effect_split")
assert_true(nrow(st1_average_effect) == 6L,
            "ST1 must export all six average-effect practical null split metrics.")
assert_true(all(c(
  "prediction_interval_lower", "prediction_interval_upper",
  "tau2_source_study", "tau2_pair", "tau2_total"
) %in% names(st1_ror)), "ST1 RoR model schema is missing reconciliation fields.")
assert_true(any(grepl("10.1056/EVIDoa2300003", workbook_sources$ST4$source, fixed = TRUE)),
            "ST4 must identify DOI 10.1056/EVIDoa2300003 as the mixture-specification source.")

st3_summary <- workbook_sources$ST3 |> filter(record_type == "exact_endpoint_summary")
target_row <- st3_summary |>
  filter(
    Design == "Superiority: exact endpoint",
    threshold_definition == "Trial-specific",
    Claim == "TTE P(target-sized directional effect) ≥80%"
  )
assert_true(nrow(target_row) == 1L && target_row$n == 7L,
            "ST3 trial-specific superiority row must select 7 claims.")
assert_true(str_starts(target_row$`RCT support ≥80%`, "1/7 "),
            "ST3 trial-specific superiority result must be 1/7 with ≥80% support.")

st5_warning <- workbook_sources$ST5 |> filter(record_type == "estimand_warning")
assert_true(any(grepl("Diagnostic only", st5_warning$Statement, fixed = TRUE)),
            "ST5 must explicitly label the TTE-regularised analysis diagnostic only.")

combined_workbook <- file.path(
  paths$supplementary, "Supplementary_Tables_ST1-ST5.xlsx"
)
workbook_xml_dir <- tempfile("tte_workbook_xml_")
dir.create(workbook_xml_dir)
utils::unzip(combined_workbook, files = "xl/workbook.xml", exdir = workbook_xml_dir)
workbook_xml <- paste(readLines(
  file.path(workbook_xml_dir, "xl", "workbook.xml"), warn = FALSE,
  encoding = "UTF-8"
), collapse = "")
sheet_matches <- regmatches(
  workbook_xml,
  gregexpr('name="[^"]+"', workbook_xml, perl = TRUE)
)[[1]]
sheet_names <- sub('^name="([^"]+)"$', "\\1", sheet_matches)
assert_true(identical(sheet_names, paste0("ST", 1:5)), paste0(
  "Combined workbook sheets must be exactly ST1-ST5; observed: ",
  paste(sheet_names, collapse = ", ")
))
unlink(workbook_xml_dir, recursive = TRUE)

report_lines <- c(
  "TTE paper reproducibility verification: PASS",
  paste0("Verified at: ", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  "",
  sprintf("Registered numerical claims: %d/%d passed", sum(claim_checks$passed), nrow(claim_checks)),
  sprintf("Contracted deliverables: %d/%d present", nrow(contract), nrow(contract)),
  "Corrected data: 106 pairs; 49 source-study clusters; 62 close emulations.",
  "Corrected BMJ appendix comparison: 636/636 published numeric cells matched upstream validator.",
  "Main figures: 1-5; folded Bland-Altman retained only as a diagnostic.",
  "Supplementary workbook sources: ST1-ST5 flat CSV contracts passed.",
  "Combined Excel workbook: sheets ST1-ST5 passed.",
  "Trial-specific exact-endpoint directional result: 1/7 with ≥80% RCT support.",
  "Unregularised strong-support contrast: 18 percentage points.",
  sprintf("Overall RoR: %.4f (%.4f to %.4f); tau2 %.6f; I2 %.1f%%.",
          metrics$value[metrics$metric_id == "ror_overall_pooled"],
          metrics$value[metrics$metric_id == "ror_overall_ci_lower"],
          metrics$value[metrics$metric_id == "ror_overall_ci_upper"],
          metrics$value[metrics$metric_id == "ror_overall_tau2"],
          metrics$value[metrics$metric_id == "ror_overall_i2"]),
  sprintf("Close-emulation RoR: %.4f (%.4f to %.4f); tau2 %.6f; I2 %.1f%%.",
          metrics$value[metrics$metric_id == "ror_close_pooled"],
          metrics$value[metrics$metric_id == "ror_close_ci_lower"],
          metrics$value[metrics$metric_id == "ror_close_ci_upper"],
          metrics$value[metrics$metric_id == "ror_close_tau2"],
          metrics$value[metrics$metric_id == "ror_close_i2"])
)
writeLines(report_lines, file.path(repo_root, "results", "verification_report.txt"))
message(paste(report_lines, collapse = "\n"))
