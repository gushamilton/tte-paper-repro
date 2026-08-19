#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Could not identify scripts/01_validate_data.R", call. = FALSE)
}
script_path <- normalizePath(sub("^--file=", "", script_arg), mustWork = TRUE)
repo_root <- dirname(dirname(script_path))

fail <- function(...) stop(..., call. = FALSE)
assert_true <- function(condition, message) {
  if (!isTRUE(condition)) fail(message)
}

paths <- list(
  analysis = file.path(repo_root, "data", "derived", "analysis_input_106_pairs.csv"),
  orientation = file.path(repo_root, "data", "reference", "benefit_direction_map.csv"),
  published = file.path(repo_root, "data", "reference", "bmj_corrected_table_b_published_values.csv"),
  trial_targets = file.path(repo_root, "data", "reference", "trial_design_targets_adjudicated.csv"),
  trial_families = file.path(repo_root, "data", "reference", "trial_target_family_links.csv"),
  checksums = file.path(repo_root, "data", "CHECKSUMS.sha256")
)

invisible(lapply(paths, function(path) {
  assert_true(file.exists(path), paste("Missing required file:", path))
}))

if (!requireNamespace("digest", quietly = TRUE)) {
  fail("Package 'digest' is required for SHA-256 validation.")
}

manifest_lines <- readLines(paths$checksums, warn = FALSE, encoding = "UTF-8")
manifest_lines <- manifest_lines[nzchar(trimws(manifest_lines)) & !grepl("^#", trimws(manifest_lines))]
manifest_match <- regexec("^([0-9a-f]{64})[[:space:]]+\\*?(.+)$", manifest_lines)
manifest_parts <- regmatches(manifest_lines, manifest_match)
assert_true(all(lengths(manifest_parts) == 3L), "Malformed data/CHECKSUMS.sha256 entry.")

for (part in manifest_parts) {
  expected <- part[[2L]]
  relative_path <- part[[3L]]
  absolute_path <- file.path(repo_root, relative_path)
  assert_true(file.exists(absolute_path), paste("Checksum target is missing:", relative_path))
  observed <- digest::digest(absolute_path, algo = "sha256", file = TRUE, serialize = FALSE)
  assert_true(
    identical(observed, expected),
    paste("SHA-256 mismatch for", relative_path, "expected", expected, "observed", observed)
  )
}

read_csv_base <- function(path) {
  read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

analysis <- read_csv_base(paths$analysis)
orientation <- read_csv_base(paths$orientation)
published <- read_csv_base(paths$published)
trial_targets <- read_csv_base(paths$trial_targets)
trial_families <- read_csv_base(paths$trial_families)

analysis_columns <- c(
  "pair_id", "source_study_id", "trial_name", "outcome",
  "rct_estimate", "rct_ci_lower", "rct_ci_upper",
  "tte_estimate", "tte_ci_lower", "tte_ci_upper",
  "close_emulation", "benefit_direction", "benefit_direction_label"
)
orientation_columns <- c(
  "pair_id", "trial_name", "outcome", "benefit_direction", "benefit_direction_label"
)
numeric_columns <- c(
  "rct_estimate", "rct_ci_lower", "rct_ci_upper",
  "tte_estimate", "tte_ci_lower", "tte_ci_upper"
)
published_columns <- c("pair_id", numeric_columns)
trial_target_columns <- c(
  "trial", "claim_type", "source_native_target", "original_measure",
  "conversion_ratio", "log_target_magnitude", "cohens_d_magnitude",
  "conversion_status", "endpoint_match_v9", "source_url", "source_location",
  "valid_votes", "evidence_confidence", "material_numeric_change_after_audit",
  "adjudication_note", "notes"
)
trial_family_columns <- c(
  "underlying_trial", "raw_labels", "trial_ids", "outcomes", "pair_nos"
)

assert_true(identical(names(analysis), analysis_columns), "Canonical analysis schema does not match the declared schema.")
assert_true(identical(names(orientation), orientation_columns), "Benefit-direction map schema does not match the declared schema.")
assert_true(identical(names(published), published_columns), "Corrected BMJ reference schema does not match the declared schema.")
assert_true(identical(names(trial_targets), trial_target_columns), "Trial-design target schema does not match the declared schema.")
assert_true(identical(names(trial_families), trial_family_columns), "Trial-family link schema does not match the declared schema.")

assert_true(nrow(analysis) == 106L, "Canonical analysis input must contain 106 rows.")
assert_true(nrow(orientation) == 106L, "Benefit-direction map must contain 106 rows.")
assert_true(nrow(published) == 106L, "Corrected BMJ reference must contain 106 rows.")
assert_true(nrow(trial_targets) == 73L, "Trial-design target reference must contain 73 rows.")
assert_true(nrow(trial_families) == 82L, "Trial-family link reference must contain 82 rows.")
assert_true(identical(analysis$pair_id, 1:106), "Canonical pair_id must be the sequence 1:106.")
assert_true(identical(orientation$pair_id, 1:106), "Orientation pair_id must be the sequence 1:106.")
assert_true(identical(published$pair_id, 1:106), "Published-reference pair_id must be the sequence 1:106.")
assert_true(length(unique(analysis$source_study_id)) == 49L, "Expected 49 source-study clusters.")
assert_true(sum(analysis$close_emulation) == 62L, "Expected exactly 62 close emulations.")
assert_true(all(analysis$close_emulation %in% c(0L, 1L)), "close_emulation must contain only 0 or 1.")
assert_true(!any(grepl("RESONATE-2", analysis$trial_name, fixed = TRUE)), "RESONATE-2 must not appear in the corrected data.")
assert_true(length(unique(trial_targets$trial)) == 73L, "Trial-design targets must have 73 unique adjudicated trial keys.")
assert_true(length(unique(trial_families$underlying_trial)) == 82L, "Trial-family links must have 82 unique index-trial families.")

linked_pair_ids <- as.integer(trimws(unlist(strsplit(trial_families$pair_nos, ";", fixed = TRUE))))
assert_true(!anyNA(linked_pair_ids), "Trial-family pair_nos contains a non-integer value.")
assert_true(identical(sort(linked_pair_ids), 1:106), "Trial-family links must cover pair IDs 1:106 exactly once.")

numeric_matrix <- as.matrix(analysis[numeric_columns])
assert_true(all(is.finite(numeric_matrix)), "All published estimate and CI fields must be finite.")
assert_true(all(numeric_matrix > 0), "All published estimate and CI fields must be positive.")
assert_true(
  all(analysis$rct_ci_lower <= analysis$rct_estimate & analysis$rct_estimate <= analysis$rct_ci_upper),
  "An RCT point estimate lies outside its confidence interval."
)
assert_true(
  all(analysis$tte_ci_lower <= analysis$tte_estimate & analysis$tte_estimate <= analysis$tte_ci_upper),
  "A TTE point estimate lies outside its confidence interval."
)

assert_true(identical(analysis$trial_name, orientation$trial_name), "Trial names differ between canonical data and orientation map.")
assert_true(identical(analysis$outcome, orientation$outcome), "Outcome labels differ between canonical data and orientation map.")
assert_true(identical(analysis$benefit_direction, orientation$benefit_direction), "Benefit directions differ between canonical data and orientation map.")
assert_true(identical(analysis$benefit_direction_label, orientation$benefit_direction_label), "Benefit-direction labels differ between canonical data and orientation map.")
assert_true(all(orientation$benefit_direction %in% c(-1L, 1L)), "Benefit direction must contain only -1 or 1.")
assert_true(sum(orientation$benefit_direction == 1L) == 3L, "Expected three outcomes where a higher ratio is beneficial.")
assert_true(
  all(orientation$benefit_direction_label == ifelse(
    orientation$benefit_direction == 1L,
    "higher ratio is benefit",
    "lower ratio is benefit"
  )),
  "Benefit-direction labels are inconsistent with their numeric coding."
)

analysis_published <- vapply(
  analysis[numeric_columns],
  function(x) sprintf("%.2f", as.numeric(x)),
  character(nrow(analysis))
)
reference_published <- vapply(
  published[numeric_columns],
  function(x) sprintf("%.2f", as.numeric(x)),
  character(nrow(published))
)
cell_matches <- analysis_published == reference_published
matched_cells <- sum(cell_matches)
expected_cells <- nrow(analysis) * length(numeric_columns)

if (matched_cells != expected_cells) {
  mismatch_index <- which(!cell_matches, arr.ind = TRUE)
  details <- apply(mismatch_index, 1L, function(index) {
    row <- index[[1L]]
    column <- index[[2L]]
    paste0(
      "pair ", analysis$pair_id[[row]], ", ", numeric_columns[[column]],
      ": canonical=", analysis_published[row, column],
      ", corrected_BMJ=", reference_published[row, column]
    )
  })
  fail(
    paste0(
      "Published-value validation failed (", matched_cells, "/", expected_cells,
      " cells matched):\n", paste(details, collapse = "\n")
    )
  )
}

message("Corrected-data validation passed.")
message("Pairs: 106; source-study clusters: 49; close emulations: 62; RESONATE-2: absent.")
message("Published numeric cells matched at two-decimal precision: 636/636.")
message("Benefit directions: 103 lower-ratio-benefit; 3 higher-ratio-benefit.")
message("Trial-design references: 73 adjudicated targets; 82 trial families; 106/106 pair IDs linked.")
message("SHA-256 manifest entries verified: ", length(manifest_parts), ".")
