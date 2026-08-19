required_packages <- c(
  "dplyr", "ggplot2", "metafor", "patchwork", "purrr",
  "readr", "scales", "stringr", "tibble", "tidyr", "yaml"
)

required_versions <- c(
  dplyr = "1.2.1", ggplot2 = "4.0.3", metafor = "5.0-1",
  patchwork = "1.3.2", purrr = "1.2.2", readr = "2.2.0",
  scales = "1.4.0", stringr = "1.6.0", tibble = "3.3.1",
  tidyr = "1.3.2", yaml = "2.3.12"
)

missing_packages <- required_packages[!vapply(
  required_packages, requireNamespace, logical(1), quietly = TRUE
)]
if (length(missing_packages)) {
  stop(
    "Missing required R packages: ", paste(missing_packages, collapse = ", "),
    ". Install the packages listed in DESCRIPTION.", call. = FALSE
  )
}

installed_version <- function(package) utils::packageDescription(package, fields = "Version")
version_mismatches <- required_packages[vapply(required_packages, function(package) {
  installed_version(package) != required_versions[[package]]
}, logical(1))]
if (length(version_mismatches)) {
  observed <- vapply(version_mismatches, function(package) {
    installed_version(package)
  }, character(1))
  expected <- required_versions[version_mismatches]
  stop(
    "R package version contract failed: ",
    paste0(version_mismatches, " ", observed, " (expected ", expected, ")", collapse = ", "),
    ". Restore renv.lock before rebuilding.", call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(patchwork)
  library(purrr)
  library(readr)
  library(scales)
  library(stringr)
  library(tibble)
  library(tidyr)
})

repo_paths <- function(repo_root) {
  list(
    root = repo_root,
    input = file.path(repo_root, "data", "derived", "analysis_input_106_pairs.csv"),
    target = file.path(repo_root, "data", "reference", "trial_design_targets_adjudicated.csv"),
    target_links = file.path(repo_root, "data", "reference", "trial_target_family_links.csv"),
    data = file.path(repo_root, "results", "data"),
    workbook_sources = file.path(repo_root, "results", "workbook_sources"),
    figures = file.path(repo_root, "results", "figures"),
    tables = file.path(repo_root, "results", "tables"),
    supplementary = file.path(repo_root, "results", "supplementary"),
    diagnostics = file.path(repo_root, "results", "diagnostics")
  )
}

ensure_output_dirs <- function(paths) {
  invisible(lapply(
    paths[c("data", "workbook_sources", "figures", "tables", "supplementary", "diagnostics")],
    dir.create, recursive = TRUE, showWarnings = FALSE
  ))
}

assert_columns <- function(data, required, label) {
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop(label, " is missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
}

read_analysis_input <- function(paths) {
  if (!file.exists(paths$input)) stop("Missing canonical input: ", paths$input, call. = FALSE)
  data <- readr::read_csv(paths$input, show_col_types = FALSE)
  assert_columns(data, c(
    "pair_id", "source_study_id", "trial_name", "outcome",
    "rct_estimate", "rct_ci_lower", "rct_ci_upper",
    "tte_estimate", "tte_ci_lower", "tte_ci_upper",
    "close_emulation", "benefit_direction"
  ), "Canonical analysis input")
  data <- data |>
    mutate(
      log_rct = log(rct_estimate),
      se_rct = (log(rct_ci_upper) - log(rct_ci_lower)) / (2 * 1.96),
      log_tte = log(tte_estimate),
      se_tte = (log(tte_ci_upper) - log(tte_ci_lower)) / (2 * 1.96)
    ) |>
    arrange(pair_id)
  stopifnot(
    nrow(data) == 106L,
    n_distinct(data$pair_id) == 106L,
    n_distinct(data$source_study_id) == 49L,
    sum(data$close_emulation) == 62L,
    all(data$benefit_direction %in% c(-1, 1)),
    all(data$se_rct > 0),
    all(data$se_tte > 0)
  )
  data
}

load_built_analysis <- function(paths) {
  files <- list(
    input = file.path(paths$data, "analysis_input_with_log_effects.csv"),
    primary = file.path(paths$data, "pair_probabilities_primary.csv"),
    unshrunk = file.path(paths$data, "pair_probabilities_no_shrinkage.csv"),
    prior = file.path(paths$data, "prior_sensitivity_pair_level.csv"),
    prior_summary = file.path(paths$data, "prior_sensitivity_summary.csv"),
    ror = file.path(paths$data, "ror_summary.csv"),
    metrics = file.path(paths$data, "analysis_metrics.csv")
  )
  missing <- unlist(files)[!file.exists(unlist(files))]
  if (length(missing)) {
    stop("Run Rscript scripts/00_build_analysis.R first. Missing: ",
         paste(basename(missing), collapse = ", "), call. = FALSE)
  }
  lapply(files, readr::read_csv, show_col_types = FALSE)
}
