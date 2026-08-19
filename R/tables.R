main_table_1 <- function() {
  tribble(
    ~Metric, ~`What question it asks`,
    "Pearson correlation", "Do paired estimates preserve their ranking across comparisons?",
    "Statistical-significance agreement", "Do both estimates cross the same significance threshold and point in the same direction?",
    "Estimate agreement", "Does the TTE point estimate or confidence interval fall within the RCT confidence interval?",
    "Standardised difference agreement", "Is the TTE-RCT difference small relative to its combined standard error?",
    "Pooled ratio-of-ratios", "What is the average signed log difference, ln(TTE)-ln(RCT), across pairs?",
    "Bland-Altman plot", "Does pairwise disagreement vary over the range of effects?"
  )
}

readme_table <- function(title, purpose, contents, source, warning = NA_character_) {
  tibble(
    Field = c("Title", "Purpose", "Contents", "Source", "Caution"),
    Value = c(title, purpose, contents, source, warning)
  )
}

write_flat_workbook_source <- function(path, sections, source, note) {
  output <- imap_dfr(sections, function(data, record_type) {
    as_tibble(data, .name_repair = "minimal") |>
      mutate(
        section_order = match(record_type, names(sections)),
        record_order = row_number(),
        record_type = record_type,
        source = source,
        note = note,
        .before = 1
      )
  })
  write_csv(output, path, na = "")
  invisible(path)
}

make_table_01 <- function(paths, built) {
  write_csv(main_table_1(), file.path(paths$tables, "table_01_benchmarking_metrics.csv"))
}

make_table_02 <- function(paths, built) {
  write_csv(format_support_table(built$primary, "TTE"),
            file.path(paths$tables, "table_02_primary_conditional_support.csv"))
}

make_st01 <- function(paths, built) {
  fields <- c(
    "pair_id", "source_study_id", "trial_name", "outcome", "close_emulation",
    "benefit_direction_label", "tte_estimate", "tte_ci_lower", "tte_ci_upper",
    "rct_estimate", "rct_ci_lower", "rct_ci_upper", "tte_p_benefit", "tte_p_null",
    "tte_p_harm", "rct_p_benefit", "rct_p_null", "rct_p_harm",
    "rct_same_tte_direction_prob"
  )
  all_pairs <- built$primary |> select(all_of(fields))
  practical_null <- all_pairs |>
    filter(tte_p_null >= 0.80) |>
    mutate(rct_support_for_tte_claim = rct_p_null, .after = tte_p_null)
  directional <- built$primary |>
    filter(p_non_null_tte >= 0.80) |>
    select(all_of(fields), tte_likely_direction) |>
    mutate(rct_support_for_tte_claim = rct_same_tte_direction_prob,
           .after = tte_likely_direction)
  dictionary <- tribble(
    ~Field, ~Definition,
    "benefit_direction_label", "Direction in which the ratio favours treatment.",
    "tte_p_null / rct_p_null", "Probability that the benefit-oriented ln effect lies within ±ln(1.25).",
    "tte_p_benefit / rct_p_benefit", "Probability above +ln(1.25) on the benefit-oriented scale.",
    "tte_p_harm / rct_p_harm", "Probability below -ln(1.25) on the benefit-oriented scale.",
    "rct_same_tte_direction_prob", "RCT posterior probability in the TTE-selected direction.",
    "close_emulation", "Prespecified close-emulation indicator from the corrected source data."
  )
  sections <- list(
    metadata = readme_table(
      "Supplementary Table ST1: pair-level findings",
      "Expose every pair underlying the primary practical null and directional findings.",
      "35 practical null claims, 34 directional claims, all 106 pairs, model reconciliation and a data dictionary.",
      "Canonical 106-pair input; raw TTE and van Zwet-regularised RCT probabilities.",
      "Probabilities are analysis-derived; the workbook is not a new participant-level dataset."
    ),
    practical_null_claim = practical_null,
    directional_claim = directional,
    all_pair = all_pairs,
    ror_model = built$ror |> filter(dataset %in% c(
      "Correct TTE-RCT assignment", "Close emulations"
    )),
    average_effect_split = built$metrics |>
      filter(str_starts(metric_id, "average_effect_")),
    data_dictionary = dictionary
  )
  write_flat_workbook_source(
    file.path(paths$workbook_sources, "ST1.csv"), sections,
    "Canonical 106-pair input; raw TTE and van Zwet-regularised RCT probabilities.",
    "Includes overall and close-emulation RoR prediction intervals and both variance components."
  )
}

make_st02 <- function(paths, built) {
  reverse <- format_support_table(built$primary, "RCT")
  close_primary <- format_support_table(filter(built$primary, close_emulation == 1), "TTE")
  no_shrink_all <- format_support_table(built$unshrunk, "TTE")
  no_shrink_close <- format_support_table(filter(built$unshrunk, close_emulation == 1), "TTE")
  close_ror <- built$ror |> filter(dataset == "Close emulations")
  sections <- list(
    metadata = readme_table(
      "Supplementary Table ST2: conditional sensitivities",
      "Consolidate reverse conditioning, close-emulation and unregularised results.",
      "Former Tables S2-S5 plus the corrected close-emulation RoR model summary.",
      "Analysis-derived from the canonical 106-pair input.",
      "The unregularised strong-support contrast is 18 percentage points after rounding (71% minus 53%), not 19."
    ),
    reverse_conditioning = reverse,
    close_primary = close_primary,
    no_shrink_all = no_shrink_all,
    no_shrink_close = no_shrink_close,
    close_ror = close_ror
  )
  write_flat_workbook_source(
    file.path(paths$workbook_sources, "ST2.csv"), sections,
    "Analysis-derived from the canonical 106-pair input.",
    "Unregularised strong-support contrast is 18 percentage points after rounding."
  )
}

normalise_trial <- function(x) {
  x |>
    str_replace_all("‑", "-") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]", "")
}

build_trial_target_analysis <- function(paths, built) {
  if (!file.exists(paths$target) || !file.exists(paths$target_links)) {
    stop("ST3 requires both adjudicated target reference inputs under data/reference.",
         call. = FALSE)
  }
  targets <- read_csv(paths$target, show_col_types = FALSE) |>
    mutate(
      target_key = normalise_trial(trial),
      design_group = if_else(
        str_detect(claim_type, regex("noninferiority", ignore_case = TRUE)),
        "Non-inferiority", "Superiority"
      ),
      exact_endpoint = endpoint_match_v9 == "yes"
    )
  families <- read_csv(paths$target_links, show_col_types = FALSE) |>
    mutate(
      target_key = normalise_trial(underlying_trial),
      target_key = case_when(
        target_key == normalise_trial("NCT00478205") ~ normalise_trial("PIVOTAL"),
        target_key == normalise_trial("NCT03275311") ~ normalise_trial("E2100"),
        target_key == normalise_trial("ISAR-REACT5") ~ normalise_trial("ISAR-REACT 5"),
        target_key == normalise_trial("TRITON-TIMI") ~ normalise_trial("TRITON-TIMI 38"),
        target_key == normalise_trial("PO4334") ~ normalise_trial("P04334"),
        TRUE ~ target_key
      )
    ) |>
    separate_longer_delim(raw_labels, delim = ";") |>
    transmute(trial_name = str_trim(raw_labels), target_key, underlying_trial)
  linked <- built$input |>
    inner_join(families, by = "trial_name", relationship = "many-to-one") |>
    inner_join(targets, by = "target_key", relationship = "many-to-one") |>
    mutate(
      exact_endpoint = exact_endpoint &
        !(trial == "DECLARE-TIMI 58" & !str_detect(outcome, "^MACE"))
    )
  stopifnot(nrow(linked) == 97L, n_distinct(linked$trial) == 73L)
  calculate <- function(linked_data, threshold_name, delta_values) {
    linked_data |>
      mutate(threshold_definition = threshold_name, target_delta = delta_values) |>
      rowwise() |>
      mutate(
        tte_prob = list(normal_probs(log_tte, se_tte, benefit_direction, target_delta)),
        rct_prob = list(vanzwet_probs(log_rct, se_rct, benefit_direction, target_delta))
      ) |>
      ungroup() |>
      unnest_wider(tte_prob, names_sep = "_") |>
      unnest_wider(rct_prob, names_sep = "_") |>
      mutate(
        tte_direction = if_else(tte_prob_p_benefit >= tte_prob_p_harm, "Benefit", "Harm"),
        tte_directional_target_probability = pmax(tte_prob_p_benefit, tte_prob_p_harm),
        rct_same_direction_probability = if_else(
          tte_direction == "Benefit", rct_prob_p_benefit, rct_prob_p_harm
        ),
        tte_noninferior_probability = 1 - tte_prob_p_harm,
        rct_noninferior_probability = 1 - rct_prob_p_harm
      )
  }
  pair_level <- bind_rows(
    calculate(linked, "Trial-specific", linked$log_target_magnitude),
    calculate(linked, "Fixed ratio 1.25", rep(delta_primary, nrow(linked)))
  )
  summarise_target <- function(data, claim, selected, support) {
    chosen <- data |> filter({{ selected }})
    values <- chosen[[support]]
    tibble(
      Claim = claim, n = nrow(chosen), support_gt_50 = sum(values > 0.50),
      support_ge_80 = sum(values >= 0.80), median_support = median(values)
    )
  }
  superiority <- pair_level |>
    filter(exact_endpoint, design_group == "Superiority") |>
    group_by(threshold_definition) |>
    group_modify(~ bind_rows(
      summarise_target(.x, "TTE P(target-sized directional effect) ≥80%",
                       tte_directional_target_probability >= 0.80,
                       "rct_same_direction_probability"),
      summarise_target(.x, "TTE P(below target) ≥80%", tte_prob_p_null >= 0.80,
                       "rct_prob_p_null")
    )) |>
    ungroup() |>
    mutate(Design = "Superiority: exact endpoint", .before = 1)
  noninferiority <- pair_level |>
    filter(exact_endpoint, design_group == "Non-inferiority") |>
    group_by(threshold_definition) |>
    group_modify(~ bind_rows(
      summarise_target(.x, "TTE P(non-inferior) ≥80%",
                       tte_noninferior_probability >= 0.80,
                       "rct_noninferior_probability"),
      summarise_target(.x, "TTE P(inferior) ≥80%", tte_prob_p_harm >= 0.80,
                       "rct_prob_p_harm")
    )) |>
    ungroup() |>
    mutate(Design = "Non-inferiority: exact endpoint", .before = 1)
  summary <- bind_rows(superiority, noninferiority) |>
    mutate(
      `RCT support >50%` = if_else(
        n > 0, sprintf("%d/%d (%s)", support_gt_50, n,
                      percent(support_gt_50 / n, accuracy = 1)), "0/0"
      ),
      `RCT support ≥80%` = if_else(
        n > 0, sprintf("%d/%d (%s)", support_ge_80, n,
                      percent(support_ge_80 / n, accuracy = 1)), "0/0"
      ),
      `Median RCT support` = if_else(n > 0, percent(median_support, accuracy = 1), NA_character_)
    ) |>
    select(Design, threshold_definition, Claim, n,
           `RCT support >50%`, `RCT support ≥80%`, `Median RCT support`)
  list(targets = targets, pair_level = pair_level, summary = summary)
}

make_st03 <- function(paths, built) {
  target_analysis <- build_trial_target_analysis(paths, built)
  target_export <- target_analysis$targets |> select(-target_key, -design_group, -exact_endpoint)
  pair_export <- target_analysis$pair_level |>
    select(pair_id, source_study_id, trial_name, outcome, underlying_trial, trial,
           design_group, exact_endpoint, threshold_definition, target_delta,
           starts_with("tte_prob_"), starts_with("rct_prob_"),
           tte_direction, tte_directional_target_probability,
           rct_same_direction_probability, tte_noninferior_probability,
           rct_noninferior_probability)
  sections <- list(
    metadata = readme_table(
      "Supplementary Table ST3: trial targets and margins",
      "Report adjudicated trial-design thresholds and exact-endpoint sensitivity.",
      "Former Tables S1 and S6, including pair-level calculations.",
      "Separate 73-trial manual target audit linked to the canonical pair data.",
      "Target conversions are approximations where explicitly marked; these inputs have no standalone redistribution licence."
    ),
    trial_target = target_export,
    exact_endpoint_summary = target_analysis$summary,
    pair_level_target = pair_export
  )
  write_flat_workbook_source(
    file.path(paths$workbook_sources, "ST3.csv"), sections,
    "Separate 73-trial manual target audit linked to the canonical pair data.",
    "Target conversions are approximations where marked; no standalone redistribution licence."
  )
}

make_st04 <- function(paths, built) {
  summary <- built$prior_summary |>
    transmute(
      Subset, `Prior specification` = prior_specification,
      `SNR scale` = snr_scale, Claim, n,
      `RCT support >50%` = sprintf("%d/%d (%s)", support_gt_50, n,
                                  percent(support_gt_50 / n, accuracy = 1)),
      `RCT support ≥80%` = sprintf("%d/%d (%s)", support_ge_80, n,
                                   percent(support_ge_80 / n, accuracy = 1)),
      `Median RCT support` = median_support
    )
  pair_level <- built$prior |>
    select(pair_id, source_study_id, trial_name, outcome, close_emulation,
           prior_specification, snr_scale, scenario_order,
           tte_p_benefit, tte_p_null, tte_p_harm,
           rct_p_benefit, rct_p_null, rct_p_harm,
           rct_same_tte_direction_prob)
  sections <- list(
    metadata = readme_table(
      "Supplementary Table ST4: prior sensitivity",
      "Show the van Zwet mixture and graded sensitivity to its width.",
      "Supplementary Methods prior table plus former Table S7, with pair-level results.",
      "Analysis-derived from the canonical 106-pair input; mixture specification from https://doi.org/10.1056/EVIDoa2300003.",
      "Raw TTE selection is held fixed; only the RCT prior width changes."
    ),
    prior_mixture = vanzwet_prior |> select(component, prior_weight, snr_sd),
    sensitivity_summary = summary,
    pair_level = pair_level
  )
  write_flat_workbook_source(
    file.path(paths$workbook_sources, "ST4.csv"), sections,
    "Analysis-derived from the canonical 106-pair input; mixture specification from https://doi.org/10.1056/EVIDoa2300003.",
    "Raw TTE selection is fixed; only RCT prior width changes."
  )
}

make_st05 <- function(paths, built) {
  configurations <- list(
    "Unregularised TTE | Unregularised RCT" = built$unshrunk,
    "Unregularised TTE | van Zwet-regularised RCT" = built$primary,
    "van Zwet-regularised TTE | Unregularised RCT (diagnostic only)" = make_pair_probs(
      built$input, "van_zwet", "raw"
    ),
    "van Zwet-regularised TTE | van Zwet-regularised RCT (diagnostic only)" = make_pair_probs(
      built$input, "van_zwet", "van_zwet"
    )
  )
  numeric <- imap_dfr(configurations, function(base, specification) {
    specifications <- str_split_fixed(specification, " \\| ", 2)
    bind_rows(
      summarise_claims(base, "All pairs"),
      summarise_claims(filter(base, close_emulation == 1), "Close emulations")
    ) |>
      mutate(
        `TTE specification` = specifications[1],
        `RCT specification` = specifications[2], .before = 1
      )
  })
  formatted <- numeric |>
    transmute(
      `TTE specification`, `RCT specification`, Subset, Claim, n,
      `RCT support >50%` = sprintf("%d/%d (%s)", support_gt_50, n,
                                  percent(support_gt_50 / n, accuracy = 1)),
      `RCT support ≥80%` = sprintf("%d/%d (%s)", support_ge_80, n,
                                   percent(support_ge_80 / n, accuracy = 1)),
      `Median RCT support` = median_support
    )
  warning <- tibble(
    Topic = c("Status", "Reason", "Interpretation", "Manuscript use"),
    Statement = c(
      "Diagnostic only",
      "The empirical prior was estimated for randomised trials, not target trial emulations.",
      "Regularising TTE estimates changes which TTE claims are selected and assumes unestablished cross-design exchangeability.",
      "Do not present both-regularised results as a primary or sensitivity estimand; label them as an estimand-changing stress test."
    )
  )
  sections <- list(
    metadata = readme_table(
      "Supplementary Table ST5: regularisation diagnostic",
      "Expose the 2x2 unregularised/regularised stress test without treating it as a paper estimand.",
      "Former Table S8 plus a prominent estimand warning.",
      "Analysis-derived from the canonical 106-pair input.",
      "Diagnostic only; see the Estimand warning sheet."
    ),
    diagnostic_summary = formatted,
    diagnostic_numeric = numeric,
    estimand_warning = warning
  )
  write_flat_workbook_source(
    file.path(paths$workbook_sources, "ST5.csv"), sections,
    "Analysis-derived from the canonical 106-pair input.",
    "Diagnostic only: TTE regularisation changes the selected estimand."
  )
}
