delta_primary <- log(1.25)
claim_thresholds <- c(0.80, 0.90)

vanzwet_prior <- tibble(
  component = 1:4,
  prior_weight = c(0.32, 0.31, 0.30, 0.07),
  snr_sd = c(0.61, 1.42, 2.16, 5.64)
) |>
  mutate(
    z_sd = sqrt(1 + snr_sd^2),
    shrink_factor = snr_sd^2 / (1 + snr_sd^2)
  )

normal_probs <- function(log_est, se, benefit_direction, delta = delta_primary) {
  benefit_mu <- benefit_direction * log_est
  tibble(
    theta_mu = log_est,
    benefit_theta_mu = benefit_mu,
    theta_sd = se,
    p_benefit = pnorm(delta, benefit_mu, se, lower.tail = FALSE),
    p_null = pnorm(delta, benefit_mu, se) - pnorm(-delta, benefit_mu, se),
    p_harm = pnorm(-delta, benefit_mu, se)
  )
}

vanzwet_probs <- function(log_est, se, benefit_direction, delta = delta_primary,
                          prior = vanzwet_prior) {
  z <- log_est / se
  components <- prior |>
    mutate(
      component_lik = dnorm(z, 0, z_sd),
      unnorm_weight = prior_weight * component_lik,
      post_weight = unnorm_weight / sum(unnorm_weight),
      theta_mu = shrink_factor * log_est,
      theta_sd = se * sqrt(shrink_factor),
      benefit_mu = benefit_direction * theta_mu,
      p_benefit = pnorm(delta, benefit_mu, theta_sd, lower.tail = FALSE),
      p_null = pnorm(delta, benefit_mu, theta_sd) - pnorm(-delta, benefit_mu, theta_sd),
      p_harm = pnorm(-delta, benefit_mu, theta_sd)
    )
  theta_mu <- sum(components$post_weight * components$theta_mu)
  benefit_mu <- sum(components$post_weight * components$benefit_mu)
  theta_second <- sum(components$post_weight *
                        (components$theta_sd^2 + components$theta_mu^2))
  tibble(
    theta_mu = theta_mu,
    benefit_theta_mu = benefit_mu,
    theta_sd = sqrt(max(theta_second - theta_mu^2, 0)),
    p_benefit = sum(components$post_weight * components$p_benefit),
    p_null = sum(components$post_weight * components$p_null),
    p_harm = sum(components$post_weight * components$p_harm)
  )
}

make_source_probs <- function(data, source, method, delta = delta_primary,
                              prior = vanzwet_prior) {
  log_col <- paste0("log_", source)
  se_col <- paste0("se_", source)
  probability_function <- if (method == "raw") {
    normal_probs
  } else if (method == "van_zwet") {
    function(log_est, se, benefit_direction, delta) {
      vanzwet_probs(log_est, se, benefit_direction, delta, prior = prior)
    }
  } else {
    stop("Unknown probability method: ", method, call. = FALSE)
  }
  data |>
    rowwise() |>
    mutate(probability = list(probability_function(
      .data[[log_col]], .data[[se_col]], benefit_direction, delta
    ))) |>
    ungroup() |>
    select(pair_id, probability) |>
    unnest(probability) |>
    rename_with(~ paste0(source, "_", .x), -pair_id) |>
    mutate(!!paste0(source, "_method") := method)
}

make_pair_probs <- function(data, tte_method = "raw", rct_method = "van_zwet",
                            delta = delta_primary, rct_prior = vanzwet_prior,
                            tte_prior = vanzwet_prior) {
  tte <- make_source_probs(data, "tte", tte_method, delta, tte_prior)
  rct <- make_source_probs(data, "rct", rct_method, delta, rct_prior)
  data |>
    left_join(tte, by = "pair_id") |>
    left_join(rct, by = "pair_id") |>
    mutate(
      p_non_null_tte = tte_p_benefit + tte_p_harm,
      p_non_null_rct = rct_p_benefit + rct_p_harm,
      tte_likely_direction = if_else(tte_p_benefit >= tte_p_harm, "Benefit", "Harm"),
      rct_likely_direction = if_else(rct_p_benefit >= rct_p_harm, "Benefit", "Harm"),
      rct_same_tte_direction_prob = if_else(
        tte_likely_direction == "Benefit", rct_p_benefit, rct_p_harm
      ),
      tte_same_rct_direction_prob = if_else(
        rct_likely_direction == "Benefit", tte_p_benefit, tte_p_harm
      )
    )
}

support_table_numeric <- function(base, conditioning = c("TTE", "RCT")) {
  conditioning <- match.arg(conditioning)
  bind_rows(lapply(claim_thresholds, function(threshold) {
    if (conditioning == "TTE") {
      bind_rows(
        base |>
          filter(p_non_null_tte >= threshold) |>
          summarise(
            question = sprintf("TTE P(meaningful effect) ≥%d%%", 100 * threshold),
            n = n(), support_gt_50 = sum(rct_same_tte_direction_prob > 0.50),
            support_ge_80 = sum(rct_same_tte_direction_prob >= 0.80),
            median_support = median(rct_same_tte_direction_prob)
          ),
        base |>
          filter(tte_p_null >= threshold) |>
          summarise(
            question = sprintf("TTE P(practical null) ≥%d%%", 100 * threshold),
            n = n(), support_gt_50 = sum(rct_p_null > 0.50),
            support_ge_80 = sum(rct_p_null >= 0.80),
            median_support = median(rct_p_null)
          )
      )
    } else {
      bind_rows(
        base |>
          filter(p_non_null_rct >= threshold) |>
          summarise(
            question = sprintf("RCT P(meaningful effect) ≥%d%%", 100 * threshold),
            n = n(), support_gt_50 = sum(tte_same_rct_direction_prob > 0.50),
            support_ge_80 = sum(tte_same_rct_direction_prob >= 0.80),
            median_support = median(tte_same_rct_direction_prob)
          ),
        base |>
          filter(rct_p_null >= threshold) |>
          summarise(
            question = sprintf("RCT P(practical null) ≥%d%%", 100 * threshold),
            n = n(), support_gt_50 = sum(tte_p_null > 0.50),
            support_ge_80 = sum(tte_p_null >= 0.80),
            median_support = median(tte_p_null)
          )
      )
    }
  })) |>
    mutate(
      question_order = match(question, if (conditioning == "TTE") c(
        "TTE P(meaningful effect) ≥80%", "TTE P(meaningful effect) ≥90%",
        "TTE P(practical null) ≥80%", "TTE P(practical null) ≥90%"
      ) else c(
        "RCT P(meaningful effect) ≥80%", "RCT P(meaningful effect) ≥90%",
        "RCT P(practical null) ≥80%", "RCT P(practical null) ≥90%"
      ))
    ) |>
    arrange(question_order) |>
    select(-question_order)
}

format_support_table <- function(base, conditioning = c("TTE", "RCT")) {
  conditioning <- match.arg(conditioning)
  numeric <- support_table_numeric(base, conditioning)
  out <- numeric |>
    transmute(
      Question = question,
      n,
      `Other estimate support >50%` = sprintf(
        "%d/%d (%s)", support_gt_50, n, percent(support_gt_50 / n, accuracy = 1)
      ),
      `Other estimate support ≥80%` = sprintf(
        "%d/%d (%s)", support_ge_80, n, percent(support_ge_80 / n, accuracy = 1)
      ),
      `Median support probability` = percent(median_support, accuracy = 1)
    )
  names(out)[3:5] <- if (conditioning == "TTE") {
    c("RCT support >50%", "RCT support ≥80%", "Median RCT support")
  } else {
    c("TTE support >50%", "TTE support ≥80%", "Median TTE support")
  }
  out
}

fit_ror <- function(data) {
  model_data <- data |>
    mutate(
      log_ror = log_tte - log_rct,
      se_log_ror = sqrt(se_rct^2 + se_tte^2),
      var_log_ror = se_log_ror^2
    )
  model <- metafor::rma.mv(
    yi = log_ror, V = var_log_ror,
    random = list(~1 | source_study_id, ~1 | pair_id),
    data = model_data, method = "REML"
  )
  prediction <- predict(model, transf = exp)
  tau2_total <- sum(model$sigma2)
  typical_sampling_variance <- 1 / mean(1 / model_data$var_log_ror)
  list(
    data = model_data,
    model = model,
    summary = tibble(
      n = nrow(model_data),
      source_studies = n_distinct(model_data$source_study_id),
      pooled_log_ror = as.numeric(coef(model)),
      pooled_ror = exp(as.numeric(coef(model))),
      ci_lower = exp(model$ci.lb),
      ci_upper = exp(model$ci.ub),
      prediction_interval_lower = prediction$pi.lb,
      prediction_interval_upper = prediction$pi.ub,
      tau2_source_study = model$sigma2[[1]],
      tau2_pair = model$sigma2[[2]],
      tau2_total = tau2_total,
      i2_percent = 100 * tau2_total / (tau2_total + typical_sampling_variance),
      mean_abs_log_ror = mean(abs(model_data$log_ror))
    )
  )
}

scaled_vanzwet_prior <- function(scale) {
  vanzwet_prior |>
    mutate(
      snr_sd = snr_sd * scale,
      z_sd = sqrt(1 + snr_sd^2),
      shrink_factor = snr_sd^2 / (1 + snr_sd^2)
    )
}

prior_scenarios <- tibble(
  prior_specification = c(
    "0.5x van Zwet (stronger)", "0.75x van Zwet", "1x van Zwet (primary)",
    "1.5x van Zwet", "2x van Zwet", "4x van Zwet (weaker)", "No regularisation"
  ),
  snr_scale = c(0.5, 0.75, 1, 1.5, 2, 4, NA_real_),
  scenario_order = 1:7
)

summarise_claims <- function(base, subset_label) {
  bind_rows(
    base |>
      filter(p_non_null_tte >= 0.80) |>
      summarise(
        Claim = "Meaningful benefit or harm", n = n(),
        support_gt_50 = sum(rct_same_tte_direction_prob > 0.50),
        support_ge_80 = sum(rct_same_tte_direction_prob >= 0.80),
        median_support = median(rct_same_tte_direction_prob)
      ),
    base |>
      filter(tte_p_null >= 0.80) |>
      summarise(
        Claim = "Practical null", n = n(),
        support_gt_50 = sum(rct_p_null > 0.50),
        support_ge_80 = sum(rct_p_null >= 0.80),
        median_support = median(rct_p_null)
      )
  ) |>
    mutate(Subset = subset_label, .before = 1)
}

make_prior_sensitivity <- function(data, unshrunk) {
  pair_level <- pmap_dfr(prior_scenarios, function(
    prior_specification, snr_scale, scenario_order
  ) {
    result <- if (is.na(snr_scale)) unshrunk else make_pair_probs(
      data, "raw", "van_zwet", rct_prior = scaled_vanzwet_prior(snr_scale)
    )
    result |>
      mutate(
        prior_specification = prior_specification,
        snr_scale = snr_scale,
        scenario_order = scenario_order
      )
  })
  summary <- pair_level |>
    group_by(prior_specification, snr_scale, scenario_order) |>
    group_modify(~ bind_rows(
      summarise_claims(.x, "All pairs"),
      summarise_claims(filter(.x, close_emulation == 1), "Close emulations")
    )) |>
    ungroup() |>
    arrange(match(Subset, c("All pairs", "Close emulations")), scenario_order,
            match(Claim, c("Meaningful benefit or harm", "Practical null")))
  list(pair_level = pair_level, summary = summary)
}

collect_metrics <- function(data, primary, unshrunk, ror_overall, ror_close) {
  primary_summary <- support_table_numeric(primary, "TTE")
  unshrunk_summary <- support_table_numeric(unshrunk, "TTE")
  close_summary <- support_table_numeric(filter(primary, close_emulation == 1), "TTE")
  pick <- function(table, pattern) filter(table, question == pattern)
  p_dir <- pick(primary_summary, "TTE P(meaningful effect) ≥80%")
  p_null <- pick(primary_summary, "TTE P(practical null) ≥80%")
  u_dir <- pick(unshrunk_summary, "TTE P(meaningful effect) ≥80%")
  u_null <- pick(unshrunk_summary, "TTE P(practical null) ≥80%")
  c_dir <- pick(close_summary, "TTE P(meaningful effect) ≥80%")
  c_null <- pick(close_summary, "TTE P(practical null) ≥80%")
  ror_o <- ror_overall$summary
  ror_c <- ror_close$summary
  average_effect_practical_null <- abs(0.5 * (data$log_tte + data$log_rct)) < delta_primary
  absolute_log_ror <- abs(data$log_tte - data$log_rct)
  tibble(
    metric_id = c(
      "n_pairs", "n_source_studies", "n_close_emulations",
      "primary_directional_n", "primary_directional_support_gt50",
      "primary_directional_support_ge80", "primary_null_n",
      "primary_null_support_gt50", "primary_null_support_ge80",
      "primary_strong_support_gap_pp", "unshrunk_directional_support_ge80",
      "unshrunk_null_support_ge80", "unshrunk_strong_support_gap_pp",
      "close_directional_n", "close_directional_support_ge80",
      "close_null_n", "close_null_support_ge80",
      "ror_overall_pooled", "ror_overall_ci_lower", "ror_overall_ci_upper",
      "ror_overall_pi_lower", "ror_overall_pi_upper",
      "ror_overall_tau2_source_study", "ror_overall_tau2_pair",
      "ror_overall_tau2", "ror_overall_i2", "ror_overall_mean_abs_log",
      "ror_close_pooled", "ror_close_ci_lower", "ror_close_ci_upper",
      "ror_close_pi_lower", "ror_close_pi_upper",
      "ror_close_tau2_source_study", "ror_close_tau2_pair",
      "ror_close_tau2", "ror_close_i2", "ror_close_mean_abs_log",
      "average_effect_null_n", "average_effect_nonnull_n",
      "average_effect_null_mean_abs_log_ror", "average_effect_nonnull_mean_abs_log_ror",
      "average_effect_null_relative_deviation_pct",
      "average_effect_nonnull_relative_deviation_pct"
    ),
    value = c(
      nrow(data), n_distinct(data$source_study_id), sum(data$close_emulation),
      p_dir$n, p_dir$support_gt_50, p_dir$support_ge_80,
      p_null$n, p_null$support_gt_50, p_null$support_ge_80,
      round(100 * (p_null$support_ge_80 / p_null$n - p_dir$support_ge_80 / p_dir$n)),
      u_dir$support_ge_80, u_null$support_ge_80,
      round(100 * (u_null$support_ge_80 / u_null$n - u_dir$support_ge_80 / u_dir$n)),
      c_dir$n, c_dir$support_ge_80, c_null$n, c_null$support_ge_80,
      ror_o$pooled_ror, ror_o$ci_lower, ror_o$ci_upper,
      ror_o$prediction_interval_lower, ror_o$prediction_interval_upper,
      ror_o$tau2_source_study, ror_o$tau2_pair, ror_o$tau2_total,
      ror_o$i2_percent, ror_o$mean_abs_log_ror,
      ror_c$pooled_ror, ror_c$ci_lower, ror_c$ci_upper,
      ror_c$prediction_interval_lower, ror_c$prediction_interval_upper,
      ror_c$tau2_source_study, ror_c$tau2_pair, ror_c$tau2_total,
      ror_c$i2_percent, ror_c$mean_abs_log_ror,
      sum(average_effect_practical_null), sum(!average_effect_practical_null),
      mean(absolute_log_ror[average_effect_practical_null]),
      mean(absolute_log_ror[!average_effect_practical_null]),
      100 * (exp(mean(absolute_log_ror[average_effect_practical_null])) - 1),
      100 * (exp(mean(absolute_log_ror[!average_effect_practical_null])) - 1)
    )
  )
}

build_analysis_outputs <- function(paths) {
  ensure_output_dirs(paths)
  data <- read_analysis_input(paths)
  primary <- make_pair_probs(data, "raw", "van_zwet")
  unshrunk <- make_pair_probs(data, "raw", "raw")
  prior <- make_prior_sensitivity(data, unshrunk)
  ror_overall <- fit_ror(data)
  ror_close <- fit_ror(filter(data, close_emulation == 1))
  set.seed(20260605)
  ordered <- data |>
    mutate(observed_log_ror = log_tte - log_rct) |>
    arrange(observed_log_ror) |>
    mutate(plot_order = row_number())
  permutation <- sample.int(nrow(ordered))
  permuted <- ordered |>
    mutate(log_tte = log_tte[permutation], se_tte = se_tte[permutation])
  ror_permuted <- fit_ror(permuted)
  ror_summary <- bind_rows(
    ror_overall$summary |> mutate(dataset = "Correct TTE-RCT assignment"),
    ror_close$summary |> mutate(dataset = "Close emulations"),
    ror_permuted$summary |> mutate(dataset = "Random TTE assignment")
  ) |>
    select(dataset, everything())
  write_csv(data, file.path(paths$data, "analysis_input_with_log_effects.csv"))
  write_csv(primary, file.path(paths$data, "pair_probabilities_primary.csv"))
  write_csv(unshrunk, file.path(paths$data, "pair_probabilities_no_shrinkage.csv"))
  write_csv(prior$pair_level, file.path(paths$data, "prior_sensitivity_pair_level.csv"))
  write_csv(prior$summary, file.path(paths$data, "prior_sensitivity_summary.csv"))
  write_csv(ror_summary, file.path(paths$data, "ror_summary.csv"))
  write_csv(tibble(pair_id = ordered$pair_id, permuted_row = permutation),
            file.path(paths$data, "figure_3_permutation_map.csv"))
  metrics <- collect_metrics(data, primary, unshrunk, ror_overall, ror_close)
  write_csv(metrics, file.path(paths$data, "analysis_metrics.csv"))
  invisible(list(
    data = data, primary = primary, unshrunk = unshrunk,
    prior = prior, ror_summary = ror_summary, metrics = metrics
  ))
}
