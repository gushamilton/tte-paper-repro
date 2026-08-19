ink <- "#24313F"
grid <- "#D9E0E7"
blue <- "#3486BF"
low <- "#B24742"
mid <- "#D78B2D"
high <- "#23866B"

theme_paper <- function(base_size = 11) {
  theme_minimal(base_family = "sans", base_size = base_size) +
    theme(
      plot.title.position = "plot",
      plot.title = element_text(face = "bold", colour = ink),
      plot.subtitle = element_text(colour = "#596775", margin = margin(b = 7)),
      plot.caption = element_text(colour = "#596775", hjust = 0),
      axis.title = element_text(colour = ink),
      axis.text = element_text(colour = ink),
      strip.text = element_text(face = "bold", colour = ink),
      strip.background = element_rect(fill = "#EEF2F6", colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = grid, linewidth = 0.3),
      legend.position = "bottom",
      legend.title = element_text(face = "bold")
    )
}

save_paper_plot <- function(plot, directory, stem, width, height, dpi = 300) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(directory, paste0(stem, ".png")), plot,
         width = width, height = height, dpi = dpi, bg = "white")
  pdf_device <- if (identical(Sys.info()[["sysname"]], "Darwin")) {
    function(filename, width, height, bg, ...) {
      grDevices::quartz(file = filename, type = "pdf", width = width,
                        height = height, bg = bg, ...)
    }
  } else {
    grDevices::pdf
  }
  ggsave(file.path(directory, paste0(stem, ".pdf")), plot,
         width = width, height = height, device = pdf_device, bg = "white")
}

prob_bin <- function(x) {
  factor(case_when(
    x < 0.50 ~ "<50%", x < 0.80 ~ "50-80%", TRUE ~ "≥80%"
  ), levels = c("<50%", "50-80%", "≥80%"))
}

make_claim_strip_data <- function(base, method_label) {
  bind_rows(
    base |>
      filter(p_non_null_tte >= 0.80) |>
      transmute(pair_id, claim = "Meaningful benefit or harm",
                rct_probability = rct_same_tte_direction_prob),
    base |>
      filter(tte_p_null >= 0.80) |>
      transmute(pair_id, claim = "Practical null", rct_probability = rct_p_null)
  ) |>
    mutate(
      claim = factor(claim, levels = c("Meaningful benefit or harm", "Practical null")),
      method = method_label,
      support = prob_bin(rct_probability)
    )
}

make_figure_01 <- function(paths, built) {
  simulate_trial_log_or <- function(n_per_trial = 2000, control_risk = 0.10,
                                    true_or = 1) {
    n0 <- n_per_trial / 2
    n1 <- n_per_trial / 2
    p1 <- (true_or * control_risk) / (1 - control_risk + true_or * control_risk)
    cases_treated <- rbinom(1000, n1, p1)
    cases_control <- rbinom(1000, n0, control_risk)
    log(((cases_treated + 0.5) / (n1 - cases_treated + 0.5)) /
          ((cases_control + 0.5) / (n0 - cases_control + 0.5)))
  }
  set.seed(20260605)
  simulations <- tibble(
    log_or = c(simulate_trial_log_or(true_or = 1),
               simulate_trial_log_or(true_or = 1.2)),
    scenario = rep(c("True OR = 1.00", "True OR = 1.20"), each = 1000)
  )
  plot <- ggplot(simulations, aes(log_or, fill = scenario)) +
    geom_histogram(aes(y = after_stat(density)), bins = 38, alpha = 0.58,
                   position = "identity", colour = NA) +
    geom_vline(xintercept = 0, colour = "#335C99", linetype = "dashed",
               linewidth = 0.55) +
    geom_vline(xintercept = log(1.2), colour = "#B65E23", linetype = "dashed",
               linewidth = 0.55) +
    scale_fill_manual(values = c(
      "True OR = 1.00" = "#7FA4C8", "True OR = 1.20" = "#F0A45B"
    )) +
    labs(x = "Estimated ln(odds ratio)", y = "Density", fill = "Simulation scenario") +
    theme_paper()
  save_paper_plot(plot, paths$figures, "figure_01_simulated_rcts", 7.2, 4.6)
}

fisher_ci <- function(r, n, level = 0.95) {
  z <- atanh(r)
  se <- 1 / sqrt(n - 3)
  critical <- qnorm(1 - (1 - level) / 2)
  tanh(c(z - critical * se, z + critical * se))
}

make_figure_02 <- function(paths, built) {
  plot_data <- built$primary |>
    mutate(
      rct_benefit_log = benefit_direction * log_rct,
      tte_benefit_log = benefit_direction * log_tte,
      practical_null = tte_p_null >= 0.80,
      panel = factor(
        if_else(practical_null,
                "A. TTE P(practical null) ≥80%", "B. All other pairs"),
        levels = c("A. TTE P(practical null) ≥80%", "B. All other pairs")
      ),
      point_group = if_else(practical_null, "TTE practical null claim", "All other pairs")
    )
  summary <- plot_data |>
    group_by(panel) |>
    group_modify(function(.x, .y) {
      correlation <- cor(.x$rct_benefit_log, .x$tte_benefit_log)
      interval <- fisher_ci(correlation, nrow(.x))
      tibble(
        n = nrow(.x), pearson_r = correlation,
        pearson_ci_lower = interval[[1]], pearson_ci_upper = interval[[2]],
        label = sprintf("n = %d\nPearson r = %.3f\n95%% CI %.3f to %.3f",
                        nrow(.x), correlation, interval[[1]], interval[[2]])
      )
    }) |>
    ungroup()
  write_csv(summary, file.path(paths$data, "figure_02_pearson_summary.csv"))
  axis_limit <- range(c(plot_data$rct_benefit_log, plot_data$tte_benefit_log), finite = TRUE)
  axis_limit <- axis_limit + c(-1, 1) * diff(axis_limit) * 0.07
  plot <- ggplot(plot_data, aes(rct_benefit_log, tte_benefit_log)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                linewidth = 0.55, colour = "#7A8699") +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                linewidth = 0.85, colour = "#1F78B4") +
    geom_point(aes(fill = point_group, colour = point_group), shape = 21,
               size = 2.5, stroke = 0.35, alpha = 0.9) +
    geom_label(
      data = summary, aes(label = label),
      x = axis_limit[[1]] + diff(axis_limit) * 0.04,
      y = axis_limit[[2]] - diff(axis_limit) * 0.04,
      hjust = 0, vjust = 1, inherit.aes = FALSE, family = "sans", size = 3.2,
      linewidth = 0, fill = alpha("white", 0.92), colour = ink
    ) +
    facet_wrap(~panel, nrow = 1) +
    coord_equal(xlim = axis_limit, ylim = axis_limit, expand = FALSE) +
    scale_fill_manual(values = c(
      "TTE practical null claim" = "#7BAE9B", "All other pairs" = "#4D89C7"
    )) +
    scale_colour_manual(values = c(
      "TTE practical null claim" = "#497E6A", "All other pairs" = "#2F5F8F"
    )) +
    labs(x = "RCT benefit-oriented ln effect", y = "TTE benefit-oriented ln effect",
         fill = NULL, colour = NULL) +
    theme_paper()
  save_paper_plot(plot, paths$figures, "figure_02_practical_null_pearson", 9.2, 4.8)
}

make_figure_03 <- function(paths, built) {
  ordered <- built$input |>
    mutate(observed_log_ror = log_tte - log_rct) |>
    arrange(observed_log_ror) |>
    mutate(plot_order = row_number())
  permutation <- read_csv(file.path(paths$data, "figure_3_permutation_map.csv"),
                          show_col_types = FALSE)$permuted_row
  observed <- fit_ror(ordered)
  permuted <- fit_ror(ordered |>
                        mutate(log_tte = log_tte[permutation], se_tte = se_tte[permutation]))
  summary <- bind_rows(
    observed$summary |> mutate(dataset = "Correct TTE-RCT assignment"),
    permuted$summary |> mutate(dataset = "Random TTE assignment")
  )
  points <- bind_rows(
    observed$data |> mutate(dataset = "Correct TTE-RCT assignment"),
    permuted$data |> mutate(dataset = "Random TTE assignment")
  ) |>
    mutate(
      ror = exp(log_ror), ror_ci_lower = exp(log_ror - 1.96 * se_log_ror),
      ror_ci_upper = exp(log_ror + 1.96 * se_log_ror), is_summary = FALSE
    )
  pooled <- summary |>
    transmute(dataset, plot_order = -4, ror = pooled_ror,
              ror_ci_lower = ci_lower, ror_ci_upper = ci_upper, is_summary = TRUE)
  plot_data <- bind_rows(
    points |> select(dataset, plot_order, ror, ror_ci_lower, ror_ci_upper, is_summary),
    pooled
  )
  plot <- ggplot(plot_data, aes(ror, plot_order)) +
    geom_vline(xintercept = 1, linewidth = 0.4, linetype = "dashed") +
    geom_errorbar(aes(xmin = pmax(ror_ci_lower, 0.05), xmax = pmin(ror_ci_upper, 20)),
                  orientation = "y", width = 0, linewidth = 0.28,
                  colour = "#5C626A", alpha = 0.6) +
    geom_point(aes(shape = is_summary, size = is_summary), colour = "#155F82") +
    facet_wrap(~dataset, ncol = 2) +
    scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 10), labels = label_number()) +
    scale_y_continuous(breaks = -4, labels = "Pooled") +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
    scale_size_manual(values = c(`FALSE` = 1, `TRUE` = 3), guide = "none") +
    coord_cartesian(xlim = c(0.08, 12), clip = "off") +
    labs(x = "Ratio of ratios, TTE/RCT", y = NULL) +
    theme_paper() + theme(panel.grid.major.y = element_blank())
  save_paper_plot(plot, paths$figures, "figure_03_ror_observed_vs_permuted", 12, 7.2)
}

make_distribution <- function(label, mu, sd) {
  x <- seq(-0.85, 0.85, length.out = 900)
  tibble(
    source = label, x = x, y = dnorm(x, mu, sd),
    region = factor(if_else(
      x < -delta_primary, "Harm", if_else(x <= delta_primary, "Practical null", "Benefit")
    ), levels = c("Harm", "Practical null", "Benefit"))
  )
}

make_figure_04 <- function(paths, built) {
  distributions <- bind_rows(
    make_distribution("TTE estimate", 0.43, 0.18),
    make_distribution("RCT estimate", 0.08, 0.21)
  )
  labels <- distributions |>
    summarise(y = max(y), .by = source) |>
    mutate(x = if_else(source == "TTE estimate", 0.43, 0.08),
           label = if_else(source == "TTE estimate", "TTE", "RCT"))
  probability_labels <- distributions |>
    group_by(source, region) |>
    summarise(probability = sum(y) * first(diff(sort(unique(distributions$x)))),
              .groups = "drop") |>
    mutate(
      x = recode(as.character(region), Harm = -0.47, `Practical null` = 0, Benefit = 0.47),
      y = 0.30, label = paste0(region, "\n", percent(probability, accuracy = 1))
    )
  panel_a <- ggplot(distributions, aes(x, y, fill = region)) +
    geom_area(alpha = 0.58, colour = NA) +
    geom_line(linewidth = 0.85, colour = ink) +
    geom_vline(xintercept = c(-delta_primary, delta_primary), linetype = "22",
               linewidth = 0.5, colour = "#3F4A54") +
    geom_text(data = labels, aes(x = x, y = y + 0.22, label = label),
              inherit.aes = FALSE, fontface = "bold", size = 3.6, colour = ink) +
    geom_text(data = probability_labels, aes(x = x, y = y, label = label),
              inherit.aes = FALSE, size = 2.8, lineheight = 0.94, colour = ink) +
    facet_wrap(~source, ncol = 1) +
    scale_fill_manual(values = c(
      Harm = low, `Practical null` = "#B8B8B8", Benefit = high
    )) +
    labs(title = "A. Convert each estimate into probabilities",
         x = "Benefit-oriented ln effect", y = NULL, fill = NULL) +
    theme_paper(10.5) +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          panel.grid.major.y = element_blank(), legend.position = "none")
  bar_data <- bind_rows(
    built$primary |>
      filter(p_non_null_tte >= 0.80) |>
      transmute(claim = "Meaningful benefit or harm",
                support = prob_bin(rct_same_tte_direction_prob)),
    built$primary |>
      filter(tte_p_null >= 0.80) |>
      transmute(claim = "Practical null", support = prob_bin(rct_p_null))
  ) |>
    count(claim, support, .drop = FALSE) |>
    group_by(claim) |>
    mutate(proportion = n / sum(n)) |>
    ungroup()
  panel_b <- ggplot(bar_data, aes(proportion, claim, fill = support)) +
    geom_col(width = 0.55, colour = "white") +
    geom_text(aes(label = if_else(
      proportion >= 0.10, paste0(n, " (", percent(proportion, accuracy = 1), ")"), ""
    )), position = position_stack(vjust = 0.5), colour = "white",
    fontface = "bold", size = 3.2) +
    scale_fill_manual(values = c("<50%" = low, "50-80%" = mid, "≥80%" = high),
                      drop = FALSE) +
    scale_x_continuous(labels = percent, limits = c(0, 1), expand = c(0, 0)) +
    labs(title = "B. Ask the conditional benchmarking question",
         x = "Share of selected pairs", y = NULL, fill = "RCT support") +
    theme_paper(10.5)
  plot <- panel_a + panel_b + plot_layout(widths = c(1, 1.1))
  save_paper_plot(plot, paths$figures, "figure_04_probability_workflow", 12, 6.1)
}

make_figure_05 <- function(paths, built) {
  plot_data <- make_claim_strip_data(built$primary, "van Zwet-regularised RCT")
  set.seed(20260721)
  plot <- ggplot(plot_data, aes(rct_probability, claim, colour = support)) +
    geom_vline(xintercept = 0.50, linetype = "dotted", colour = "#6F7C88",
               linewidth = 0.4) +
    geom_vline(xintercept = 0.80, linetype = "dashed", colour = "#6F7C88",
               linewidth = 0.4) +
    geom_boxplot(aes(group = claim), colour = "#7F8A94", fill = NA,
                 width = 0.34, outlier.shape = NA, linewidth = 0.4) +
    geom_jitter(height = 0.10, width = 0, alpha = 0.80, size = 2.25) +
    scale_colour_manual(values = c("<50%" = low, "50-80%" = mid, "≥80%" = high),
                        drop = FALSE) +
    scale_x_continuous(labels = percent, limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    labs(x = "RCT probability supporting the TTE claim", y = NULL,
         colour = "RCT support") +
    theme_paper()
  save_paper_plot(plot, paths$figures, "figure_05_primary_probability_strip", 9.5, 5.3)
}

make_figure_s01 <- function(paths, built) {
  if (!file.exists(paths$target)) stop("Missing target audit input: ", paths$target)
  targets <- read_csv(paths$target, show_col_types = FALSE) |>
    mutate(
      design_group = if_else(
        str_detect(claim_type, regex("noninferiority", ignore_case = TRUE)),
        "Non-inferiority margins", "Superiority / MCID targets"
      ),
      design_group = factor(design_group,
                            levels = c("Superiority / MCID targets", "Non-inferiority margins"))
    )
  plot <- ggplot(targets, aes(cohens_d_magnitude, fill = design_group)) +
    geom_histogram(binwidth = 0.025, boundary = 0, colour = "white") +
    geom_rug(alpha = 0.65) +
    geom_vline(xintercept = log(1.25) * sqrt(3) / pi, linetype = "dashed",
               colour = "#B22222", linewidth = 0.65) +
    facet_grid(design_group ~ ., scales = "free_y") +
    scale_fill_manual(values = c(
      "Superiority / MCID targets" = "#4776C5", "Non-inferiority margins" = "#F07C2B"
    ), guide = "none") +
    labs(x = "Prespecified target effect (Cohen's d magnitude)", y = "Number of trials",
         caption = "Dashed line: practical null boundary ln(1.25), converted to Cohen's d = 0.123.") +
    theme_paper()
  save_paper_plot(plot, paths$supplementary,
                  "figure_s01_trial_design_target_distributions", 9.5, 7)
}

make_figure_s02 <- function(paths, built) {
  margin_summary <- map_dfr(seq(1.05, 2.00, by = 0.05), function(margin_or) {
    probabilities <- make_pair_probs(built$input, "raw", "van_zwet", log(margin_or))
    bind_rows(
      probabilities |>
        filter(p_non_null_tte >= 0.80) |>
        summarise(practical_null_or = margin_or, claim = "Meaningful benefit or harm",
                  n = n(), support_ge_80 = sum(rct_same_tte_direction_prob >= 0.80),
                  proportion_supported = mean(rct_same_tte_direction_prob >= 0.80)),
      probabilities |>
        filter(tte_p_null >= 0.80) |>
        summarise(practical_null_or = margin_or, claim = "Practical null",
                  n = n(), support_ge_80 = sum(rct_p_null >= 0.80),
                  proportion_supported = mean(rct_p_null >= 0.80))
    )
  })
  write_csv(margin_summary, file.path(paths$data, "figure_s02_margin_sensitivity.csv"))
  panel_a <- ggplot(margin_summary, aes(practical_null_or, n / 106, colour = claim)) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.5) +
    geom_vline(xintercept = 1.25, linetype = "dashed") +
    scale_y_continuous(labels = percent) +
    labs(x = NULL, y = "Proportion of all pairs", title = "A. TTE claims selected",
         colour = NULL) + theme_paper()
  panel_b <- ggplot(margin_summary,
                    aes(practical_null_or, proportion_supported, colour = claim)) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.5) +
    geom_vline(xintercept = 1.25, linetype = "dashed") +
    scale_y_continuous(labels = percent, limits = c(0, 1)) +
    labs(x = "Practical null margin, odds-ratio scale",
         y = "Proportion with RCT support ≥80%", title = "B. Strong RCT support",
         colour = NULL) + theme_paper()
  plot <- panel_a / panel_b + plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
  save_paper_plot(plot, paths$supplementary,
                  "figure_s02_practical_null_margin_sensitivity", 8, 8)
}

make_figure_s03 <- function(paths, built) {
  shrinkage <- built$primary |>
    transmute(pair_id, raw_rct_effect = benefit_direction * log_rct,
              shrunk_rct_effect = rct_benefit_theta_mu, p_non_null_rct)
  limit <- range(c(shrinkage$raw_rct_effect, shrinkage$shrunk_rct_effect), finite = TRUE)
  limit <- c(-1, 1) * max(abs(limit)) * 1.05
  plot <- ggplot(shrinkage, aes(raw_rct_effect, shrunk_rct_effect)) +
    geom_abline(slope = 1, intercept = 0, linewidth = 0.45, colour = ink) +
    geom_segment(aes(xend = raw_rct_effect, yend = raw_rct_effect),
                 linewidth = 0.25, alpha = 0.18, colour = "#52616B") +
    geom_point(aes(colour = p_non_null_rct), size = 2.05, alpha = 0.88) +
    coord_equal(xlim = limit, ylim = limit) +
    scale_colour_gradient(low = "#A7B1BC", high = high, labels = percent) +
    labs(x = "Raw RCT benefit-oriented ln effect",
         y = "van Zwet-regularised RCT posterior mean", colour = "RCT P(meaningful effect)") +
    theme_paper()
  save_paper_plot(plot, paths$supplementary, "figure_s03_vanzwet_rct_shrinkage", 7.6, 6.2)
}

make_stacked_strip <- function(plot_data) {
  set.seed(20260721)
  ggplot(plot_data, aes(rct_probability, claim, colour = support)) +
    geom_vline(xintercept = 0.50, linetype = "dotted", colour = "#6F7C88",
               linewidth = 0.4) +
    geom_vline(xintercept = 0.80, linetype = "dashed", colour = "#6F7C88",
               linewidth = 0.4) +
    geom_boxplot(aes(group = interaction(claim, method)), colour = "#7F8A94",
                 fill = NA, width = 0.34, outlier.shape = NA, linewidth = 0.4) +
    geom_jitter(height = 0.10, width = 0, alpha = 0.80, size = 2.25) +
    facet_grid(method ~ .) +
    scale_colour_manual(values = c("<50%" = low, "50-80%" = mid, "≥80%" = high),
                        drop = FALSE) +
    scale_x_continuous(labels = percent, limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    labs(x = "RCT probability supporting the TTE claim", y = NULL,
         colour = "RCT support") +
    theme_paper() +
    theme(panel.spacing.y = grid::unit(1.1, "lines"),
          strip.text.y = element_text(face = "bold"))
}

make_figure_s04 <- function(paths, built) {
  plot_data <- bind_rows(
    make_claim_strip_data(built$unshrunk, "Unregularised RCT"),
    make_claim_strip_data(built$primary, "van Zwet-regularised RCT")
  ) |>
    mutate(method = factor(method, levels = c("Unregularised RCT", "van Zwet-regularised RCT")))
  save_paper_plot(make_stacked_strip(plot_data), paths$supplementary,
                  "figure_s04_shrunk_vs_unshrunk_all_pairs", 10, 6.6)
}

make_figure_s05 <- function(paths, built) {
  close_ids <- built$input |> filter(close_emulation == 1) |> pull(pair_id)
  plot_data <- bind_rows(
    make_claim_strip_data(built$unshrunk, "Unregularised RCT"),
    make_claim_strip_data(built$primary, "van Zwet-regularised RCT")
  ) |>
    filter(pair_id %in% close_ids) |>
    mutate(method = factor(method, levels = c("Unregularised RCT", "van Zwet-regularised RCT")))
  save_paper_plot(make_stacked_strip(plot_data), paths$supplementary,
                  "figure_s05_shrunk_vs_unshrunk_close_emulations", 10, 6.6)
}

make_figure_s06 <- function(paths, built) {
  plot_data <- built$prior_summary |>
    mutate(
      `Prior specification` = factor(
        prior_specification, levels = prior_scenarios$prior_specification,
        labels = c("0.5x", "0.75x", "1x\nprimary", "1.5x", "2x", "4x", "None")
      )
    ) |>
    select(Subset, Claim, `Prior specification`, support_ge_80, n, median_support) |>
    pivot_longer(c(support_ge_80, median_support), names_to = "Metric", values_to = "Value") |>
    mutate(
      Value = if_else(Metric == "support_ge_80", Value / n, Value),
      Metric = recode(Metric,
                      support_ge_80 = "Claims with RCT support ≥80%",
                      median_support = "Median RCT support"),
      Metric = factor(Metric,
                      levels = c("Claims with RCT support ≥80%", "Median RCT support"))
    )
  write_csv(plot_data, file.path(paths$data, "figure_s06_prior_sensitivity.csv"))
  plot <- ggplot(plot_data,
                 aes(`Prior specification`, Value, colour = Claim, group = Claim)) +
    geom_vline(xintercept = 3, linetype = "dashed", colour = "#7F8A94",
               linewidth = 0.45) +
    geom_line(linewidth = 0.75) + geom_point(size = 2.1) +
    facet_grid(Metric ~ Subset) +
    scale_colour_manual(values = c(
      "Meaningful benefit or harm" = blue, "Practical null" = high
    )) +
    scale_y_continuous(labels = percent, limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    labs(
      x = "Multiplier applied to each van Zwet signal-to-noise SD (None = no regularisation)",
      y = NULL, colour = "TTE claim",
      caption = paste(
        "Smaller multipliers impose stronger regularisation; the dashed line marks the primary",
        "1x prior. TTE selection is fixed using raw TTE estimates."
      )
    ) +
    theme_paper(10.2) +
    theme(axis.text.x = element_text(angle = 25, hjust = 1),
          panel.spacing = grid::unit(0.9, "lines"))
  save_paper_plot(plot, paths$supplementary,
                  "figure_s06_vanzwet_prior_sensitivity", 10, 7.6)
}

make_diagnostic_folded_bland_altman <- function(paths, built) {
  plot_data <- built$input |>
    mutate(
      average_log_effect = 0.5 * (log_tte + log_rct),
      folded_average = abs(average_log_effect),
      orientation = if_else(average_log_effect >= 0, 1, -1),
      aligned_difference = orientation * (log_tte - log_rct)
    )
  plot <- ggplot(plot_data, aes(folded_average, aligned_difference)) +
    geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.4,
               colour = "#3E6A8D") +
    geom_point(alpha = 0.75, colour = "#2F80BD", size = 1.9) +
    labs(x = "Folded average ln effect magnitude: |ln TTE + ln RCT| / 2",
         y = "Aligned difference: positive = exaggeration") +
    theme_paper()
  save_paper_plot(plot, paths$diagnostics,
                  "diagnostic_folded_bland_altman", 7.6, 4.8)
}
