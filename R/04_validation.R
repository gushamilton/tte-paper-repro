# Validation in the 26 new pairs, using the model estimated in the 106 original pairs; figure S4.
suppressMessages(library(ggplot2)); source("R/functions.R")
v <- read_pairs("data/pairs_new_26.csv"); P <- readRDS("output/primary_model.rds"); sink("output/04_validation.txt", split = TRUE)
b <- read_pairs("data/pairs_106.csv"); C <- fit_model(b, "tau")
cs <- cal_se(v$st, P); a0 <- agrees(v, v$st); a1 <- agrees(v, cs)
say("%d new pairs from %d studies; preprints: %d studies", nrow(v), length(unique(v$study_id)), length(unique(v$study_id[grepl("^Preprint", v$publication_type)])))
say("agreement: reported %d (%.0f%%), calibrated %d (%.0f%%)", sum(a0), 100 * mean(a0), sum(a1), 100 * mean(a1))
say("disagree after calibration: %s; agree only after calibration: %s", paste(v$trial[!a1], collapse = ", "), paste(v$trial[!a0 & a1], collapse = ", "))
say("calibrated intervals a median of %.2f times wider", median(cs / v$st))
fa <- fit_model(v); fc <- fit_model(v, "tau"); t <- lr_test(fc, fa, TRUE)
say("new pairs alone: tau %.3f, lambda %.2f; LR vs constant error %.1f, P %.5f", fa$tau, fa$lambda, t[1], t[2])
dl <- log_pred(v, P) - log_pred(v, C)
say("log predictive density, primary vs constant error (parameters from the 106 pairs): %.1f (SE %.1f)", sum(dl), sqrt(length(dl)) * sd(dl))

say("\n== Sensitivity analyses (validation set)")
sub_check <- function(lab, keep) {
  d <- v[keep, ]; r0 <- sum(agrees(d, d$st)); r1 <- sum(agrees(d, cal_se(d$st, P)))
  d_lpd <- sum(log_pred(d, P) - log_pred(d, C))
  say("  %-48s %2d pairs: %d/%d (%.0f%%) -> %d/%d (%.0f%%); delta LPD %+.1f",
      lab, nrow(d), r0, nrow(d), 100 * r0 / nrow(d), r1, nrow(d), 100 * r1 / nrow(d), d_lpd)
}
sub_check("Peer-reviewed journal articles only", grepl("^Journal article", v$publication_type))
sub_check("Excluding 7 studies with pre-Oct 2025 disclosures", v$prior_disclosure_pre_oct2025 == 0)
sub_check("Database-search hits only", !grepl("^Other methods", v$how_found))
sink()
# Figure S4
v$k <- rank(-v$r, ties.method = "first"); v$lab <- sub(" \\(.*", "", v$trial); v$lab <- sub("-Kong|-Ryan|-Chen", "", v$lab)
v$lab <- paste0(v$lab, ifelse(!a1, " *", ifelse(!a0, " †", "")))
g <- ggplot(v, aes(y = k)) + geom_vline(xintercept = 1, colour = "grey55", linetype = 2) +
  geom_segment(aes(x = exp(t - 1.96 * cs), xend = exp(t + 1.96 * cs), y = k - 0.15, yend = k - 0.15), colour = "#2166ac", alpha = 0.3, linewidth = 3) +
  geom_segment(aes(x = exp(t - 1.96 * st), xend = exp(t + 1.96 * st), y = k - 0.15, yend = k - 0.15), colour = "#2166ac", linewidth = 0.6) +
  geom_point(aes(x = exp(t), y = k - 0.15), colour = "#2166ac", size = 1.8) +
  geom_segment(aes(x = exp(r - 1.96 * sr), xend = exp(r + 1.96 * sr), y = k + 0.15, yend = k + 0.15), colour = "#d6604d", linewidth = 0.6) +
  geom_point(aes(x = exp(r), y = k + 0.15), colour = "#d6604d", shape = 15, size = 1.8) +
  scale_y_continuous(breaks = v$k, labels = v$lab, expand = c(0.02, 0.02)) + scale_x_log10(breaks = c(.1, .25, .5, 1, 2, 4, 8)) + coord_cartesian(xlim = c(0.08, 12)) +
  labs(x = "Ratio (95% CI); below 1 favours the first-listed treatment", y = NULL) + theme_paper() + theme(panel.grid.major.y = element_blank())
ggsave("output/figure_S4.png", g, width = 7, height = 8, dpi = 300)
