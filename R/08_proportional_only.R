# Sensitivity analysis: all additional error proportional to the reported TTE standard error (tau = 0); table S6.
source("R/functions.R")
d <- read_pairs("data/pairs_106.csv"); v <- read_pairs("data/pairs_new_26.csv"); EP <- readRDS("output/cochrane_prior.rds")$all
P <- readRDS("output/primary_model.rds"); sink("output/08_proportional_only.txt", split = TRUE)
se_ci <- function(lo, hi) (log(hi) - log(lo)) / 3.92

Q <- fit_model(d, "lambda"); Q$tau <- 0
lci <- profile_ci(d, Q, "log_lambda", seq(1.5, 3.3, 0.001)); t <- lr_test(Q, P, TRUE)
say("== Proportional error only (tau = 0)")
say("lambda %.2f (95%% CI %.2f to %.2f); total uncertainty sqrt(1 + lambda^2) = %.2f times the reported SE (%.2f to %.2f)",
    Q$lambda, lci[1], lci[2], sqrt(1 + Q$lambda^2), sqrt(1 + lci[1]^2), sqrt(1 + lci[2]^2))
say("dBIC v primary %.2f; LR primary v proportional only %.2f, P %.3f (boundary)", Q$bic - P$bic, t[1], t[2])
loso <- sapply(unique(d$study_id), function(s) { tr <- d[d$study_id != s, ]; te <- d[d$study_id == s, ]
  fq <- fit_model(tr, "lambda"); fq$tau <- 0; fp <- fit_model(tr)
  c(agree = sum(agrees(te, cal_se(te$st, fq))), dlpd = sum(log_pred(te, fq) - log_pred(te, fp))) })
say("leave-one-study-out: agreement %d/106 (%.0f%%); log predictive density v primary %.1f (SE %.1f)",
    sum(loso["agree", ]), 100 * sum(loso["agree", ]) / 106, sum(loso["dlpd", ]), sqrt(ncol(loso)) * sd(loso["dlpd", ]))

## Table S6: reported, primary and proportional-only calibration
row <- function(lab, f) {
  cs <- if (is.null(f)) d$st else cal_se(d$st, f); cv <- if (is.null(f)) v$st else cal_se(v$st, f)
  ex <- sapply(list(c(.9, .85, .95), c(.9, .88, .92)), function(e) { s <- se_ci(e[2], e[3]); if (is.null(f)) return("-"); c2 <- cal_se(s, f)
    sprintf("%.2f to %.2f", e[1] * exp(-1.96 * c2), e[1] * exp(1.96 * c2)) })
  p1 <- if (is.null(f)) "-" else { s <- se_ci(.85, .95); sprintf("%.0f%%", 100 * posterior(log(.9), cal_se(s, f), EP, thr = 0)$p_below) }
  data.frame(model = lab, tau = if (is.null(f)) "-" else fmt(f$tau, 2), lambda = if (is.null(f)) "-" else fmt(f$lambda, 2),
    total_over_reported_se = if (is.null(f)) "-" else fmt(sqrt(1 + f$lambda^2), 1), dBIC_v_primary = if (is.null(f)) "-" else fmt(f$bic - P$bic, 1),
    median_widening = if (is.null(f)) "-" else sprintf("%.1f", median(cs / d$st)),
    agree_106 = sprintf("%d (%.0f%%)", sum(agrees(d, cs)), 100 * mean(agrees(d, cs))), agree_new_26 = sprintf("%d (%.0f%%)", sum(agrees(v, cv)), 100 * mean(agrees(v, cv))),
    ci_excludes_1 = sum(abs(d$t) / cs > 1.96), hr_0.90_0.85_0.95_calibrated_ci = ex[1], hr_0.90_0.85_0.95_p_any_benefit = p1, hr_0.90_0.88_0.92_calibrated_ci = ex[2])
}
s6 <- rbind(row("Reported confidence intervals", NULL), row("Constant and proportional error (primary)", P), row("Proportional error only", Q))
say("\nTable S6"); print(t(s6), quote = FALSE); write.csv(s6, "output/table_S6.csv", row.names = FALSE)
sink()
