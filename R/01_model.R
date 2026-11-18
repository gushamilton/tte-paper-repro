# Meta-regression of TTE on trial effects in the 106 pairs: main-text results, table S3 and leave-one-study-out validation.
source("R/functions.R")
d <- read_pairs("data/pairs_106.csv"); sink("output/01_model.txt", split = TRUE)

say("== Emulation-trial pairs")
say("%d pairs from %d studies", nrow(d), length(unique(d$study_id)))
for (a in c("Cardiometabolic", "Other", "Oncology")) say("  %s: %d pairs, %d studies", a, sum(d$area == a), length(unique(d$study_id[d$area == a])))
say("median SE: RCT %.2f, TTE %.2f", median(d$sr), median(d$st))
say("TTE favours first-listed treatment: %d (%.0f%%); TTE 95%% CI excludes 1: %d (%.0f%%)", sum(d$t < 0), 100 * mean(d$t < 0), sum(abs(d$t) / d$st > 1.96), 100 * mean(abs(d$t) / d$st > 1.96))
say("agreement with reported SEs: %d/106 (%.0f%%); mean difference TTE - RCT %.2f", sum(agrees(d, d$st)), 100 * mean(agrees(d, d$st)), mean(d$t - d$r))

say("\n== Models (table S3)")
M <- list("No additional error" = character(0), "Constant error only" = "tau",
  "Constant error + shift" = c("tau", "a"), "Constant error + scale" = c("tau", "beta"), "Constant error + step away from null" = c("tau", "c"),
  "Constant error + shift + scale" = c("tau", "a", "beta"), "Constant error + scale + step" = c("tau", "beta", "c"),
  "Constant + proportional error (primary)" = c("tau", "lambda"), "Proportional only" = "lambda",
  "Power function of SE" = c("tau", "gamma"),
  "Primary + shift" = c("tau", "lambda", "a"), "Primary + scale" = c("tau", "lambda", "beta"), "Primary + shift + scale" = c("tau", "lambda", "a", "beta"))
F <- lapply(M, function(m) fit_model(d, m))
tab <- do.call(rbind, lapply(names(F), function(n) { f <- F[[n]]
  data.frame(model = n, parameters = f$k, log_likelihood = round(-f$nll, 2), dBIC = round(f$bic - F[["Constant error only"]]$bic, 2),
    shift_a = if ("a" %in% M[[n]]) round(f$a, 3) else NA, scale_beta = if ("beta" %in% M[[n]]) round(f$beta, 2) else NA,
    step_c = if ("c" %in% M[[n]]) round(f$c, 3) else NA, tau = round(f$tau, 3), lambda = round(f$lambda, 2), gamma = if ("gamma" %in% M[[n]]) round(f$gamma, 2) else NA) }))
print(tab, row.names = FALSE); write.csv(tab, "output/table_S3.csv", row.names = FALSE)

C <- F[["Constant error only"]]; P <- F[["Constant + proportional error (primary)"]]
say("\nconstant error: tau %.3f (95%% CI %s); mu %.3f, omega %.3f; LR vs no additional error %.1f, P %.1e",
    C$tau, paste(fmt(profile_ci(d, C, "log_tau", seq(0.10, 0.32, 0.005)), 3), collapse = " to "), C$mu, C$omega, lr_test(F[[1]], C, TRUE)[1], lr_test(F[[1]], C, TRUE)[2])
for (n in c("Constant error + shift", "Constant error + scale")) { t <- lr_test(C, F[[n]]); say("%s: LR %.2f, P %.2f", n, t[1], t[2]) }
say("  shift 95%% CI %s; scale 95%% CI %s", paste(fmt(profile_ci(d, F[["Constant error + shift"]], "a", seq(-0.2, 0.1, 0.0025)), 3), collapse = " to "),
    paste(fmt(profile_ci(d, F[["Constant error + scale"]], "beta", seq(0.8, 1.8, 0.005)), 2), collapse = " to "))

say("\n== Primary model: constant + proportional error")
t <- lr_test(C, P, TRUE); tci <- profile_ci(d, P, "log_tau", seq(0, 0.2, 0.0005)); lci <- profile_ci(d, P, "log_lambda", seq(1.2, 2.7, 0.001))
say("LR vs constant error %.1f, P %.1e; dAIC %.1f; dBIC %.1f", t[1], t[2], 2 * (P$nll - C$nll) + 2, P$bic - C$bic)
say("tau %.3f (95%% CI %.3f to %.3f); lambda %.3f (%.3f to %.3f)", P$tau, tci[1], tci[2], P$lambda, lci[1], lci[2])
say("total uncertainty = sqrt(1 + lambda^2) = %.2f times the reported SE (%.2f to %.2f)", sqrt(1 + P$lambda^2), sqrt(1 + lci[1]^2), sqrt(1 + lci[2]^2))
for (n in c("Primary + shift", "Primary + scale")) { t <- lr_test(P, F[[n]]); say("%s: estimate %.2f, LR P %.3f", n, if (grepl("shift", n)) F[[n]]$a else F[[n]]$beta, t[2]) }
B <- F[["Primary + shift + scale"]]; t <- lr_test(P, B)
say("both terms: ratio of ratios %.2f (95%% CI %s), slope %.2f (%s); LR %.2f on 2 df, P %.2f",
    exp(B$a), paste(fmt(exp(profile_ci(d, B, "a", seq(-0.15, 0.08, 0.0005)))), collapse = " to "),
    B$beta, paste(fmt(profile_ci(d, B, "beta", seq(0.55, 1.2, 0.001))), collapse = " to "), t[1], t[2])
saveRDS(P, "output/primary_model.rds")

say("\n== Calibrated confidence intervals (106 pairs)")
cs <- cal_se(d$st, P); k <- sum(agrees(d, cs)); ci <- binom.test(k, 106)$conf.int
say("median TTE SE %.3f -> %.3f; calibrated intervals a median of %.1f times wider", median(d$st), median(cs), median(cs / d$st))
say("agreement with calibrated SEs: %d/106 (%.0f%%, 95%% CI %.0f%% to %.0f%%)", k, 100 * k / 106, 100 * ci[1], 100 * ci[2])
say("TTE 95%% CI excludes 1: %d reported, %d calibrated", sum(abs(d$t) / d$st > 1.96), sum(abs(d$t) / cs > 1.96))
say("narrowest possible calibrated interval: estimate x %.2f to x %.2f", exp(-1.96 * P$tau), exp(1.96 * P$tau))

say("\n== Leave-one-study-out validation")
loso <- lapply(unique(d$study_id), function(s) { tr <- d[d$study_id != s, ]; te <- d[d$study_id == s, ]
  fp <- fit_model(tr); fc <- fit_model(tr, "tau")
  list(tau = fp$tau, lambda = fp$lambda, tau_c = fc$tau, agree = sum(agrees(te, cal_se(te$st, fp))), agree_c = sum(agrees(te, cal_se(te$st, fc))),
       dlpd = sum(log_pred(te, fp) - log_pred(te, fc))) })
g <- function(x) sapply(loso, `[[`, x); dl <- unlist(lapply(loso, `[[`, "dlpd"))
say("primary: agreement %d/106 (%.0f%%); tau %.2f to %.2f; lambda %.2f to %.2f", sum(g("agree")), 100 * sum(g("agree")) / 106, min(g("tau")), max(g("tau")), min(g("lambda")), max(g("lambda")))
say("constant error: agreement %d/106 (%.0f%%); tau %.3f to %.3f", sum(g("agree_c")), 100 * sum(g("agree_c")) / 106, min(g("tau_c")), max(g("tau_c")))
say("log predictive density, primary vs constant error: %.1f (SE across studies %.1f)", sum(dl), sqrt(length(dl)) * sd(dl))
sink()
