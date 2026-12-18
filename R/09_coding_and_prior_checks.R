# Sensitivity checks added for V19:
#   1. Coding-invariance of primary calibration parameters (tau, lambda) under 200 random sign-flips,
#      strictly sign-invariant (mu = 0) model, selective inversion (Sterne 2018 artifact), and
#      coding-invariant exaggeration tests (primary + scale, primary + step away from null).
#   2. Agreement, posterior SD, and RMSE when applying the Cochrane prior with and without calibration
#      in the 106 training pairs and 26 validation pairs.

source("R/functions.R")
d   <- read_pairs("data/pairs_106.csv")
d26 <- read_pairs("data/pairs_new_26.csv")
P   <- readRDS("output/primary_model.rds")
PR  <- readRDS("output/cochrane_prior.rds")

sink("output/09_coding_and_prior_checks.txt", split = TRUE)

say("== 1. Coding-invariance of primary model (200 random sign-flips)")
set.seed(2026)
rnd <- t(replicate(200, {
  s <- sample(c(-1, 1), nrow(d), replace = TRUE)
  df <- d; df$r <- s * d$r; df$t <- s * d$t
  fp <- fit_model(df, c("tau", "lambda"))
  fab <- fit_model(df, c("tau", "lambda", "a", "beta"))
  cs <- cal_se(df$st, fp)
  c(tau = fp$tau, lambda = fp$lambda, mult = sqrt(1 + fp$lambda^2),
    agree = 100 * mean(agrees(df, cs)), ror = exp(fab$a), slope = fab$beta)
}))
qs <- rbind(
  apply(rnd, 2, quantile, probs = c(0, 0.05, 0.25, 0.50, 0.75, 0.95, 1)),
  mean = colMeans(rnd),
  sd   = apply(rnd, 2, sd)
)
print(round(qs, 4))

say("\n== Strictly sign-invariant primary model (mu = 0)")
nll_mu0 <- function(par, df) {
  om2 <- exp(2 * par[1]); tau2 <- exp(2 * par[2]); lam2 <- exp(2 * par[3])
  vr <- om2 + df$sr^2; vt <- om2 + (1 + lam2) * df$st^2 + tau2; cv <- om2
  det <- vr * vt - cv^2
  -sum(-log(2 * pi) - 0.5 * log(det) - 0.5 * (vt * df$r^2 - 2 * cv * df$r * df$t + vr * df$t^2) / det)
}
f_mu0 <- optim(c(log(0.3), log(0.1), log(1.8)), nll_mu0, df = d, method = "BFGS")
mu0_tau <- exp(f_mu0$par[2]); mu0_lam <- exp(f_mu0$par[3])
mu0_agree <- 100 * mean(abs(d$t - d$r) / sqrt((1 + mu0_lam^2) * d$st^2 + mu0_tau^2 + d$sr^2) < 1.96)
say("mu=0: tau %.4f, lambda %.4f, mult %.3f, calibrated agreement %.1f%%",
    mu0_tau, mu0_lam, sqrt(1 + mu0_lam^2), mu0_agree)

say("\n== Coding-invariant exaggeration tests on primary model")
f_p_step  <- fit_model(d, c("tau", "lambda", "c"))
f_p_scale <- fit_model(d, c("tau", "lambda", "beta"))
say("Primary + scale: beta %.3f, LR %.2f, P %.3f (tau %.3f, lambda %.3f)",
    f_p_scale$beta, lr_test(P, f_p_scale)[1], lr_test(P, f_p_scale)[2], f_p_scale$tau, f_p_scale$lambda)
say("Primary + step:  c %.4f, LR %.2f, P %.3f (tau %.3f, lambda %.3f)",
    f_p_step$c, lr_test(P, f_p_step)[1], lr_test(P, f_p_step)[2], f_p_step$tau, f_p_step$lambda)

say("\n== Selective inversion artifact check (Sterne 2018)")
for (nm in c("TTE", "RCT")) {
  df <- d
  s <- if (nm == "TTE") ifelse(d$t > 0, -1, 1) else ifelse(d$r > 0, -1, 1)
  df$r <- s * d$r; df$t <- s * d$t
  fp  <- fit_model(df, c("tau", "lambda"))
  fab <- fit_model(df, c("tau", "lambda", "a", "beta"))
  say("Selective inversion on %s (<1): primary tau %.3f, lambda %.3f | +a+beta ROR %.2f, slope %.2f",
      nm, fp$tau, fp$lambda, exp(fab$a), fab$beta)
}

say("\n== 2. Cochrane prior agreement and RMSE check (106 training & 26 validation pairs)")
eval_prior <- function(df, label) {
  cs <- cal_se(df$st, P)
  get_ms <- function(y, se, prior) {
    v <- pmax(prior$sd, 1e-6)^2; w <- prior$w * dnorm(y, 0, sqrt(v + se^2)); w <- w / sum(w)
    m <- v / (v + se^2) * y; s2 <- v * se^2 / (v + se^2)
    pm <- sum(w * m); pv <- sum(w * (s2 + (m - pm)^2))
    c(mean = pm, sd = sqrt(pv))
  }
  pp_agr <- function(y, se) {
    sapply(seq_len(nrow(df)), function(i) {
      v <- pmax(PR$all$sd, 1e-6)^2; w <- PR$all$w * dnorm(y[i], 0, sqrt(v + se[i]^2)); w <- w / sum(w)
      m <- v / (v + se[i]^2) * y[i]; s <- sqrt(v * se[i]^2 / (v + se[i]^2) + df$sr[i]^2)
      p <- sum(w * pnorm(df$r[i], m, s))
      p >= 0.025 && p <= 0.975
    })
  }
  ms_u <- t(sapply(seq_len(nrow(df)), function(i) get_ms(df$t[i], df$st[i], PR$all)))
  ms_c <- t(sapply(seq_len(nrow(df)), function(i) get_ms(df$t[i], cs[i], PR$all)))
  rmse <- function(est) sqrt(mean((est - df$r)^2))

  data.frame(
    dataset = label,
    n = nrow(df),
    method = c("Reported SE (flat prior)", "Reported SE + Cochrane prior",
               "Calibrated SE (flat prior)", "Calibrated SE + Cochrane prior"),
    agreement_pct = round(100 * c(
      mean(agrees(df, df$st)), mean(pp_agr(df$t, df$st)),
      mean(agrees(df, cs)),    mean(pp_agr(df$t, cs))
    ), 1),
    median_se_or_post_sd = round(c(median(df$st), median(ms_u[, 2]), median(cs), median(ms_c[, 2])), 3),
    rmse_vs_rct = round(c(rmse(df$t), rmse(ms_u[, 1]), rmse(df$t), rmse(ms_c[, 1])), 3)
  )
}
t7 <- rbind(eval_prior(d, "Training (106)"), eval_prior(d26, "Validation (26)"))
print(t7, row.names = FALSE)
write.csv(t7, "output/table_S7_prior_agreement.csv", row.names = FALSE)
sink()
