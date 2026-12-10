# Simulation study (table S5): 1,000 datasets of 106 pairs per scenario, simulated from the fitted primary model
# and from models in which its assumptions do not hold. Slow: about 10-20 minutes on 8 cores.
suppressMessages(library(parallel)); source("R/functions.R")
set.seed(20261115); R <- as.integer(Sys.getenv("SIM_R", "1000")); NTEST <- 2000; CORES <- if (.Platform$OS.type == "windows") 1 else max(1, detectCores() - 1)
b <- read_pairs("data/pairs_106.csv"); v <- read_pairs("data/pairs_new_26.csv")
P <- fit_model(b); C <- fit_model(b, "tau"); study <- as.integer(factor(b$study_id))

# generator: tail = df of t-distributed additional error; w = pull of the TTE towards its RCT; rho = share of error common to a source study
gen <- function(st, sr, sc, study = NULL) {
  n <- length(st); th <- rnorm(n, P$mu, P$omega); sdb <- sqrt(sc$tau^2 + sc$lam^2 * st^2)
  z <- if (is.finite(sc$tail)) rt(n, sc$tail) / sqrt(sc$tail / (sc$tail - 2)) else rnorm(n)
  if (sc$rho > 0 && !is.null(study)) z <- sqrt(sc$rho) * rnorm(max(study))[study] + sqrt(1 - sc$rho) * z
  r <- th + rnorm(n, 0, sr); t <- sc$a + sc$beta * th + sdb * z + rnorm(n, 0, st)
  data.frame(th = th, r = r, t = (1 - sc$w) * t + sc$w * r, st = st, sr = sr)
}
base <- list(tau = P$tau, lam = P$lambda, a = 0, beta = 1, tail = Inf, w = 0, rho = 0); mod <- function(...) modifyList(base, list(...))
SC <- list("Fitted model" = base, "No additional error" = mod(tau = 0, lam = 0), "Constant error only" = mod(tau = C$tau, lam = 0),
  "Average bias (10%)" = mod(a = -0.10), "Exaggeration (beta = 1.3)" = mod(beta = 1.3), "Heavy-tailed error" = mod(tail = 4),
  "TTE pulled towards known trial result" = mod(w = 0.3), "Error shared within study" = mod(rho = 0.5))

one <- function(i, sc, s0) {
  set.seed(s0 + i)                                                                 # one fixed seed per replicate: same results on any number of cores
  d <- gen(b$st, b$sr, sc, study); fp <- fit_model(d); fc <- fit_model(d, "tau"); f0 <- fit_model(d, character(0))
  fa <- fit_model(d, c("tau", "lambda", "a")); fb <- fit_model(d, c("tau", "lambda", "beta"))
  dv <- gen(v$st, v$sr, sc)                                                        # a validation set like the 26 new pairs
  k <- sample(nrow(b), NTEST, TRUE); dt <- gen(b$st[k], b$sr[k], sc)               # new TTEs to measure coverage of the true effect
  covr <- function(se) abs(dt$t - dt$th) < 1.96 * se
  third <- cut(dt$st, quantile(b$st, c(0, 1/3, 2/3, 1)), include.lowest = TRUE, labels = c("precise", "middle", "imprecise"))
  cp <- covr(cal_se(dt$st, fp)); cf <- covr(cal_se(dt$st, fc))
  c(tau = fp$tau, lambda = fp$lambda, cov_reported = mean(covr(dt$st)), cov_calibrated = mean(cp), cov_constant = mean(cf),
    setNames(tapply(cp, third, mean), paste0("cal_", levels(third))), setNames(tapply(cf, third, mean), paste0("const_", levels(third))),
    agree106 = sum(agrees(d, cal_se(d$st, fp))), agree26 = sum(agrees(dv, cal_se(dv$st, fp))),
    lr_any = lr_test(f0, fc)[["stat"]], bic_shift = fa$bic < fp$bic, bic_scale = fb$bic < fp$bic,
    naive_slope = unname(coef(lm(r ~ t, data = d, weights = 1 / d$sr^2))[2]))
}
res <- lapply(seq_along(SC), function(j) { x <- do.call(rbind, mclapply(seq_len(R), one, sc = SC[[j]], s0 = 20261115 + 1e5 * j, mc.cores = CORES)); data.frame(scenario = names(SC)[j], x) })
all <- do.call(rbind, res); write.csv(all, "output/simulation_replicates.csv", row.names = FALSE)

pc <- function(x) round(100 * mean(x), 1); md <- function(x) round(median(x), 3)
t5 <- do.call(rbind, lapply(split(all, all$scenario)[names(SC)], function(x) data.frame(scenario = x$scenario[1],
  coverage_reported = pc(x$cov_reported), coverage_calibrated = pc(x$cov_calibrated),
  calibrated_precise_middle_imprecise = paste(pc(x$cal_precise), pc(x$cal_middle), pc(x$cal_imprecise), sep = " / "),
  constant_only_precise_imprecise = paste(pc(x$const_precise), pc(x$const_imprecise), sep = " / "),
  tau_true = round(SC[[x$scenario[1]]]$tau, 3), tau_est = md(x$tau), lambda_true = round(SC[[x$scenario[1]]]$lam, 2), lambda_est = round(median(x$lambda), 2),
  naive_slope = round(median(x$naive_slope), 2))))
write.csv(t5, "output/table_S5.csv", row.names = FALSE)
sink("output/06_simulation.txt", split = TRUE); print(t5, row.names = FALSE)
x <- all[all$scenario == "Fitted model", ]
say("\nfitted model: agreement after calibration in 106 pairs %.1f%% (95%% range %.1f%% to %.1f%%); P(<= 98 of 106) = %.2f",
    100 * mean(x$agree106) / 106, 100 * quantile(x$agree106, 0.025) / 106, 100 * quantile(x$agree106, 0.975) / 106, mean(x$agree106 <= 98))
say("26-pair validation set: P(<= 24 of 26 agree) = %.2f", mean(x$agree26 <= 24))
x <- all[all$scenario == "No additional error", ]; say("no additional error: LR test positive in %.1f%% of datasets", 100 * mean(x$lr_any > qchisq(0.90, 1)))
for (n in c("Average bias (10%)", "Exaggeration (beta = 1.3)")) { x <- all[all$scenario == n, ]; say("%s detected by BIC in %.0f%% of datasets", n, 100 * mean(if (grepl("bias", n)) x$bic_shift else x$bic_scale)) }
sink()
