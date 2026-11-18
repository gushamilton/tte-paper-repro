# Supplementary note 1 (figure S1), relation between TTE and RCT estimates (figure S3) and table S4.
suppressMessages({ library(ggplot2); library(patchwork); library(metafor) })
source("R/functions.R")
d <- read_pairs("data/pairs_106.csv"); P <- readRDS("output/primary_model.rds"); PR <- readRDS("output/cochrane_prior.rds")
sink("output/05_supplement.txt", split = TRUE)

## Supplementary note 1: correlation in practical-null and other pairs (flat prior on the TTE)
p_null <- pnorm(log(1.25), d$t, d$st) - pnorm(log(0.8), d$t, d$st); nul <- p_null >= 0.8
for (g in list(list("TTE practical null >= 80%", nul), list("other pairs", !nul))) { x <- d[g[[2]], ]; ct <- cor.test(x$r, x$t)
  say("Pearson r, %s (n = %d): %.2f (95%% CI %.2f to %.2f)", g[[1]], nrow(x), ct$estimate, ct$conf.int[1], ct$conf.int[2]) }
say("Pearson r, all pairs (log scale): %.2f", cor(d$r, d$t))

## Supplementary note 1: pooled ratio of ratios, observed and permuted pairing (figure S1)
pool <- function(x) { x$y <- log(x$tte_est) - log(x$rct_est); x$v <- x$sr^2 + x$st^2; x$pair <- seq_len(nrow(x))
  f <- rma.mv(y, v, random = list(~ 1 | study_id, ~ 1 | pair), data = x, method = "REML"); list(x = x, f = f) }
obs <- pool(d); set.seed(20260531); perm <- d; i <- sample.int(nrow(d)); perm[, c("tte_est", "st")] <- d[i, c("tte_est", "st")]; prm <- pool(perm)
for (o in list(list("observed", obs), list("permuted", prm))) { f <- o[[2]]$f
  say("pooled ratio of ratios (TTE/RCT), %s pairing: %.2f (95%% CI %.2f to %.2f); mean |log ratio of ratios| %.2f",
      o[[1]], exp(f$b), exp(f$ci.lb), exp(f$ci.ub), mean(abs(o[[2]]$x$y))) }
f <- obs$f; W <- diag(1 / obs$x$v); X <- model.matrix(f); Pm <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
say("between-pair variance %.3f; I2 %.0f%% (study and pair levels combined)", f$sigma2[2], 100 * sum(f$sigma2) / (sum(f$sigma2) + (f$k - f$p) / sum(diag(Pm))))
ci <- confint(f, sigma2 = 2, verbose = FALSE); say("  between-pair variance 95%% CI %.3f to %.3f", ci$random[1, 2], ci$random[1, 3])
avg <- (d$r + d$t) / 2; near <- abs(avg) < log(1.25)
say("mean |TTE - RCT|: pairs with average effect within 0.80-1.25 %.2f (n = %d), others %.2f (n = %d); TTE larger in %d of %d",
    mean(abs(d$t - d$r)[near]), sum(near), mean(abs(d$t - d$r)[!near]), sum(!near), sum(abs(d$t) > abs(d$r)), nrow(d))
fs1 <- function(o, title) { x <- o$x[order(o$x$y), ]; x$k <- seq_len(nrow(x))
  ggplot(x, aes(y = k)) + geom_vline(xintercept = 1, linetype = 2) +
    geom_segment(aes(x = exp(y - 1.96 * sqrt(v)), xend = exp(y + 1.96 * sqrt(v)), yend = k), colour = "grey50", linewidth = 0.3) +
    geom_point(aes(x = exp(y)), colour = "#155f82", size = 1, alpha = 0.6) +
    annotate("point", x = exp(o$f$b), y = -4, shape = 18, size = 4, colour = "#155f82") +
    annotate("segment", x = exp(o$f$ci.lb), xend = exp(o$f$ci.ub), y = -4, yend = -4, linewidth = 1, colour = "#155f82") +
    scale_x_log10(breaks = c(.1, .25, .5, 1, 2, 4, 10)) + coord_cartesian(xlim = c(0.08, 12)) +
    labs(x = "Ratio of ratios, TTE/RCT", y = NULL, title = sprintf("%s: pooled %.2f (%.2f to %.2f)", title, exp(o$f$b), exp(o$f$ci.lb), exp(o$f$ci.ub))) +
    theme_paper() + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), panel.grid.major.y = element_blank(), plot.title = element_text(size = 10)) }
ggsave("output/figure_S1.png", fs1(obs, "Observed pairing") + fs1(prm, "Random pairing"), width = 10, height = 7, dpi = 300)

## Relation between TTE and RCT estimates (figure S3): slope of RCT on TTE allowing for error in both
slope_fit <- function(x) { f <- function(p) -sum(dnorm(x$r, p[1] * x$t, sqrt(x$sr^2 + p[1]^2 * x$st^2 + exp(2 * p[2])), log = TRUE))
  o <- optim(c(0.6, log(0.15)), f); c(slope = o$par[1], tau = exp(o$par[2])) }
wls <- lm(r ~ t, data = d, weights = 1 / d$sr^2)                                   # ignores the error in the TTE estimates
set.seed(20261023); cl <- unique(d$study_id)
bt <- t(replicate(1000, { s <- sample(cl, replace = TRUE); x <- d[unlist(lapply(s, function(k) which(d$study_id == k))), ]; slope_fit(x)[1] }))
s <- slope_fit(d); q1 <- quantile(bt, c(0.025, 0.975)); q2 <- confint(wls)[2, ]
say("\nslope of RCT on TTE (error in both; study-level bootstrap): %.2f (95%% CI %.2f to %.2f)", s[1], q1[1], q1[2])
say("weighted least squares ignoring TTE error: %.2f (%.2f to %.2f)", coef(wls)[2], q2[1], q2[2])
xs <- seq(log(0.1), log(4), length.out = 100)
band <- data.frame(x = exp(xs), lo = exp(pmin(q1[1] * xs, q1[2] * xs)), hi = exp(pmax(q1[1] * xs, q1[2] * xs)))
g3 <- ggplot(d, aes(exp(t), exp(r))) + geom_ribbon(data = band, aes(x, ymin = lo, ymax = hi), inherit.aes = FALSE, fill = "#1b6ca8", alpha = 0.15) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey50") + geom_line(data = data.frame(x = exp(xs), y = exp(s[1] * xs)), aes(x, y), colour = "#1b6ca8", linewidth = 1) +
  geom_point(size = 1.6, alpha = 0.8, colour = "#1f2a36") + scale_x_log10(breaks = c(.1, .2, .5, 1, 2, 4)) + scale_y_log10(breaks = c(.1, .2, .5, 1, 2, 4)) +
  coord_fixed(xlim = c(0.1, 4), ylim = c(0.1, 4)) + labs(x = "TTE ratio", y = "RCT ratio") + theme_paper()
ggsave("output/figure_S3.png", g3, width = 6, height = 6, dpi = 300)

## Table S4: best estimate and P(true HR < 0.8) under alternative distributions of true effects
vz_post <- function(y, se) posterior(y, se, list(w = VZ$w, sd = VZ$sd * se))      # van Zwet: true effect = SNR x SE
cols <- list("All Cochrane RCTs" = PR$all, "Precision-dependent" = PR$se_dependent, "SE 0.05 to 0.25" = PR$se_0.05_0.25, "SE 0.07 to 0.15" = PR$se_0.07_0.15)
t4 <- do.call(rbind, lapply(list(c(.9, .85, .95), c(.7, .6, .82), c(.5, .35, .71)), function(e) { y <- log(e[1]); se <- cal_se((log(e[3]) - log(e[2])) / 3.92, P)
  cell <- function(p) sprintf("%.2f, %.0f%%", exp(p$q[2]), 100 * p$p_below)
  cbind(data.frame(reported = sprintf("%.2f (%.2f to %.2f)", e[1], e[2], e[3])), as.data.frame(lapply(cols, function(f) cell(posterior(y, se, f))), check.names = FALSE),
        data.frame("van Zwet" = cell(vz_post(y, se)), "Flat" = sprintf("%.2f, %.0f%%", e[1], 100 * pnorm(log(0.8), y, se)), check.names = FALSE)) }))
say("\nTable S4 (best estimate, probability of a true benefit greater than 20%%)"); print(t4, row.names = FALSE); write.csv(t4, "output/table_S4.csv", row.names = FALSE)
sink()
