# Shared functions. Everything works on log ratios oriented so that < 0 favours the first-listed treatment.

read_pairs <- function(file) {
  d <- read.csv(file)
  o <- -d$benefit_direction                              # orientation: ratio < 1 favours the first-listed treatment
  d$r  <- o * log(d$rct_est); d$sr <- (log(d$rct_hi) - log(d$rct_lo)) / 3.92   # RCT log ratio and SE
  d$t  <- o * log(d$tte_est); d$st <- (log(d$tte_hi) - log(d$tte_lo)) / 3.92   # TTE log ratio and SE
  d
}

# ---- Meta-regression model ---------------------------------------------------------------
# RCT:  r = theta + u,                   u ~ N(0, sr^2)
# TTE:  t = a + beta*theta + c*sign(theta) + b + e,   e ~ N(0, st^2),  b ~ N(0, tau^2 + lambda^2 st^2)
# True effects: theta ~ N(mu, omega^2), integrated out on a grid.
# a (shift), beta (scale) and c (step away from the null) are 0, 1 and 0 unless fitted.
GRID <- seq(-4, 4, by = 0.004)
DEFAULT <- c(mu = 0, log_omega = log(0.3), log_tau = log(0.12), log_lambda = log(1.5), a = 0, beta = 1, c = 0, gamma = 0.5)
OFF <- c(log_tau = -Inf, log_lambda = -Inf, a = 0, beta = 1, c = 0, gamma = 0)   # value of each term when not fitted

nll <- function(par, d, free) {
  q <- OFF; q[c("mu", "log_omega")] <- 0; q[free] <- par
  mu <- q[["mu"]]; om2 <- exp(2 * q[["log_omega"]]); a <- q[["a"]]; be <- q[["beta"]]
  extra <- exp(2 * q[["log_tau"]]) * (d$st / 0.1)^(2 * q[["gamma"]]) + exp(2 * q[["log_lambda"]]) * d$st^2
  if (q[["c"]] == 0 && !("c" %in% free)) {
    # closed form: (r, t) is bivariate normal
    vr <- om2 + d$sr^2; vt <- be^2 * om2 + d$st^2 + extra; cv <- be * om2; det <- vr * vt - cv^2
    x <- d$r - mu; y <- d$t - a - be * mu
    return(-sum(-log(2 * pi) - 0.5 * log(det) - 0.5 * (vt * x^2 - 2 * cv * x * y + vr * y^2) / det))
  }
  # step model: integrate theta on a grid
  prior <- dnorm(GRID, mu, sqrt(om2)); m <- a + be * GRID + q[["c"]] * sign(GRID)
  R <- outer(d$r, GRID, "-") / d$sr; Tm <- outer(d$t, m, "-") / sqrt(d$st^2 + extra)
  L <- exp(-0.5 * (R^2 + Tm^2)) / (2 * pi * d$sr * sqrt(d$st^2 + extra))
  -sum(log(L %*% prior * 0.004))
}

# terms: any of "tau", "lambda", "a", "beta", "c", "gamma" (mu and omega are always fitted).
# "gamma" makes the constant part a power function of the SE: tau * (SE/0.1)^gamma.
fit_model <- function(d, terms = c("tau", "lambda")) {
  free <- c("mu", "log_omega", c(tau = "log_tau", lambda = "log_lambda", a = "a", beta = "beta", c = "c", gamma = "gamma")[terms])
  f <- optim(DEFAULT[free], nll, d = d, free = free, control = list(maxit = 4000, reltol = 1e-10))
  f <- optim(f$par, nll, d = d, free = free, method = "BFGS")
  p <- OFF; p[c("mu", "log_omega")] <- 0; p[free] <- f$par
  list(par = f$par, free = free, nll = f$value, k = length(free), bic = 2 * f$value + length(free) * log(nrow(d)),
       mu = p[["mu"]], omega = exp(p[["log_omega"]]), tau = exp(p[["log_tau"]]), lambda = exp(p[["log_lambda"]]),
       a = p[["a"]], beta = p[["beta"]], c = p[["c"]], gamma = p[["gamma"]])
}

lr_test <- function(small, big, boundary = FALSE) {        # likelihood ratio statistic and P (halved on a boundary)
  s <- max(0, 2 * (small$nll - big$nll)); df <- big$k - small$k
  c(stat = s, p = pchisq(s, df, lower.tail = FALSE) / if (boundary) 2 else 1)
}

# 95% profile-likelihood interval for one log-scale parameter of a fitted model
profile_ci <- function(d, fit, name, values) {
  i <- match(name, fit$free); tr <- if (startsWith(name, "log_")) function(v) log(max(v, 1e-6)) else identity
  prof <- sapply(values, function(v) optim(fit$par[-i], function(q) { p <- fit$par; p[-i] <- q; p[i] <- tr(v); nll(p, d, fit$free) })$value)
  range(values[prof - min(prof) < qchisq(0.95, 1) / 2])
}

# ---- Calibration and agreement --------------------------------------------------------------
# log density of each TTE given its trial (for cross-validation and prediction of new pairs)
log_pred <- function(d, fit) {
  om2 <- fit$omega^2; vr <- om2 + d$sr^2; vt <- om2 + d$st^2 + fit$tau^2 + fit$lambda^2 * d$st^2
  dnorm(d$t, fit$mu + om2 / vr * (d$r - fit$mu), sqrt(vt - om2^2 / vr), log = TRUE)
}

cal_se <- function(se, fit) sqrt((1 + fit$lambda^2) * se^2 + fit$tau^2)
agrees <- function(d, se_tte) abs(d$t - d$r) / sqrt(se_tte^2 + d$sr^2) < 1.96

# ---- Distribution of true effects (zero-centred normal mixture) -------------------------------
fit_mixture <- function(b, s, K = 4) {
  nllm <- function(p) { w <- exp(c(0, p[1:(K - 1)])); w <- w / sum(w); sg <- exp(p[K:(2 * K - 1)])
    -sum(log(rowSums(sapply(1:K, function(k) w[k] * dnorm(b, 0, sqrt(sg[k]^2 + s^2)))))) }
  o <- optim(c(rep(0, K - 1), log(c(0.05, 0.15, 0.4, 1))), nllm, method = "BFGS", control = list(maxit = 2000))
  w <- exp(c(0, o$par[1:(K - 1)])); list(w = w / sum(w), sd = exp(o$par[K:(2 * K - 1)]))
}

# Posterior for the true log effect, given estimate y with standard error se and a mixture prior
posterior <- function(y, se, prior, q = c(0.025, 0.5, 0.975), thr = log(0.8)) {
  v <- pmax(prior$sd, 1e-6)^2; w <- prior$w * dnorm(y, 0, sqrt(v + se^2)); w <- w / sum(w)
  m <- v / (v + se^2) * y; s <- sqrt(v * se^2 / (v + se^2))
  cdf <- function(x) sum(w * pnorm(x, m, s))
  list(q = sapply(q, function(p) uniroot(function(x) cdf(x) - p, c(-8, 8))$root), p_below = cdf(thr))
}

# share of a mixture distribution below a threshold, and beyond +/- a threshold
mixture_share <- function(prior, below = log(0.8), beyond = log(1.25)) {
  sd <- pmax(prior$sd, 1e-8)
  c(below = sum(prior$w * pnorm(below, 0, sd)), beyond = sum(prior$w * 2 * pnorm(-beyond, 0, sd)))
}

# van Zwet and colleagues' published distribution of signal-to-noise ratios (mixture of four zero-centred normals)
VZ <- list(w = c(0.32, 0.31, 0.30, 0.07), sd = c(0.61, 1.42, 2.16, 5.64))

fmt <- function(x, d = 2) formatC(x, format = "f", digits = d)
say <- function(...) cat(sprintf(...), "\n", sep = "")
theme_paper <- function() ggplot2::theme_bw(11) + ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")
