# Distribution of true effects in Cochrane RCTs (one dichotomous efficacy estimate per RCT), deconvolved with known SEs.
source("R/functions.R")
x <- read.csv("data/cochrane_rcts.csv"); sink("output/02_cochrane_prior.txt", split = TRUE)
say("%d RCTs from %d reviews; median SE %.3f", nrow(x), length(unique(x$review)), median(x$se))
show <- function(f, lab) { m <- mixture_share(f)
  say("%-34s weights %s; SDs %s; true HR < 0.8: %.0f%%; |effect| > 25%%: %.0f%%", lab, paste(fmt(f$w), collapse = "/"), paste(fmt(f$sd), collapse = "/"), 100 * m[1], 100 * m[2]) }
set.seed(1)
P <- list(all = fit_mixture(x$log_effect, x$se))
show(P$all, "All RCTs (primary)")
say("  share of true effects essentially zero (SD < 0.01): %.0f%%", 100 * sum(P$all$w[P$all$sd < 0.01]))
for (r in list(c(0.05, 0.25), c(0.07, 0.15))) { y <- x[x$se >= r[1] & x$se <= r[2], ]; n <- sprintf("se_%s_%s", r[1], r[2])
  P[[n]] <- fit_mixture(y$log_effect, y$se); show(P[[n]], sprintf("RCTs with SE %.2f to %.2f (n = %d)", r[1], r[2], nrow(y))) }
# precision-dependent fit: the SD of each component scales with (SE / 0.1)^gamma
K <- 4; b <- x$log_effect; s <- x$se
nllg <- function(p) { w <- exp(c(0, p[1:(K - 1)])); w <- w / sum(w); sg <- exp(p[K:(2 * K - 1)]); sc <- (s / 0.1)^p[2 * K]
  -sum(log(rowSums(sapply(1:K, function(k) w[k] * dnorm(b, 0, sqrt((sg[k] * sc)^2 + s^2)))))) }
o <- optim(c(rep(0, K - 1), log(c(0.02, 0.1, 0.3, 1)), 0.3), nllg, method = "BFGS", control = list(maxit = 3000), hessian = TRUE)
w <- exp(c(0, o$par[1:(K - 1)])); se_ref <- median(read_pairs("data/pairs_106.csv")$sr)
P$se_dependent <- list(w = w / sum(w), sd = exp(o$par[K:(2 * K - 1)]) * (se_ref / 0.1)^o$par[2 * K])
say("precision-dependent: gamma %.2f (SE %.3f); evaluated at SE %.3f (median benchmark trial)", o$par[2 * K], sqrt(diag(solve(o$hessian)))[2 * K], se_ref)
show(P$se_dependent, "  precision-dependent at that SE")
saveRDS(P, "output/cochrane_prior.rds"); sink()
