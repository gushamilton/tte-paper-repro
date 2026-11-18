# Figure 1, figure 2, figure 3, the box 1 figure and table 2.
suppressMessages({ library(ggplot2); library(patchwork) })
source("R/functions.R")
d <- read_pairs("data/pairs_106.csv"); P <- readRDS("output/primary_model.rds"); EP <- readRDS("output/cochrane_prior.rds")$all
cal <- function(s) cal_se(s, P); se_ci <- function(lo, hi) (log(hi) - log(lo)) / 3.92
ink <- "#1f2a36"; cR <- "#d95f02"; cT <- "#1b6ca8"; cGrey <- "#8c96a0"
sink("output/03_main_figures_tables.txt", split = TRUE)

## Figure 1: paired RCT and TTE estimates, ordered by the RCT estimate
d1 <- d[order(d$r), ]; d1$k <- seq_len(nrow(d1))
long <- rbind(data.frame(k = d1$k + 0.18, est = d1$r, se = d1$sr, src = "RCT"), data.frame(k = d1$k - 0.18, est = d1$t, se = d1$st, src = "TTE"))
f1 <- ggplot(long, aes(y = k, colour = src)) + geom_vline(xintercept = 1, colour = "grey55") +
  geom_segment(aes(x = exp(est - 1.96 * se), xend = exp(est + 1.96 * se), yend = k), linewidth = 0.45) + geom_point(aes(x = exp(est)), size = 1.1) +
  scale_colour_manual(values = c(RCT = cR, TTE = cT), name = NULL) + scale_x_log10(breaks = c(.1, .2, .3, .5, .7, 1, 1.5, 2, 3)) + coord_cartesian(xlim = c(.08, 4)) +
  labs(x = "Ratio (95% CI); below 1 favours the first-listed treatment", y = "Emulation-trial pairs, ordered by RCT estimate") +
  theme_paper() + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), panel.grid.major.y = element_blank())
ggsave("output/figure_1.png", f1, width = 7, height = 10, dpi = 300)

## Figure 2A: a TTE reporting HR 0.85 at three precisions
HR <- 0.85; y <- log(HR); ex <- data.frame(lo = c(0.83, 0.80, 0.71), hi = c(0.87, 0.90, 1.02))
ex$s <- se_ci(ex$lo, ex$hi); ex$sc <- cal(ex$s); ex$lab <- sprintf("%.2f (%.2f to %.2f)", HR, ex$lo, ex$hi)
post3 <- lapply(ex$sc, function(sc) exp(posterior(y, sc, EP)$q))
types <- c("Reported", "Calibrated", "Calibrated and adjusted for typical trial effects")
r3 <- rbind(data.frame(lab = ex$lab, type = types[1], est = HR, lo = ex$lo, hi = ex$hi),
            data.frame(lab = ex$lab, type = types[2], est = HR, lo = exp(y - 1.96 * ex$sc), hi = exp(y + 1.96 * ex$sc)),
            data.frame(lab = ex$lab, type = types[3], est = sapply(post3, `[`, 2), lo = sapply(post3, `[`, 1), hi = sapply(post3, `[`, 3)))
r3$lab <- factor(r3$lab, levels = rev(ex$lab)); r3$type <- factor(r3$type, levels = types)
r3$txt <- ifelse(r3$type == types[3], sprintf("%.2f (%.2f to %.2f)", r3$est, r3$lo, r3$hi), sprintf("%.2f to %.2f", r3$lo, r3$hi))
say("Figure 2A"); print(r3[, c("lab", "type", "txt")], row.names = FALSE)
f2a <- ggplot(r3, aes(y = lab, colour = type, group = factor(type, levels = rev(types)))) + geom_vline(xintercept = 1, colour = "grey55") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.16, linewidth = 1, orientation = "y", position = position_dodge(width = 0.7)) +
  geom_point(aes(x = est), size = 2.4, position = position_dodge(width = 0.7)) +
  geom_text(aes(x = 1.62, label = txt), hjust = 0, size = 3.1, position = position_dodge(width = 0.7), show.legend = FALSE) +
  scale_colour_manual(values = setNames(c(cGrey, cT, ink), types), name = NULL) +
  scale_x_log10(breaks = c(.5, .6, .7, .8, .9, 1, 1.2, 1.5)) + coord_cartesian(xlim = c(0.5, 2.3)) +
  labs(x = "Hazard ratio (95% CI)", y = "Reported TTE result") + theme_paper() + theme(panel.grid.major.y = element_blank())

## Figure 2B: the middle example as reported, calibrated, and combined with the Cochrane distribution
s0 <- ex$s[2]; sc <- ex$sc[2]; dw <- 0.03; x <- seq(log(0.4), log(1.6), length.out = 2000); v <- pmax(EP$sd, 1e-6)^2
prior <- sapply(x, function(t) sum(EP$w * dnorm(t, 0, pmax(EP$sd, dw))))          # near-zero component drawn with a minimum width
wp <- EP$w * dnorm(y, 0, sqrt(v + sc^2)); wp <- wp / sum(wp)
post <- sapply(x, function(t) sum(wp * dnorm(t, v / (v + sc^2) * y, pmax(sqrt(v * sc^2 / (v + sc^2)), dw))))
pe <- posterior(y, sc, EP, thr = 0); pq <- exp(pe$q)
st <- data.frame(step = c("Reported", "Calibrated for TTE error", "Combined with Cochrane trial effects"), est = c(HR, HR, pq[2]),
  lo = c(exp(y - 1.96 * s0), exp(y - 1.96 * sc), pq[1]), hi = c(exp(y + 1.96 * s0), exp(y + 1.96 * sc), pq[3]), pb = c(pnorm(0, y, s0), pnorm(0, y, sc), pe$p_below))
st$step <- factor(sprintf("%s\n%.2f (%.2f to %.2f); P(true HR < 1) %.0f%%", st$step, st$est, st$lo, st$hi, 100 * st$pb)); st$step <- factor(st$step, levels = st$step)
say("\nFigure 2B"); print(levels(st$step))
kk <- c("Reported", "Calibrated", "Cochrane true effects", "Calibrated and combined")
dB <- rbind(data.frame(step = st$step[1], hr = exp(x), d = dnorm(x, y, s0), k = kk[1]), data.frame(step = st$step[2], hr = exp(x), d = dnorm(x, y, sc), k = kk[2]),
            data.frame(step = st$step[3], hr = exp(x), d = prior, k = kk[3]), data.frame(step = st$step[3], hr = exp(x), d = post, k = kk[4]))
dB$k <- factor(dB$k, levels = kk)
f2b <- ggplot(dB, aes(hr, d)) + geom_vline(xintercept = 1, colour = "grey55") + geom_area(data = subset(dB, k == kk[3]), fill = "grey85", colour = NA) +
  geom_line(aes(colour = k), linewidth = 1) + facet_wrap(~step, nrow = 1) + scale_x_log10(breaks = c(.5, .6, .8, 1, 1.25, 1.5)) +
  coord_cartesian(ylim = c(0, 1.05 * max(dB$d[dB$k == kk[1]])), expand = FALSE) + scale_colour_manual(values = setNames(c(cGrey, cT, "grey70", ink), kk), name = NULL) +
  labs(x = "Hazard ratio", y = NULL) + theme_paper() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), panel.grid.major.y = element_blank(), strip.background = element_rect(fill = "grey95"))
ggsave("output/figure_2.png", f2a / f2b + plot_layout(heights = c(1.25, 1)) + plot_annotation(tag_levels = "A"), width = 9, height = 8.2, dpi = 300)

## Figure 3: probability of a true benefit greater than 20% against the reported HR (reported SE 0.05)
s0 <- 0.05; hrs <- exp(seq(log(0.4), log(1.05), length.out = 200)); ses <- c("Reported SE" = s0, "Calibrated SE" = cal(s0))
dd <- do.call(rbind, lapply(c("A", "B"), function(p) do.call(rbind, lapply(names(ses), function(m)
  data.frame(p = p, m = m, hr = hrs, pb = sapply(log(hrs), function(yy) if (p == "A") pnorm(log(0.8), yy, ses[[m]]) else posterior(yy, ses[[m]], EP, q = 0.5)$p_below))))))
dd$p <- factor(dd$p, labels = c("No assumption about typical effects", "True effects distributed as in Cochrane trials")); dd$m <- factor(dd$m, levels = names(ses))
say("\nFigure 3: calibrated SE for a reported SE of 0.05 = %.3f", cal(s0))
for (h in c(0.7, 0.8)) for (p in levels(dd$p)) for (m in names(ses)) { z <- dd[dd$p == p & dd$m == m, ]; say("  HR %.1f | %s | %s: %.0f%%", h, p, m, 100 * approx(z$hr, z$pb, h)$y) }
f3 <- ggplot(dd, aes(hr, pb, colour = m)) + geom_vline(xintercept = 0.8, colour = "grey80", linetype = 3) + geom_line(linewidth = 1.1) + facet_wrap(~p) +
  scale_x_log10(breaks = c(.4, .5, .6, .7, .8, .9, 1)) + scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.25)) +
  scale_colour_manual(values = c(cGrey, cT), name = NULL) + labs(x = "Reported TTE hazard ratio (reported SE 0.05)", y = "Probability of a true benefit greater than 20%") +
  theme_paper() + theme(strip.background = element_rect(fill = "grey95"))
ggsave("output/figure_3.png", f3, width = 9.5, height = 4.8, dpi = 300)

## Flat-prior probabilities quoted in the results
for (e in list(c(0.7, 0.6, 0.82), c(0.5, 0.35, 0.71))) { s <- se_ci(e[2], e[3])
  say("flat prior, P(true HR < 0.8) for %.2f (%.2f to %.2f): reported %.0f%%, calibrated %.0f%%", e[1], e[2], e[3], 100 * pnorm(log(0.8), log(e[1]), s), 100 * pnorm(log(0.8), log(e[1]), cal(s))) }

## Table 2: calibrated intervals and interpretation of example TTE results (Cochrane distribution)
ex2 <- list(c(.9, .88, .92), c(.9, .85, .95), c(.9, .75, 1.08), c(.7, .6, .82), c(.6, .45, .8), c(.5, .35, .71))
t2 <- do.call(rbind, lapply(ex2, function(e) { s <- se_ci(e[2], e[3]); yy <- log(e[1]); c2 <- cal(s); p <- posterior(yy, c2, EP); p1 <- posterior(yy, c2, EP, thr = 0)$p_below
  pr <- posterior(yy, s, EP)$p_below
  data.frame(reported = sprintf("%.2f (%.2f to %.2f)", e[1], e[2], e[3]), reported_se = fmt(s, 3), calibrated_se = fmt(c2, 3),
    calibrated_ci = sprintf("%.2f to %.2f", exp(yy - 1.96 * c2), exp(yy + 1.96 * c2)), best_estimate = sprintf("%.2f (%.2f to %.2f)", exp(p$q[2]), exp(p$q[1]), exp(p$q[3])),
    p_any_benefit = sprintf("%.0f%%", 100 * p1), p_benefit_gt_20 = sprintf("%.0f%%", 100 * p$p_below), p_benefit_gt_20_reported_se = sprintf("%.0f%%", 100 * pr)) }))
say("\nTable 2"); print(t2, row.names = FALSE); write.csv(t2, "output/table_2.csv", row.names = FALSE)
say("table 2 footnote: calibrated SE = sqrt(%.2f x SE^2 + %.3f^2)", 1 + P$lambda^2, P$tau)

## Box 1 figure: three assumptions about which true effects are plausible
x <- seq(log(0.2), log(5), length.out = 800); mu <- P$mu; om <- P$omega
fb <- rbind(data.frame(x = exp(x), y = 1 / diff(range(x)), u = "Any effect equally plausible"),
            data.frame(x = exp(x), y = sapply(x, function(v) sum(EP$w * dnorm(v, 0, pmax(EP$sd, 0.02)))), u = "Randomised trials in the Cochrane Database"),
            data.frame(x = exp(x), y = dnorm(x, mu, om), u = "Selected benchmark trials"))
fb$u <- factor(fb$u, levels = unique(fb$u))
bm <- c(pnorm(log(0.8), mu, om), pnorm(-log(1.25), mu, om) + pnorm(log(1.25), mu, om, lower.tail = FALSE))
C <- fit_model(d, "tau"); bc <- c(pnorm(log(0.8), C$mu, C$omega), pnorm(-log(1.25), C$mu, C$omega) + pnorm(log(1.25), C$mu, C$omega, lower.tail = FALSE))
say("\nBox 1 (constant-error model, N(%.3f, %.3f^2)): benefit > 20%% %.0f%%; larger than 25%% either way %.0f%%", C$mu, C$omega, 100 * bc[1], 100 * bc[2])
say("Box 1 (primary model, true effects N(%.3f, %.3f^2)): benefit > 20%% %.0f%%; larger than 25%% either way %.0f%%", mu, om, 100 * bm[1], 100 * bm[2])
gb <- ggplot(fb, aes(x, y)) + annotate("rect", xmin = 0.8, xmax = 1.25, ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.12) +
  geom_area(fill = cT, alpha = 0.25) + geom_line(colour = cT, linewidth = 0.9) + geom_vline(xintercept = 1, colour = "grey40", linewidth = 0.3) +
  facet_wrap(~u, ncol = 1, scales = "free_y") + scale_x_log10(breaks = c(.25, .5, .8, 1, 1.25, 2, 4)) + labs(x = "True hazard ratio", y = "Relative plausibility") +
  theme_paper() + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), strip.background = element_rect(fill = "grey95"), strip.text = element_text(hjust = 0, face = "bold"))
ggsave("output/figure_box_1.png", gb, width = 6.5, height = 6.5, dpi = 300)
sink()
