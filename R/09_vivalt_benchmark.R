# Leave-one-paper-out mixed-model benchmark for Vivalt (2026)
#
# Purpose
# -------
# Compare LLM forecasts with a genuinely predictive hierarchical benchmark on the
# same standardized treatment-effect questions.  The held-out unit is the whole
# paper: no outcome from the test paper is used to fit the model or preprocess
# features. This matches the paper-equal MSE used in Vivalt's headline table.
#
# Put the replication extract at data/vivalt_replication.csv, or run:
#   Rscript R/09_vivalt_benchmark.R --data=/path/to/file.csv
#
# The script auto-detects common column names. Override with environment variables:
#   VIVALT_PAPER_COL, VIVALT_EFFECT_COL, VIVALT_INTERVENTION_COL,
#   VIVALT_OUTCOME_COL, VIVALT_ASTRA_COL
# Optional comma-separated pre-result fixed-effect columns:
#   VIVALT_FIXED_COLS="followup_group,outcome_type"
#
# IMPORTANT: do not put post-result quantities (reported SE, p value, significance,
# sample SD estimated only in the results paper, etc.) in VIVALT_FIXED_COLS.
#
# Requires: lme4

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(prefix, default = NULL) {
  z <- grep(paste0("^", prefix, "="), args, value = TRUE)
  if (!length(z)) return(default)
  sub(paste0("^", prefix, "="), "", z[1])
}

infile <- arg_value("--data", "data/vivalt_replication.csv")
outdir <- arg_value("--outdir", "output")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

if (!file.exists(infile)) {
  stop(
    "Vivalt replication data not found at: ", infile, "\n",
    "Supply --data=/path/to/replication.csv. The model code is ready, but the ",
    "current Vivalt replication packet must be obtained first."
  )
}
if (!requireNamespace("lme4", quietly = TRUE)) {
  stop("Package 'lme4' is required. Install with install.packages('lme4').")
}

d0 <- read.csv(infile, check.names = FALSE, stringsAsFactors = FALSE)

pick_col <- function(env, candidates, required = FALSE) {
  e <- Sys.getenv(env, "")
  if (nzchar(e)) {
    if (!e %in% names(d0)) stop(env, " points to missing column: ", e)
    return(e)
  }
  hit <- candidates[candidates %in% names(d0)]
  if (length(hit)) return(hit[1])
  if (required) stop(
    "Could not identify required column for ", env, ". Candidates tried: ",
    paste(candidates, collapse = ", ")
  )
  NA_character_
}

paper_col <- pick_col(
  "VIVALT_PAPER_COL",
  c("paper_id", "paper", "study_id", "study", "article_id", "paperid"),
  required = TRUE
)
effect_col <- pick_col(
  "VIVALT_EFFECT_COL",
  c("standardized_effect", "effect_sd", "standardized_treatment_effect",
    "actual_effect", "realized_effect", "estimate_std", "effect"),
  required = TRUE
)
intervention_col <- pick_col(
  "VIVALT_INTERVENTION_COL",
  c("intervention_group", "intervention_type", "intervention", "treatment_type",
    "treatment_group", "program_type")
)
outcome_col <- pick_col(
  "VIVALT_OUTCOME_COL",
  c("outcome_group", "outcome_type", "outcome_domain", "outcome_category",
    "outcome")
)
astra_col <- pick_col(
  "VIVALT_ASTRA_COL",
  c("astra_forecast", "gpt6_astra", "gpt_6_astra", "astra", "forecast_astra")
)

fixed_cols <- Sys.getenv("VIVALT_FIXED_COLS", "")
fixed_cols <- if (nzchar(fixed_cols)) trimws(strsplit(fixed_cols, ",", fixed = TRUE)[[1]]) else character(0)
bad_fixed <- setdiff(fixed_cols, names(d0))
if (length(bad_fixed)) stop("Missing VIVALT_FIXED_COLS: ", paste(bad_fixed, collapse = ", "))

d <- data.frame(
  paper = as.character(d0[[paper_col]]),
  y = suppressWarnings(as.numeric(d0[[effect_col]])),
  stringsAsFactors = FALSE
)
if (!is.na(intervention_col)) d$intervention <- as.character(d0[[intervention_col]])
if (!is.na(outcome_col)) d$outcome <- as.character(d0[[outcome_col]])
if (!is.na(astra_col)) d$astra <- suppressWarnings(as.numeric(d0[[astra_col]]))
for (v in fixed_cols) d[[v]] <- d0[[v]]

ok <- is.finite(d$y) & !is.na(d$paper) & nzchar(d$paper)
d <- d[ok, , drop = FALSE]
if (nrow(d) < 10 || length(unique(d$paper)) < 3) {
  stop("Need at least 10 resolved effects from at least 3 papers.")
}

# Clean grouping variables. Missing labels are kept as an explicit level; this uses
# only question metadata, not outcome values.
for (v in intersect(c("paper", "intervention", "outcome"), names(d))) {
  x <- as.character(d[[v]])
  x[is.na(x) | !nzchar(x)] <- "(missing)"
  d[[v]] <- factor(x)
}

# Fixed effects must be usable in every fold. Numeric columns are median-imputed
# within the TRAINING fold; categorical missingness is explicit. New categorical
# levels in the held-out paper are mapped to "(new)" and get coefficient 0 by
# construction via the random-effects model below; therefore default use is no
# fixed categoricals unless deliberately specified.
prepare_fixed <- function(train, test, fixed) {
  if (!length(fixed)) return(list(train = train, test = test, terms = character(0)))
  usable <- character(0)
  for (v in fixed) {
    if (is.numeric(train[[v]]) || is.integer(train[[v]])) {
      med <- median(train[[v]], na.rm = TRUE)
      if (!is.finite(med)) next
      train[[v]][!is.finite(train[[v]])] <- med
      test[[v]][!is.finite(test[[v]])] <- med
      if (sd(train[[v]]) > 0) usable <- c(usable, v)
    } else {
      tr <- as.character(train[[v]]); te <- as.character(test[[v]])
      tr[is.na(tr) | !nzchar(tr)] <- "(missing)"
      te[is.na(te) | !nzchar(te)] <- "(missing)"
      lev <- sort(unique(tr))
      te[!te %in% lev] <- "(new)"
      # Add a zero-information "(new)" level to both data frames. Fixed-effect
      # prediction for unseen categories is not well-defined, so skip categorical
      # fixed effects that have unseen test levels.
      if (any(te == "(new)")) next
      train[[v]] <- factor(tr, levels = lev)
      test[[v]] <- factor(te, levels = lev)
      if (length(lev) > 1) usable <- c(usable, v)
    }
  }
  list(train = train, test = test, terms = usable)
}

# A grouping factor is useful only if it has replication in the training data.
usable_random <- function(train, v) {
  if (!v %in% names(train)) return(FALSE)
  x <- train[[v]]
  nlev <- length(unique(x))
  nlev >= 2 && nlev < nrow(train)
}

fit_one_fold <- function(train, test) {
  pf <- prepare_fixed(train, test, fixed_cols)
  train <- pf$train; test <- pf$test

  rhs <- c("1", pf$terms)
  # paper RE models within-paper dependence in training. For a new paper its BLUP
  # is exactly zero. Crossed intervention/outcome REs transfer only where the same
  # categories recur across different papers.
  randoms <- c()
  if (usable_random(train, "paper")) randoms <- c(randoms, "(1 | paper)")
  if (usable_random(train, "intervention")) randoms <- c(randoms, "(1 | intervention)")
  if (usable_random(train, "outcome")) randoms <- c(randoms, "(1 | outcome)")
  rhs <- c(rhs, randoms)

  if (!length(randoms)) {
    return(rep(mean(train$y), nrow(test)))
  }

  f <- as.formula(paste("y ~", paste(rhs, collapse = " + ")))
  fit <- try(
    lme4::lmer(
      f, data = train, REML = TRUE,
      control = lme4::lmerControl(
        optimizer = "bobyqa",
        check.conv.singular = "ignore"
      )
    ),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) return(rep(mean(train$y), nrow(test)))

  p <- try(
    predict(fit, newdata = test, allow.new.levels = TRUE),
    silent = TRUE
  )
  if (inherits(p, "try-error") || any(!is.finite(p))) rep(mean(train$y), nrow(test)) else as.numeric(p)
}

papers <- unique(as.character(d$paper))
pred <- d
pred$pred_zero <- 0
pred$pred_lopo_mean <- NA_real_
pred$pred_mixed <- NA_real_

for (p in papers) {
  ii <- as.character(d$paper) == p
  train <- d[!ii, , drop = FALSE]
  test <- d[ii, , drop = FALSE]

  # Benchmark used by Vivalt: mean of the OTHER papers' realized effects.
  pred$pred_lopo_mean[ii] <- mean(train$y)
  pred$pred_mixed[ii] <- fit_one_fold(train, test)
}

paper_mse <- function(y, p, paper) {
  z <- data.frame(paper = as.character(paper), sq = (y - p)^2)
  aggregate(sq ~ paper, z, mean)
}
metric <- function(y, p, paper) {
  pm <- paper_mse(y, p, paper)
  c(
    MSE_paper_equal = mean(pm$sq),
    RMSE_paper_equal = sqrt(mean(pm$sq)),
    MAE_question = mean(abs(y - p)),
    MedAE_question = median(abs(y - p))
  )
}

models <- c("Zero" = "pred_zero", "LOPO mean" = "pred_lopo_mean", "Mixed model" = "pred_mixed")
if ("astra" %in% names(pred) && any(is.finite(pred$astra))) models <- c(models, "Astra" = "astra")

summ <- do.call(rbind, lapply(names(models), function(nm) {
  col <- models[[nm]]
  z <- is.finite(pred[[col]]) & is.finite(pred$y)
  m <- metric(pred$y[z], pred[[col]][z], pred$paper[z])
  data.frame(model = nm, t(m), n_questions = sum(z), n_papers = length(unique(pred$paper[z])), row.names = NULL)
}))

# Paper-level paired comparison: positive delta means mixed model has LOWER MSE.
pm_mixed <- paper_mse(pred$y, pred$pred_mixed, pred$paper)
names(pm_mixed)[2] <- "mixed"
comparisons <- list()
for (nm in setdiff(names(models), "Mixed model")) {
  col <- models[[nm]]
  z <- is.finite(pred[[col]])
  pm <- paper_mse(pred$y[z], pred[[col]][z], pred$paper[z])
  names(pm)[2] <- "other"
  mm <- merge(pm_mixed, pm, by = "paper")
  delta <- mm$other - mm$mixed
  tt <- if (length(delta) > 1) t.test(delta) else NULL
  comparisons[[nm]] <- data.frame(
    comparator = nm,
    n_papers = length(delta),
    mean_MSE_reduction_mixed = mean(delta),
    pct_MSE_reduction = 100 * mean(delta) / mean(mm$other),
    p_paired_t = if (is.null(tt)) NA_real_ else tt$p.value,
    ci_lo = if (is.null(tt)) NA_real_ else tt$conf.int[1],
    ci_hi = if (is.null(tt)) NA_real_ else tt$conf.int[2]
  )
}
comp <- do.call(rbind, comparisons)

# Descriptive full-data fit only for variance-component inspection; NOT used for
# cross-validated performance.
full_randoms <- c()
if (usable_random(d, "paper")) full_randoms <- c(full_randoms, "(1 | paper)")
if (usable_random(d, "intervention")) full_randoms <- c(full_randoms, "(1 | intervention)")
if (usable_random(d, "outcome")) full_randoms <- c(full_randoms, "(1 | outcome)")
varcomp <- NULL
if (length(full_randoms)) {
  ff <- as.formula(paste("y ~ 1 +", paste(full_randoms, collapse = " + ")))
  fit_full <- try(lme4::lmer(ff, data = d, REML = TRUE), silent = TRUE)
  if (!inherits(fit_full, "try-error")) {
    varcomp <- as.data.frame(lme4::VarCorr(fit_full))[, c("grp", "vcov", "sdcor")]
  }
}

write.csv(pred, file.path(outdir, "vivalt_lopo_predictions.csv"), row.names = FALSE)
write.csv(summ, file.path(outdir, "vivalt_lopo_summary.csv"), row.names = FALSE)
write.csv(comp, file.path(outdir, "vivalt_lopo_paired_comparisons.csv"), row.names = FALSE)
if (!is.null(varcomp)) write.csv(varcomp, file.path(outdir, "vivalt_full_model_variance_components.csv"), row.names = FALSE)

cat("\nVivalt leave-one-paper-out benchmark\n")
cat("--------------------------------------\n")
cat("Input:", infile, "\n")
cat("Effect column:", effect_col, "\n")
cat("Paper column:", paper_col, "\n")
cat("Intervention column:", ifelse(is.na(intervention_col), "(none)", intervention_col), "\n")
cat("Outcome column:", ifelse(is.na(outcome_col), "(none)", outcome_col), "\n")
cat("Astra column:", ifelse(is.na(astra_col), "(none)", astra_col), "\n")
cat("\n")
print(summ, row.names = FALSE, digits = 4)
cat("\nPaired paper-level comparisons (positive = mixed model better)\n")
print(comp, row.names = FALSE, digits = 4)
cat("\nOutputs written to", outdir, "\n")
