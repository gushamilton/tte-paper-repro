#!/usr/bin/env Rscript
script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1]]))
source(file.path(dirname(dirname(script_path)), "run_figure_target.R"))
run_figure_target(script_path, "make_diagnostic_folded_bland_altman")
