#!/usr/bin/env Rscript
script_path <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1]]))
source(file.path(dirname(dirname(script_path)), "run_table_target.R"))
run_table_target(script_path, "make_table_02")
