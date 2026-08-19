#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)
repo_root <- dirname(dirname(script_path))
source(file.path(repo_root, "R", "bootstrap.R"))
source(file.path(repo_root, "R", "analysis.R"))

paths <- repo_paths(repo_root)
build_analysis_outputs(paths)
message("Analysis outputs rebuilt in ", paths$data)
