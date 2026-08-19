#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)
repo_root <- dirname(dirname(script_path))
source(file.path(repo_root, "R", "bootstrap.R"))
paths <- repo_paths(repo_root)

for (directory in paths[c("data", "workbook_sources", "figures", "tables", "supplementary", "diagnostics")]) {
  generated <- setdiff(list.files(directory, full.names = TRUE, all.files = TRUE),
                       c(file.path(directory, "."), file.path(directory, ".."),
                         file.path(directory, ".gitkeep")))
  if (length(generated)) unlink(generated, recursive = TRUE, force = TRUE)
}
report <- file.path(repo_root, "results", "verification_report.txt")
if (file.exists(report)) unlink(report)
rplots <- file.path(repo_root, "Rplots.pdf")
if (file.exists(rplots)) unlink(rplots)
workbook_previews <- file.path(repo_root, ".local", "supplementary_workbook")
if (dir.exists(workbook_previews)) unlink(workbook_previews, recursive = TRUE, force = TRUE)
message("Generated outputs removed; provenance-controlled inputs were untouched.")
