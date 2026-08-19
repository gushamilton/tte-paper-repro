run_figure_target <- function(script_path, function_name) {
  repo_root <- dirname(dirname(dirname(script_path)))
  source(file.path(repo_root, "R", "bootstrap.R"))
  source(file.path(repo_root, "R", "analysis.R"))
  source(file.path(repo_root, "R", "figures.R"))
  paths <- repo_paths(repo_root)
  built <- load_built_analysis(paths)
  get(function_name, mode = "function")(paths, built)
  message(function_name, " completed")
}
