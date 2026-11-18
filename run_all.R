# Reproduces every figure, table and number in the paper and supplement. Outputs go to output/.
# Set SIM_R=50 (environment variable) for a quick check of the simulation; the paper uses 1,000.
dir.create("output", showWarnings = FALSE)
for (f in c("01_model.R", "02_cochrane_prior.R", "03_main_figures_tables.R", "04_validation.R", "05_supplement.R", "06_simulation.R", "07_flow_figure.R", "08_proportional_only.R")) {
  cat("\n#####", f, "\n"); source(file.path("R", f), echo = FALSE)
}
