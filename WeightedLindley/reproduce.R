# Run from the WeightedLindley directory. Results from a new simulation
# take precedence. Never mix a partial local analysis with archived inputs.
inputs <- c("simulation_summary.csv","diagnostics.csv","ramos_diagnostic_draws.rds")
dest <- file.path("analysis", inputs)
dir.create("analysis", showWarnings=FALSE)
if (!any(file.exists(dest))) {
  stopifnot(all(file.copy(file.path("published",inputs),dest)))
}
stopifnot(all(file.exists(dest)))
source("analysis_scripts/fit_application.R")
source("analysis_scripts/application_quadrature.R")
source("analysis_scripts/make_application_results.R")
source("analysis_scripts/make_simulation_tables.R")
