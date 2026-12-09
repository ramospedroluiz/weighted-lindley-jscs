dir.create("analysis/application", recursive=TRUE, showWarnings=FALSE)
dir.create("manuscrito", showWarnings=FALSE)
dir.create("figuras", showWarnings=FALSE)
options(stringsAsFactors = FALSE)
bundle <- "."
work <- normalizePath(".", winslash = "/")
source(file.path(bundle, "R/completion.R"))
ctx <- completion_bootstrap(bundle)
ctx$root <- work
object <- combine_completion(ctx)
z <- object$successful_results
stopifnot(nrow(object$task_status) == 120000L, !anyDuplicated(object$task_status$global_task_id))
truth <- as.matrix(ctx$cfg$scenarios[c("lambda", "phi")])[
  cbind(match(z$scenario_id, ctx$cfg$scenarios$scenario_id),
    match(z$parameter, c("lambda", "phi")))]
stopifnot(all(z$truth == truth), all(abs(z$error - (z$estimate - z$truth)) < 1e-12),
  all(abs(z$squared_error - z$error^2) < 1e-12),
  all(abs(z$width - (z$upper - z$lower)) < 1e-12),
  all(z$covered == (z$lower <= z$truth & z$upper >= z$truth)))
summary <- summary_results(object, within(ctx$cfg, priors <- ctx$priors))
write.csv(summary, "analysis/simulation_summary.csv", row.names = FALSE)
diagnostics <- do.call(rbind, lapply(ctx$priors, function(p) {
  r <- z[z$prior == p, ]
  fits <- r[r$parameter == "lambda", ]
  data.frame(prior = p, fits = nrow(fits), max_rhat = max(r$rhat),
    min_bulk_ess = min(r$ess_bulk), min_tail_ess = min(r$ess_tail),
    max_relative_mcse = max(r$mean_mcse / r$posterior_sd),
    max_attempts = max(r$attempts), median_seconds = median(fits$seconds),
    first_attempt = sum(fits$attempts == 1L), extended = sum(fits$attempts > 1L))
}))
write.csv(diagnostics, "analysis/diagnostics.csv", row.names = FALSE)
fit_counts <- with(z[z$parameter == "lambda", ], table(scenario_id, prior))
write.csv(as.data.frame.matrix(fit_counts), "analysis/counts.csv")
failure_rows <- lapply(names(object$failure_records), function(id) {
  f <- object$failure_records[[id]]
  data.frame(id = id, baseline = if (is.null(f$baseline)) "" else paste(capture.output(str(f$baseline, max.level = 2)), collapse = " | "),
    ramos = if (is.null(f$ramos)) "" else f$ramos$error)
})
if (length(failure_rows)) write.csv(do.call(rbind, failure_rows), "analysis/failures.csv", row.names = FALSE)
paired <- list()
for (scenario in ctx$cfg$scenarios$scenario_id) for (parameter in c("lambda", "phi")) {
  r <- z[z$scenario_id == scenario & z$parameter == parameter, ]
  for (p in setdiff(ctx$priors, "first-rule")) {
    a <- r[r$prior == p, ]
    b <- r[r$prior == "first-rule", ]
    k <- match(a$global_task_id, b$global_task_id)
    ok <- !is.na(k); a <- a[ok, ]; b <- b[k[ok], ]
    diff_mse <- a$squared_error - b$squared_error
    diff_cp <- as.numeric(a$covered) - as.numeric(b$covered)
    paired[[length(paired)+1L]] <- data.frame(scenario_id = scenario, parameter = parameter,
      prior = p, comparator = "first-rule", B = nrow(a), delta_mse = mean(diff_mse),
      delta_mse_mcse = sd(diff_mse)/sqrt(nrow(a)), delta_coverage = mean(diff_cp),
      delta_coverage_mcse = sd(diff_cp)/sqrt(nrow(a)))
  }
}
write.csv(do.call(rbind, paired), "analysis/paired_comparisons.csv", row.names = FALSE)
ranked <- do.call(rbind, lapply(split(summary, interaction(summary$scenario_id, summary$parameter)), function(r) {
  r$mse_rank <- rank(r$mse, ties.method = "min")
  r$abs_bias_rank <- rank(abs(r$bias), ties.method = "min")
  r
}))
write.csv(ranked, "analysis/ranked_summary.csv", row.names = FALSE)
saveRDS(readRDS("results/wl6_simu01_result.rds")$ramos_diagnostic_draws,
  "analysis/ramos_diagnostic_draws.rds", version = 2)
report <- capture.output({
  cat("Validated six-prior simulation, 2026-09-24\n")
  print(table(object$task_status$status)); print(diagnostics)
  cat("Successful fit counts per cell:\n"); print(range(fit_counts))
  cat("MSE wins over 48 scenario/parameter cells:\n"); print(table(ranked$prior[ranked$mse_rank == 1]))
  cat("Coverage range by prior:\n"); print(aggregate(coverage ~ prior, summary, range))
  cat("Largest sample sizes:\n"); print(summary[summary$n >= 500,
    c("setting","n","prior","parameter","bias","mse","coverage","coverage_mcse")])
  cat("n=10 summaries:\n"); print(summary[summary$n == 10,
    c("setting","prior","parameter","bias","mse","mse_mcse","coverage","mean_width")])
  cat("Censored n=50, setting2, q=.4:\n"); print(summary[summary$scenario_id == 22,
    c("prior","parameter","bias","mse","coverage","coverage_mcse","mean_width")])
})
writeLines(report, "analysis/AUDIT.txt")
cat(paste(report, collapse = "\n"), "\n")
