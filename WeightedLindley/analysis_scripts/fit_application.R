dir.create("analysis/application", recursive=TRUE, showWarnings=FALSE)
dir.create("manuscrito", showWarnings=FALSE)
dir.create("figuras", showWarnings=FALSE)
options(stringsAsFactors = FALSE)
bundle <- "."
source(file.path(bundle, "R/completion.R"))
ctx <- completion_bootstrap(bundle)
x <- c(17.88,28.92,33,41.52,42.12,45.60,48.80,51.84,51.96,54.12,55.56,
  67.80,68.64,68.64,68.88,84.12,93.12,98.64,105.12,105.84,127.92,128.04,173.40)
data <- list(x = x, status = rep(1L, length(x)))
cfg <- ctx$cfg
cfg$iter <- c(16000L,32000L,64000L)
cfg$warmup <- cfg$iter %/% 4L
RNGkind("L'Ecuyer-CMRG")
set.seed(20260924)
seed <- .Random.seed
streams <- task_subseeds(seed, 18L)
dir.create("analysis/application", showWarnings = FALSE)
for (i in seq_along(ctx$priors)) {
  prior <- ctx$priors[i]
  path <- file.path("analysis/application", paste0("wl_", prior, ".rds"))
  if (file.exists(path)) {
    old <- readRDS(path)
    stopifnot(identical(old$data, x), identical(old$completion_hashes, ctx$hashes), old$passed)
    next
  }
  cat("Fitting application WL prior", prior, "\n"); flush.console()
  fitted <- if (prior == "ramos") fit_ramos(data, seed, cfg, FALSE) else
    fit_one_method(data, prior, streams[(3L*i-2L):(3L*i)], cfg, FALSE)
  saveRDS(list(data = x, prior = prior, passed = fitted$passed, fit = fitted$fit,
    attempts = fitted$attempts, completion_hashes = ctx$hashes,
    config = cfg[c("iter","warmup","chains","rhat","ess","relative_mcse")]), path, version = 2)
  stopifnot(fitted$passed)
  print(fitted$fit$summary)
}
for (model in c("lognormal", "weibull")) {
  path <- file.path("analysis/application", paste0(model, "_reference.rds"))
  if (file.exists(path)) next
  cat("Fitting application", model, "reference\n"); flush.console()
  fit <- wl_backend$fitdistrBayes(x, model, prior = "reference", iter = 20000L,
    warmup = 5000L, chains = 4L, thin = 1L, seed = 20260925L,
    control = list(store_callables = FALSE, warn_convergence = FALSE))
  s <- fit$summary
  check <- if(model == "weibull") wl_backend$.fdb_summarize(lapply(fit$chains, log)) else s
  stopifnot(all(check$rhat <= 1.01), all(check$ess_bulk >= 1000), all(check$ess_tail >= 1000),
    all(check$mcse_mean / check$sd <= .025))
  saveRDS(list(data = x, model = model, fit = fit, checked_summary = check), path, version = 2)
  print(s)
}
cat("All application fits completed.\n")
