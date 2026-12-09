make_ramos_backend <- function(source_file) {
  backend <- new.env(parent = globalenv())
  sys.source(source_file, envir = backend)
  # This private copy reuses only WL initialization, likelihood and samplers.
  # The prior callback is replaced for BOTH complete and augmented targets.
  backend$.fdb_weighted_lindley_log_prior <- function(lambda, phi, prior) {
    if (!identical(prior, "jeffreys")) stop("Unexpected private Ramos adapter route")
    ramos_log_prior(unname(lambda), unname(phi))
  }
  for (name in ls(backend, all.names = TRUE)) {
    if (is.function(backend[[name]])) backend[[name]] <- compiler::cmpfun(backend[[name]])
  }
  backend
}

fit_ramos <- function(data, seed, cfg, censored, method = "augmentation") {
  attempts <- list()
  last <- NULL
  passed <- FALSE
  seeds <- task_subseeds(seed, 18L)[16:18]
  for (i in seq_along(cfg$iter)) {
    restore_seed(seeds[[i]])
    started <- proc.time()["elapsed"]
    warnings <- character()
    fit <- tryCatch(withCallingHandlers({
      a <- list(x = data$x, distr = "weighted lindley", prior = "jeffreys",
        iter = cfg$iter[i], warmup = cfg$warmup[i], thin = 1L, chains = cfg$chains,
        seed = NULL, control = list(warn_convergence = FALSE, store_callables = FALSE,
          rhat_threshold = cfg$rhat, ess_threshold = cfg$ess))
      if (censored) {
        a$status <- data$status
        a$method <- method
        value <- do.call(ramos_backend$fitcensBayes, a)
      } else value <- do.call(ramos_backend$fitdistrBayes, a)
      value$prior$input <- value$prior$key <- "ramos"
      value$prior$label <- "Ramos cumulative-probability prior (WL)"
      value$prior$kernel <- "sqrt(det(integral(dF_dtheta %*% t(dF_dtheta) dF)))"
      value$prior$origin <- "latent weighted Lindley CDF; adaptive deterministic quadrature"
      value$call$prior <- "ramos"
      value
    }, warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = identity)
    seconds <- unname(proc.time()["elapsed"] - started)
    if (inherits(fit, "error")) {
      attempts[[i]] <- list(attempt = i, seed_state = seeds[[i]], iterations = cfg$iter[i],
        seconds = seconds, passed = FALSE, stage = "fit", message = conditionMessage(fit),
        warnings = warnings, diagnostics = NULL)
      next
    }
    last <- fit
    s <- fit$summary
    relative <- s$mcse_mean / s$sd
    passed <- all(is.finite(s$mean), is.finite(s$sd), s$sd > 0,
      is.finite(s$rhat), s$rhat <= cfg$rhat, is.finite(s$ess_bulk), s$ess_bulk >= cfg$ess,
      is.finite(s$ess_tail), s$ess_tail >= cfg$ess,
      is.finite(relative), relative <= cfg$relative_mcse)
    attempts[[i]] <- list(attempt = i, seed_state = seeds[[i]], iterations = cfg$iter[i],
      seconds = seconds, passed = passed, stage = "diagnostics",
      message = if (passed) "targets met" else "diagnostic target not met", warnings = warnings,
      diagnostics = s[, c("parameter", "mean", "sd", "rhat", "ess_bulk", "ess_tail", "mcse_mean")])
    if (passed) break
  }
  list(fit = last, passed = passed, attempts = attempts)
}
