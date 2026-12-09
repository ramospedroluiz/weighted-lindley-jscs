wl_backend <- new.env(parent = globalenv())
sys.source(file.path("R", "fitdistrBayes_functions.R"), envir = wl_backend)
for (nm in ls(wl_backend, all.names = TRUE)) {
  if (is.function(wl_backend[[nm]])) wl_backend[[nm]] <- compiler::cmpfun(wl_backend[[nm]])
}

restore_seed <- function(seed) {
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  assign(".Random.seed", as.integer(seed), envir = .GlobalEnv)
}

task_subseeds <- function(seed, count) {
  ans <- vector("list", count)
  for (i in seq_len(count)) {
    seed <- parallel::nextRNGSubStream(seed)
    ans[[i]] <- seed
  }
  ans
}

censor_rate <- function(q, lambda, phi) {
  if (q == 0) return(0)
  f <- function(r) {
    a <- log(lambda) - log(lambda + r)
    (lambda * exp(phi * a) + phi * exp((phi + 1) * a)) / (lambda + phi) - (1 - q)
  }
  upper <- lambda
  for (i in seq_len(100L)) {
    if (f(upper) <= 0) return(uniroot(f, c(0, upper), tol = 1e-12)$root)
    upper <- upper * 2
  }
  stop("Censoring-rate calibration did not bracket a root")
}

generate_data <- function(scenario, seed) {
  restore_seed(seed)
  t <- rgamma(scenario$n, scenario$phi + rbinom(scenario$n, 1L,
                scenario$phi / (scenario$lambda + scenario$phi)), rate = scenario$lambda)
  c <- if (scenario$censoring == 0) rep(Inf, scenario$n) else
    rexp(scenario$n, censor_rate(scenario$censoring, scenario$lambda, scenario$phi))
  list(x = pmin(t, c), status = as.integer(t <= c))
}

hpd_interval <- function(x) {
  x <- sort(x)
  k <- ceiling(0.95 * length(x))
  a <- seq_len(length(x) - k + 1L)
  b <- a + k - 1L
  j <- which.min(x[b] - x[a])
  c(lower = x[a[j]], upper = x[b[j]])
}

fit_one_method <- function(data, prior, seeds, cfg, censored) {
  attempts <- vector("list", length(cfg$iter))
  last <- NULL
  passed <- FALSE
  for (i in seq_along(cfg$iter)) {
    restore_seed(seeds[[i]])
    start <- proc.time()["elapsed"]
    warnings <- character()
    fit <- tryCatch(withCallingHandlers({
      args <- list(x = data$x, distr = "weighted lindley", prior = prior,
        iter = cfg$iter[i], warmup = cfg$warmup[i], chains = cfg$chains,
        thin = 1L, seed = NULL,
        control = list(warn_convergence = FALSE, store_callables = FALSE,
          rhat_threshold = cfg$rhat, ess_threshold = cfg$ess))
      if (censored) {
        args$status <- data$status
        args$method <- "augmentation"
        do.call(wl_backend$fitcensBayes, args)
      } else do.call(wl_backend$fitdistrBayes, args)
    }, warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = identity)
    seconds <- unname(proc.time()["elapsed"] - start)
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
      is.finite(s$rhat), s$rhat <= cfg$rhat, is.finite(s$ess_bulk),
      s$ess_bulk >= cfg$ess, is.finite(s$ess_tail), s$ess_tail >= cfg$ess,
      is.finite(relative), relative <= cfg$relative_mcse)
    attempts[[i]] <- list(attempt = i, seed_state = seeds[[i]], iterations = cfg$iter[i],
      seconds = seconds, passed = passed, stage = "diagnostics",
      message = if (passed) "targets met" else "diagnostic or MCSE target not met",
      warnings = warnings, diagnostics = s[, c("parameter", "mean", "sd", "rhat",
                                               "ess_bulk", "ess_tail", "mcse_mean")])
    if (passed) break
  }
  list(fit = last, passed = passed, attempts = Filter(Negate(is.null), attempts))
}

run_scientific_task <- function(task, cfg, inject_failure = FALSE) {
  started <- Sys.time()
  start <- proc.time()["elapsed"]
  scenario <- cfg$scenarios[match(task$scenario_id, cfg$scenarios$scenario_id), ]
  result <- list(schema_version = 1L, mode = cfg$mode, config_id = cfg$config_id,
    code_hashes = cfg$code_hashes, task = task, status = "failure",
    estimates = data.frame(), method_attempts = list(), diagnostics_draws = list(),
    failure = NULL, stage = "generation", started_utc = utc_time(started))
  result <- tryCatch({
    data <- generate_data(scenario, task$seed_state)
    events <- sum(data$status)
    result$data_summary <- list(n = length(data$x), events = events,
      actual_censoring = mean(data$status == 0L), sum_x = sum(data$x),
      sum_log_x = sum(log(data$x)))
    if (task$replicate_id == 1L) result$observed_data <- data
    result$stage <- "propriety_guard"
    if (events < 2L || diff(range(data$x[data$status == 1L])) <= 0) {
      stop("Propriety not certified: fewer than two distinct exact failures")
    }
    if (inject_failure) stop("Deliberate test failure")
    seeds <- task_subseeds(task$seed_state, length(cfg$priors) * length(cfg$iter))
    rows <- list()
    for (k in seq_along(cfg$priors)) {
      prior <- cfg$priors[k]
      result$stage <- paste0("method:", prior)
      idx <- (k - 1L) * length(cfg$iter) + seq_along(cfg$iter)
      fitted <- fit_one_method(data, prior, seeds[idx], cfg, scenario$censoring > 0)
      result$method_attempts[[prior]] <- fitted$attempts
      for (parameter in c("lambda", "phi")) {
        fit <- fitted$fit
        values <- if (is.null(fit)) numeric() else
          unlist(lapply(fit$chains, function(x) x[, parameter]), use.names = FALSE)
        hpd <- if (length(values)) hpd_interval(values) else c(NA_real_, NA_real_)
        s <- if (is.null(fit)) NULL else fit$summary[fit$summary$parameter == parameter, ]
        value <- if (length(values)) mean(values) else NA_real_
        truth <- scenario[[parameter]]
        rows[[length(rows) + 1L]] <- data.frame(global_task_id = task$global_task_id,
          scenario_id = task$scenario_id, replicate_id = task$replicate_id,
          shard_id = task$shard_id, prior = prior, parameter = parameter,
          fit_status = if (fitted$passed) "success" else "failure", truth = truth,
          estimate = value, error = value - truth, squared_error = (value - truth)^2,
          lower = hpd[1L], upper = hpd[2L], covered = hpd[1L] <= truth && truth <= hpd[2L],
          width = diff(hpd), events = events, actual_censoring = mean(data$status == 0L),
          rhat = if (is.null(s)) NA_real_ else s$rhat,
          ess_bulk = if (is.null(s)) NA_real_ else s$ess_bulk,
          ess_tail = if (is.null(s)) NA_real_ else s$ess_tail,
          mean_mcse = if (is.null(s)) NA_real_ else s$mcse_mean,
          posterior_sd = if (is.null(s)) NA_real_ else s$sd,
          attempts = length(fitted$attempts),
          seconds = sum(vapply(fitted$attempts, `[[`, numeric(1), "seconds")),
          row.names = NULL)
      }
      result$estimates <- do.call(rbind, rows)
      if (!is.null(fitted$fit) && task$replicate_id == 1L)
        result$diagnostics_draws[[prior]] <- fitted$fit$chains
    }
    result$status <- if (all(result$estimates$fit_status == "success")) "success" else "failure"
    result$stage <- "complete"
    if (result$status == "failure") result$failure <- list(stage = "diagnostics_or_fit",
      message = "At least one method failed after the bounded attempt schedule")
    result
  }, error = function(e) {
    result$failure <- list(stage = result$stage, message = conditionMessage(e))
    result$status <- "failure"
    result
  })
  result$ended_utc <- utc_time(Sys.time())
  result$elapsed_seconds <- unname(proc.time()["elapsed"] - start)
  result$r_heap_peak_mb <- sum(gc()[, 6L])
  result
}
