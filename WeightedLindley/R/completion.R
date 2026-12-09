completion_bootstrap <- function(root = ".") {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(file.path(root, "frozen"))
  source("R/runtime.R", local = .GlobalEnv)
  source("R/study_core.R", local = .GlobalEnv)
  source("R/combine.R", local = .GlobalEnv)
  cfg <- load_config()
  manifest <- readRDS("task_manifest.rds")
  audit_manifest(manifest, cfg)
  setwd(root)
  source("R/ramos_prior.R", local = .GlobalEnv)
  source("R/ramos_backend.R", local = .GlobalEnv)
  assign("ramos_backend", make_ramos_backend("frozen/R/fitdistrBayes_functions.R"), .GlobalEnv)
  for (n in c(64L, 128L, 256L, 512L, 1024L)) ramos_gauss_rule(n)
  files <- c("R/completion.R", "R/ramos_prior.R", "R/ramos_backend.R",
    "run_completion.R", "combine_six.R", "frozen/task_manifest.rds")
  hashes <- setNames(unname(tools::md5sum(files)), files)
  if (anyNA(hashes)) stop("Completion bundle is incomplete")
  expected <- readRDS("completion_hashes.rds")
  if (!identical(hashes, expected)) stop("Completion code changed; refusing incompatible resume")
  list(root = root, cfg = cfg, manifest = manifest, hashes = hashes,
    priors = c(cfg$priors, "ramos"))
}

completion_sources <- function(ctx) {
  path <- file.path(ctx$root, "legacy_source.rds")
  if (!file.exists(path)) stop("Run setup_legacy.R with the OLD simulation directory first")
  x <- readRDS(path)
  stopifnot(identical(x$config_id, ctx$cfg$config_id),
    identical(x$completion_hashes, ctx$hashes))
  for (root in x$roots) {
    if (!dir.exists(root)) stop("Missing legacy directory: ", root)
    if (length(list.files(file.path(root, "locks"), pattern = "^shard[0-9]+\\.lock$")))
      stop("Legacy jobs may still be running; inspect PBS and old locks before resuming")
  }
  x$roots
}

baseline_index <- function(ctx, shard, roots) {
  index <- new.env(parent = emptyenv())
  add <- function(id, row, estimates, failure, source) {
    key <- as.character(id)
    value <- list(status = row, estimates = estimates, failure = failure, source = source)
    if (exists(key, index, inherits = FALSE)) {
      previous <- get(key, index)
      if (!isTRUE(all.equal(previous$status, row, check.attributes = FALSE)) ||
          !isTRUE(all.equal(previous$estimates, estimates, check.attributes = FALSE)))
        stop("Conflicting legacy results for task ", id)
    } else assign(key, value, index)
  }
  for (root in roots) {
    for (stage in c("all", "1", "2")) {
      scoped <- scope_manifest(ctx$manifest, ctx$cfg, stage)
      candidates <- shard_result_path(root, scoped, ctx$cfg, shard)
      if (stage == "1") candidates <- c(candidates,
        file.path(root, sprintf("wl_simu%02d_result.RData", shard)))
      for (path in unique(candidates[file.exists(candidates)])) {
        object <- read_final(path)
        validate_final(object, scoped, ctx$cfg, shard)
        failure_ids <- vapply(object$failure_records, function(r) r$task$global_task_id, integer(1))
        est <- split(object$successful_results, object$successful_results$global_task_id)
        for (i in seq_len(nrow(object$task_status))) {
          row <- object$task_status[i, , drop = FALSE]
          id <- row$global_task_id
          failure <- if (id %in% failure_ids) object$failure_records[[match(id, failure_ids)]] else NULL
          z <- est[[as.character(id)]]
          if (is.null(z)) z <- data.frame()
          add(id, row, z, failure, path)
        }
      }
    }
  }
  ids <- ctx$manifest$tasks$global_task_id[ctx$manifest$tasks$shard_id == shard]
  for (root in c(roots, file.path(ctx$root, "baseline"))) {
    if (!dir.exists(file.path(root, "checkpoints", sprintf("shard%02d", shard)))) next
    for (id in ids) {
      if (exists(as.character(id), index, inherits = FALSE)) next
      task <- get_task(ctx$manifest, id)
      path <- checkpoint_path(root, task)
      if (!file.exists(path)) next
      r <- readRDS(path)
      validate_record(r, task, ctx$cfg)
      row <- ctx$manifest$tasks[match(id, ctx$manifest$tasks$global_task_id),
        c("global_task_id", "scenario_id", "replicate_id", "shard_id", "seed_state")]
      row$status <- r$status
      row$successful_fits <- sum(r$estimates$fit_status == "success") %/% 2L
      row$elapsed_seconds <- r$elapsed_seconds
      z <- r$estimates[r$estimates$fit_status == "success", , drop = FALSE]
      add(id, row, z, if (r$status == "failure") r else NULL, path)
    }
  }
  index
}

ramos_path <- function(ctx, task) checkpoint_path(file.path(ctx$root, "ramos"), task)

validate_ramos <- function(record, task, ctx) {
  stopifnot(identical(record$task, task), identical(record$config_id, ctx$cfg$config_id),
    identical(record$completion_hashes, ctx$hashes), record$prior == "ramos",
    record$status %in% c("success", "failure"))
  z <- record$estimates
  if (record$status == "success") {
    stopifnot(nrow(z) == 2L, identical(z$parameter, c("lambda", "phi")),
      all(z$prior == "ramos"), all(z$global_task_id == task$global_task_id),
      all(z$scenario_id == task$scenario_id), all(z$replicate_id == task$replicate_id),
      all(z$shard_id == task$shard_id), all(z$fit_status == "success"),
      all(is.finite(z$estimate)), all(z$estimate > 0), all(is.finite(z$lower)),
      all(z$lower > 0), all(is.finite(z$upper)), all(z$upper >= z$lower),
      all(is.finite(z$rhat)), all(z$rhat <= ctx$cfg$rhat),
      all(is.finite(z$ess_bulk)), all(z$ess_bulk >= ctx$cfg$ess),
      all(is.finite(z$ess_tail)), all(z$ess_tail >= ctx$cfg$ess),
      all(is.finite(z$mean_mcse / z$posterior_sd)),
      all(z$mean_mcse / z$posterior_sd <= ctx$cfg$relative_mcse))
  } else stopifnot(is.character(record$error), length(record$error) == 1L, nzchar(record$error))
  expected <- task_subseeds(task$seed_state, 18L)[16:18]
  for (i in seq_along(record$attempts))
    stopifnot(identical(record$attempts[[i]]$seed_state, expected[[i]]))
  invisible(TRUE)
}

run_ramos_record <- function(task, ctx) {
  started <- Sys.time()
  scenario <- ctx$cfg$scenarios[task$scenario_id, ]
  record <- list(task = task, config_id = ctx$cfg$config_id, completion_hashes = ctx$hashes,
    prior = "ramos", status = "failure", estimates = data.frame(), attempts = list(),
    started_utc = utc_time(started), error = NULL)
  record <- tryCatch({
    data <- generate_data(scenario, task$seed_state)
    events <- sum(data$status)
    if (events < 2L || diff(range(data$x[data$status == 1L])) <= 0)
      stop("Propriety not certified: fewer than two distinct exact failures")
    fitted <- fit_ramos(data, task$seed_state, ctx$cfg, scenario$censoring > 0)
    record$attempts <- fitted$attempts
    if (!fitted$passed) stop("Ramos failed the bounded fit/diagnostic attempt schedule")
    fit <- fitted$fit
    record$estimates <- do.call(rbind, lapply(c("lambda", "phi"), function(parameter) {
      values <- unlist(lapply(fit$chains, function(z) z[, parameter]), use.names = FALSE)
      hpd <- hpd_interval(values)
      s <- fit$summary[fit$summary$parameter == parameter, ]
      value <- mean(values)
      truth <- scenario[[parameter]]
      data.frame(global_task_id = task$global_task_id, scenario_id = task$scenario_id,
        replicate_id = task$replicate_id, shard_id = task$shard_id, prior = "ramos",
        parameter = parameter, fit_status = "success", truth = truth, estimate = value,
        error = value - truth, squared_error = (value - truth)^2,
        lower = unname(hpd[1L]), upper = unname(hpd[2L]),
        covered = hpd[1L] <= truth && truth <= hpd[2L], width = unname(diff(hpd)),
        events = events, actual_censoring = mean(data$status == 0L), rhat = s$rhat,
        ess_bulk = s$ess_bulk, ess_tail = s$ess_tail, mean_mcse = s$mcse_mean,
        posterior_sd = s$sd, attempts = length(fitted$attempts),
        seconds = sum(vapply(fitted$attempts, `[[`, numeric(1), "seconds")))
    }))
    if (task$replicate_id == 1L) record$diagnostic_draws <- list(data = data, chains = fit$chains)
    record$status <- "success"
    record
  }, error = function(e) {
    record$error <- conditionMessage(e)
    record
  })
  record$ended_utc <- utc_time()
  record$elapsed_seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  validate_ramos(record, task, ctx)
  record
}

completion_one <- function(task, ctx, index, baseline_runner = run_scientific_task,
    ramos_runner = run_ramos_record) {
  key <- as.character(task$global_task_id)
  if (exists(key, index, inherits = FALSE)) {
    old <- get(key, index)
    baseline_status <- old$status$status
  } else {
    baseline_status <- execute_checkpoint(task, ctx$cfg, file.path(ctx$root, "baseline"),
      retry_failed = FALSE, task_runner = baseline_runner)
  }
  path <- ramos_path(ctx, task)
  if (file.exists(path)) {
    r <- readRDS(path)
    validate_ramos(r, task, ctx)
  } else {
    r <- ramos_runner(task, ctx)
    validate_ramos(r, task, ctx)
    atomic_rds(r, path)
  }
  if (baseline_status == "success" && r$status == "success") "success" else "failure"
}

completion_status <- function(ctx, shard, index) {
  tasks <- ctx$manifest$tasks[ctx$manifest$tasks$shard_id == shard, , drop = FALSE]
  state <- rep("pending", nrow(tasks))
  for (i in seq_len(nrow(tasks))) {
    task <- get_task(ctx$manifest, tasks$global_task_id[i])
    key <- as.character(task$global_task_id)
    path <- ramos_path(ctx, task)
    if (!exists(key, index, inherits = FALSE) || !file.exists(path)) next
    r <- readRDS(path)
    validate_ramos(r, task, ctx)
    state[i] <- if (get(key, index)$status$status == "success" && r$status == "success") "success" else "failure"
  }
  data.frame(global_task_id = tasks$global_task_id, scenario_id = tasks$scenario_id,
    replicate_id = tasks$replicate_id, shard_id = tasks$shard_id, status = state)
}

completion_final_path <- function(ctx, shard)
  file.path(ctx$root, "results", sprintf("wl6_simu%02d_result.rds", shard))

validate_completion_final <- function(object, ctx, shard) {
  stopifnot(identical(object$completion_hashes, ctx$hashes), identical(object$config_id, ctx$cfg$config_id),
    identical(object$priors, ctx$priors), identical(object$shard_id, as.integer(shard)))
  task <- ctx$manifest$tasks[ctx$manifest$tasks$shard_id == shard, ]
  z <- object$task_status
  stopifnot(identical(z$global_task_id, task$global_task_id), !anyDuplicated(z$global_task_id),
    all(z$status %in% c("success", "failure")), identical(object$task_manifest, task))
  r <- object$successful_results
  stopifnot(!anyDuplicated(paste(r$global_task_id, r$prior, r$parameter)),
    all(r$global_task_id %in% task$global_task_id), all(r$prior %in% ctx$priors),
    all(r$parameter %in% c("lambda", "phi")), all(r$fit_status == "success"),
    all(is.finite(r$estimate)), all(r$estimate > 0), all(is.finite(r$lower)),
    all(r$lower > 0), all(is.finite(r$upper)), all(r$upper >= r$lower),
    all(is.finite(r$rhat)), all(r$rhat <= ctx$cfg$rhat),
    all(is.finite(r$ess_bulk)), all(r$ess_bulk >= ctx$cfg$ess),
    all(is.finite(r$ess_tail)), all(r$ess_tail >= ctx$cfg$ess),
    all(is.finite(r$mean_mcse / r$posterior_sd)),
    all(r$mean_mcse / r$posterior_sd <= ctx$cfg$relative_mcse))
  mt <- match(r$global_task_id, task$global_task_id)
  for (nm in c("scenario_id", "replicate_id", "shard_id")) stopifnot(all(r[[nm]] == task[[nm]][mt]))
  counts <- table(factor(r$global_task_id, levels = z$global_task_id))
  stopifnot(all(counts[z$status == "success"] == 12L), all(counts <= 12L),
    setequal(z$global_task_id[z$status == "failure"], names(object$failure_records)))
  invisible(TRUE)
}

finalize_completion <- function(ctx, shard, roots) {
  index <- baseline_index(ctx, shard, roots)
  status <- completion_status(ctx, shard, index)
  if (any(status$status == "pending")) stop("Cannot finalize incomplete job")
  successes <- failures <- provenance <- diagnostics <- list()
  for (id in status$global_task_id) {
    task <- get_task(ctx$manifest, id)
    old <- get(as.character(id), index)
    r <- readRDS(ramos_path(ctx, task))
    validate_ramos(r, task, ctx)
    successes[[as.character(id)]] <- rbind(old$estimates,
      if (r$status == "success") r$estimates else data.frame())
    provenance[[as.character(id)]] <- old$source
    if (old$status$status == "failure" || r$status == "failure")
      failures[[as.character(id)]] <- list(baseline = old$failure, ramos = if (r$status == "failure") r else NULL)
    if (!is.null(r$diagnostic_draws)) diagnostics[[as.character(id)]] <- r$diagnostic_draws
  }
  object <- list(config_id = ctx$cfg$config_id, completion_hashes = ctx$hashes,
    priors = ctx$priors, shard_id = as.integer(shard), task_status = status,
    task_manifest = ctx$manifest$tasks[ctx$manifest$tasks$shard_id == shard, ],
    successful_results = do.call(rbind, successes), failure_records = failures,
    baseline_provenance = provenance, ramos_diagnostic_draws = diagnostics,
    finalized_utc = utc_time(), session_info = sessionInfo())
  rownames(object$successful_results) <- NULL
  validate_completion_final(object, ctx, shard)
  atomic_rds(object, completion_final_path(ctx, shard))
  invisible(object)
}

combine_completion <- function(ctx) {
  paths <- vapply(1:20, function(s) completion_final_path(ctx, s), character(1))
  if (any(!file.exists(paths))) stop("All 20 six-prior result files are required; missing jobs: ",
    paste(which(!file.exists(paths)), collapse = ", "))
  shards <- lapply(1:20, function(s) {
    z <- readRDS(paths[s])
    validate_completion_final(z, ctx, s)
    z
  })
  object <- list(config_id = ctx$cfg$config_id, completion_hashes = ctx$hashes,
    priors = ctx$priors, manifest = ctx$manifest,
    task_status = do.call(rbind, lapply(shards, `[[`, "task_status")),
    successful_results = do.call(rbind, lapply(shards, `[[`, "successful_results")),
    failure_records = unlist(lapply(shards, `[[`, "failure_records"), recursive = FALSE),
    baseline_provenance = lapply(shards, `[[`, "baseline_provenance"))
  object$task_status <- object$task_status[order(object$task_status$global_task_id), ]
  rownames(object$task_status) <- rownames(object$successful_results) <- NULL
  stopifnot(identical(object$task_status$global_task_id, ctx$manifest$tasks$global_task_id),
    !anyDuplicated(paste(object$successful_results$global_task_id,
      object$successful_results$prior, object$successful_results$parameter)))
  cfg6 <- ctx$cfg
  cfg6$priors <- ctx$priors
  summary <- summary_results(object, cfg6)
  for (i in seq_len(nrow(ctx$cfg$scenarios))) stopifnot(all(
    summary$B_expected[summary$scenario_id == ctx$cfg$scenarios$scenario_id[i]] == ctx$cfg$scenarios$B[i]))
  stopifnot(nrow(summary) == nrow(ctx$cfg$scenarios) * length(ctx$priors) * 2L)
  path <- file.path(ctx$root, "results", "wl6_combined_B5000.rds")
  if (file.exists(path)) {
    if (!identical(readRDS(path), object)) stop("Existing combined output differs; refusing overwrite")
  } else atomic_rds(object, path)
  csv <- file.path(ctx$root, "results", "wl6_summary_B5000.csv")
  if (!file.exists(csv)) atomic_write(csv, function(tmp) write.csv(summary, tmp, row.names = FALSE))
  else if (!isTRUE(all.equal(read.csv(csv), summary, check.attributes = FALSE))) stop("Existing summary differs")
  cat("Combined six priors; terminal failure tasks:", sum(object$task_status$status == "failure"), "\n")
  invisible(object)
}
