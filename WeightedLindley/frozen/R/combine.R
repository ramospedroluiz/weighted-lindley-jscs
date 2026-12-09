summary_results <- function(object, cfg) {
  results <- object$successful_results
  status <- object$task_status
  rows <- list()
  se <- function(x) if (length(x) > 1L) sd(x) / sqrt(length(x)) else NA_real_
  avg <- function(x) if (length(x)) mean(x) else NA_real_
  for (i in seq_len(nrow(cfg$scenarios))) {
    scenario <- cfg$scenarios[i, ]
    id <- scenario$scenario_id
    expected <- sum(status$scenario_id == id)
    all_ok <- status$global_task_id[status$scenario_id == id & status$status == "success"]
    for (prior in cfg$priors) for (parameter in c("lambda", "phi")) {
      z <- if (nrow(results)) results[results$scenario_id == id & results$prior == prior &
        results$parameter == parameter, , drop = FALSE] else data.frame()
      n <- nrow(z)
      paired <- if (n) z[z$global_task_id %in% all_ok, , drop = FALSE] else z
      rows[[length(rows) + 1L]] <- data.frame(scenario_id = id, setting = scenario$setting,
        lambda = scenario$lambda, phi = scenario$phi, n = scenario$n,
        target_censoring = scenario$censoring, prior = prior, parameter = parameter,
        B_expected = expected, B_success = n, B_failure = expected - n,
        B_all_methods_success = length(all_ok), bias = avg(z$error), bias_mcse = se(z$error),
        mse = avg(z$squared_error), mse_mcse = se(z$squared_error),
        rmse = sqrt(avg(z$squared_error)), coverage = avg(z$covered),
        coverage_mcse = if (n) sqrt(mean(z$covered) * (1 - mean(z$covered)) / n) else NA_real_,
        mean_width = avg(z$width), width_mcse = se(z$width),
        mean_actual_censoring = avg(z$actual_censoring),
        paired_bias = avg(paired$error), paired_mse = avg(paired$squared_error),
        paired_coverage = avg(paired$covered))
    }
  }
  do.call(rbind, rows)
}

validate_combined <- function(object, manifest, cfg) {
  stopifnot(identical(object$manifest, manifest),
    identical(object$config_id, cfg$config_id), identical(object$code_hashes, cfg$code_hashes),
    identical(object$mode, cfg$mode), length(object$shard_objects) == cfg$shards)
  for (s in seq_len(cfg$shards)) validate_final(object$shard_objects[[s]], manifest, cfg, s)
  status <- do.call(rbind, lapply(object$shard_objects, `[[`, "task_status"))
  status <- status[order(status$global_task_id), , drop = FALSE]
  rownames(status) <- NULL
  stopifnot(identical(status, object$task_status),
    identical(as.integer(status$global_task_id), manifest$tasks$global_task_id))
  success <- Filter(function(x) nrow(x) > 0L,
    lapply(object$shard_objects, `[[`, "successful_results"))
  success <- if (length(success)) do.call(rbind, success) else data.frame()
  rownames(success) <- NULL
  failures <- unlist(lapply(object$shard_objects, `[[`, "failure_records"), recursive = FALSE)
  stopifnot(identical(success, object$successful_results), identical(failures, object$failure_records))
  invisible(TRUE)
}

combine_shards <- function(manifest, cfg, root = ".") {
  directory <- results_directory(root, manifest)
  expected <- sprintf("%s_simu%02d_result.RData", cfg$prefix, seq_len(cfg$shards))
  found <- list.files(directory, pattern = paste0("^", cfg$prefix, "_simu[0-9]{2}_result\\.RData$"))
  if (!setequal(found, expected) || length(found) != cfg$shards)
    stop("Exactly the expected 20 shard files are required; missing or unexpected shard files")
  shards <- lapply(seq_len(cfg$shards), function(s) {
    x <- read_final(file.path(directory, expected[s]))
    validate_final(x, manifest, cfg, s)
    x
  })
  path <- file.path(directory, paste0(cfg$prefix, "_combined.RData"))
  if (file.exists(path)) {
    object <- read_final(path)
    validate_combined(object, manifest, cfg)
    if (!identical(object$shard_objects, shards)) stop("Shards differ from existing combined result")
  } else {
    status <- do.call(rbind, lapply(shards, `[[`, "task_status"))
    status <- status[order(status$global_task_id), , drop = FALSE]
    rownames(status) <- NULL
    success <- Filter(function(x) nrow(x) > 0L, lapply(shards, `[[`, "successful_results"))
    success <- if (length(success)) do.call(rbind, success) else data.frame()
    rownames(success) <- NULL
    object <- list(mode = cfg$mode, config_id = cfg$config_id, code_hashes = cfg$code_hashes,
      manifest = manifest, task_status = status, successful_results = success,
      failure_records = unlist(lapply(shards, `[[`, "failure_records"), recursive = FALSE),
      shard_objects = shards, combined_utc = utc_time(), session_info = sessionInfo())
    validate_combined(object, manifest, cfg)
    atomic_rdata(object, path)
  }
  csv <- file.path(directory, paste0(cfg$prefix, "_summary.csv"))
  summary <- summary_results(object, cfg)
  if (!file.exists(csv)) atomic_write(csv, function(tmp) write.csv(summary, tmp, row.names = FALSE))
  else if (!isTRUE(all.equal(read.csv(csv, stringsAsFactors = FALSE), summary, check.attributes = FALSE)))
    stop("Existing summary differs; refusing overwrite")
  invisible(object)
}

merge_stage_shards <- function(manifest, cfg, root = ".") {
  stopifnot(scope_id(manifest) == "all")
  phase <- lapply(c("1", "2"), function(stage) scope_manifest(manifest, cfg, stage))
  # Validate both complete phases before writing any full-study shard.
  for (p in phase) for (s in seq_len(cfg$shards)) {
    path <- shard_result_path(root, p, cfg, s)
    if (!file.exists(path)) stop("Both complete stages are required; missing ", path)
    validate_final(read_final(path), p, cfg, s)
  }
  for (s in seq_len(cfg$shards)) {
    stages <- lapply(phase, function(p) read_final(shard_result_path(root, p, cfg, s)))
    full <- manifest$tasks[manifest$tasks$shard_id == s, , drop = FALSE]
    status <- do.call(rbind, lapply(stages, `[[`, "task_status"))
    status <- status[match(full$global_task_id, status$global_task_id), , drop = FALSE]
    rownames(status) <- rownames(full)
    successes <- Filter(function(x) nrow(x) > 0L, lapply(stages, `[[`, "successful_results"))
    successful <- if (length(successes)) do.call(rbind, successes) else data.frame()
    if (nrow(successful)) successful <- successful[order(successful$global_task_id,
      match(successful$prior, cfg$priors), match(successful$parameter, c("lambda", "phi"))), , drop = FALSE]
    rownames(successful) <- NULL
    m <- stages[[1L]]$shard_metadata
    m$scope <- "all"
    m$expected_tasks <- nrow(full)
    m$successes <- sum(status$status == "success")
    m$failures <- sum(status$status == "failure")
    m$expected_fits <- sum(full$expected_fits)
    m$stage_sources <- lapply(stages, `[[`, "shard_metadata")
    m$started_utc <- min(vapply(m$stage_sources, `[[`, character(1), "started_utc"))
    m$ended_utc <- max(vapply(m$stage_sources, `[[`, character(1), "ended_utc"))
    m$elapsed_seconds <- sum(vapply(m$stage_sources, `[[`, numeric(1), "elapsed_seconds"))
    m$PBS_JOBID <- vapply(m$stage_sources, `[[`, character(1), "PBS_JOBID")
    m$execution_settings <- lapply(m$stage_sources, `[[`, "execution_settings")
    object <- list(successful_results = successful,
      failure_records = unlist(lapply(stages, `[[`, "failure_records"), recursive = FALSE),
      task_manifest = full, task_status = status, shard_metadata = m,
      diagnostic_draws = unlist(lapply(stages, `[[`, "diagnostic_draws"), recursive = FALSE),
      session_info = list(stage1 = stages[[1L]]$session_info, stage2 = stages[[2L]]$session_info))
    validate_final(object, manifest, cfg, s)
    path <- shard_result_path(root, manifest, cfg, s)
    if (file.exists(path)) {
      previous <- read_final(path)
      validate_final(previous, manifest, cfg, s)
      if (!identical(previous[names(object)], object))
        stop("Existing full shard differs from the two stages: ", path)
    } else atomic_rdata(object, path)
  }
  invisible(TRUE)
}
