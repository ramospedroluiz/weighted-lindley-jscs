utc_time <- function(x = Sys.time()) format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

bundle_hashes <- function() {
  files <- c("study_config.csv", "R/study_core.R", "R/fitdistrBayes_functions.R", "R/runtime.R",
             "R/combine.R", "R/execution.R", "run_simulation.R", "compatibility/v1_code_hashes.rds")
  x <- unname(tools::md5sum(files))
  if (anyNA(x)) stop("Missing bundle source or configuration file")
  setNames(x, files)
}

load_config <- function() {
  if (getRversion() < "4.1.0") stop("R >= 4.1.0 is required; the target module is R/4.4.3-2")
  x <- read.csv("study_config.csv", stringsAsFactors = FALSE, check.names = FALSE)
  required <- c("scenario_id", "setting", "lambda", "phi", "n", "censoring", "B",
    "priors", "iterations", "warmup", "chains", "thin", "rhat", "ess", "relative_mcse")
  stopifnot(identical(names(x), required), nrow(x) == 24L,
    identical(as.integer(x$scenario_id), seq_len(24L)), all(x$B == 5000L),
    all(x$lambda > 0), all(x$phi > 0), all(x$n >= 2), all(x$thin == 1L))
  common <- required[8:length(required)]
  stopifnot(all(vapply(x[common], function(z) length(unique(z)) == 1L, logical(1))))
  hashes <- bundle_hashes()
  legacy <- readRDS("compatibility/v1_code_hashes.rds")
  scientific <- c("study_config.csv", "R/study_core.R", "R/fitdistrBayes_functions.R")
  stopifnot(identical(legacy[scientific], hashes[scientific]))
  list(mode = "production", prefix = "wl", scenarios = x,
    priors = strsplit(x$priors[1L], ";", fixed = TRUE)[[1L]],
    iter = as.integer(strsplit(x$iterations[1L], ";", fixed = TRUE)[[1L]]),
    warmup = as.integer(strsplit(x$warmup[1L], ";", fixed = TRUE)[[1L]]),
    chains = as.integer(x$chains[1L]), rhat = x$rhat[1L], ess = x$ess[1L],
    relative_mcse = x$relative_mcse[1L], shards = 20L,
    master_seed = 2026091501L, config_id = hashes[["study_config.csv"]], code_hashes = hashes,
    compatible_code_hashes = list(legacy))
}

record_hashes_match <- function(hashes, cfg) {
  identical(hashes, cfg$code_hashes) || any(vapply(cfg$compatible_code_hashes,
    function(previous) identical(previous, hashes), logical(1)))
}

scope_id <- function(manifest) if (is.null(manifest$scope)) "all" else manifest$scope

scope_manifest <- function(manifest, cfg, stage) {
  if (!stage %in% c("1", "2", "all")) stop("Stage must be 1, 2 or all")
  if (scope_id(manifest) != "all") stop("Scope selection requires the full manifest")
  if (stage == "all") return(manifest)
  size <- unique(cfg$scenarios$B)
  stopifnot(length(size) == 1L, size %% 2L == 0L)
  half <- size %/% 2L
  selected <- if (stage == "1") manifest$tasks$replicate_id <= half else
    manifest$tasks$replicate_id > half
  manifest$tasks <- manifest$tasks[selected, , drop = FALSE]
  manifest$scope <- paste0("stage", stage)
  manifest
}

results_directory <- function(root, manifest) {
  if (scope_id(manifest) == "all") file.path(root, "results") else
    file.path(root, "results", scope_id(manifest))
}

shard_result_path <- function(root, manifest, cfg, shard)
  file.path(results_directory(root, manifest), sprintf("%s_simu%02d_result.RData", cfg$prefix, shard))

atomic_write <- function(path, writer, replace = FALSE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(basename(path), ".tmp-"), tmpdir = dirname(path))
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writer(tmp)
  if (file.exists(path) && !replace) stop("Refusing to overwrite existing file: ", path)
  if (!file.rename(tmp, path)) stop("Atomic rename failed: ", path)
  invisible(path)
}

atomic_rds <- function(object, path, replace = FALSE)
  atomic_write(path, function(tmp) saveRDS(object, tmp, version = 2, compress = "gzip"), replace)

atomic_rdata <- function(object, path) {
  atomic_write(path, function(tmp) {
    env <- list2env(object, parent = emptyenv())
    save(list = names(object), envir = env, file = tmp, version = 2, compress = TRUE)
  })
}

make_manifest <- function(cfg, costs) {
  x <- cfg$scenarios
  stopifnot(length(costs) == nrow(x), all(is.finite(costs)), all(costs > 0))
  ids <- rep(x$scenario_id, times = x$B)
  reps <- unlist(lapply(x$B, seq_len), use.names = FALSE)
  n <- length(ids)
  tasks <- data.frame(global_task_id = seq_len(n), scenario_id = ids,
    replicate_id = reps, shard_id = integer(n), expected_fits = length(cfg$priors),
    estimated_cost = costs[match(ids, x$scenario_id)])
  RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
  set.seed(cfg$master_seed)
  seed <- .Random.seed
  seeds <- vector("list", n)
  for (i in seq_len(n)) {
    seeds[[i]] <- seed
    seed <- parallel::nextRNGStream(seed)
  }
  tasks$seed_state <- I(seeds)
  load <- numeric(cfg$shards)
  count <- integer(cfg$shards)
  order <- order(-tasks$estimated_cost, tasks$global_task_id)
  for (i in order) {
    available <- which(load == min(load))
    j <- available[which.min(count[available])]
    tasks$shard_id[i] <- j
    load[j] <- load[j] + tasks$estimated_cost[i]
    count[j] <- count[j] + 1L
  }
  object <- list(schema_version = 1L, mode = cfg$mode, config_id = cfg$config_id,
    code_hashes = cfg$code_hashes, master_seed = cfg$master_seed,
    rng_kind = c("L'Ecuyer-CMRG", "Inversion", "Rejection"), tasks = tasks,
    shards = cfg$shards, created_utc = utc_time(),
    balancing = "Longest-processing-time greedy allocation; costs in seconds per full task")
  audit_manifest(object, cfg)
  object
}

audit_manifest <- function(manifest, cfg, verify_sequence = TRUE) {
  stopifnot(identical(manifest$mode, cfg$mode), identical(manifest$config_id, cfg$config_id),
            identical(manifest$code_hashes, cfg$code_hashes), manifest$shards == cfg$shards)
  z <- manifest$tasks
  expected <- sum(cfg$scenarios$B)
  stopifnot(nrow(z) == expected, identical(as.integer(z$global_task_id), seq_len(expected)),
    !anyDuplicated(z$global_task_id), !anyDuplicated(paste(z$scenario_id, z$replicate_id)),
    all(z$shard_id %in% seq_len(cfg$shards)), all(z$expected_fits == length(cfg$priors)),
    all(is.finite(z$estimated_cost)), all(z$estimated_cost > 0))
  for (i in seq_len(nrow(cfg$scenarios))) {
    s <- cfg$scenarios[i, ]
    stopifnot(identical(sort(as.integer(z$replicate_id[z$scenario_id == s$scenario_id])), seq_len(s$B)))
  }
  stopifnot(all(vapply(z$seed_state, function(s) is.integer(s) && length(s) == 7L &&
    !anyNA(s) && s[1L] == 10407L, logical(1))),
    !anyDuplicated(vapply(z$seed_state, paste, character(1), collapse = ",")))
  if (verify_sequence) {
    RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
    set.seed(cfg$master_seed)
    seed <- .Random.seed
    for (i in seq_len(nrow(z))) {
      if (!identical(z$seed_state[[i]], seed)) stop("Unexpected RNG stream at task ", i)
      seed <- parallel::nextRNGStream(seed)
    }
  }
  invisible(TRUE)
}

get_task <- function(manifest, id) {
  i <- if (id <= nrow(manifest$tasks) && manifest$tasks$global_task_id[id] == id) id else
    match(id, manifest$tasks$global_task_id)
  if (is.na(i)) stop("Task is outside this manifest scope: ", id)
  z <- manifest$tasks[i, , drop = FALSE]
  stopifnot(z$global_task_id == id)
  list(global_task_id = as.integer(z$global_task_id), scenario_id = as.integer(z$scenario_id),
       replicate_id = as.integer(z$replicate_id), shard_id = as.integer(z$shard_id),
       seed_state = z$seed_state[[1L]], expected_fits = as.integer(z$expected_fits))
}

checkpoint_path <- function(root, task)
  file.path(root, "checkpoints", sprintf("shard%02d", task$shard_id),
            sprintf("task_%06d.rds", task$global_task_id))

validate_record <- function(record, task, cfg) {
  stopifnot(is.list(record), identical(record$schema_version, 1L),
    identical(record$mode, cfg$mode), identical(record$config_id, cfg$config_id),
    record_hashes_match(record$code_hashes, cfg), identical(record$task, task),
    record$status %in% c("success", "failure"), is.finite(record$elapsed_seconds),
    record$elapsed_seconds >= 0, is.list(record$method_attempts))
  z <- record$estimates
  if (nrow(z)) {
    stopifnot(all(z$global_task_id == task$global_task_id), all(z$scenario_id == task$scenario_id),
      all(z$replicate_id == task$replicate_id), all(z$shard_id == task$shard_id),
      all(z$prior %in% cfg$priors), all(z$parameter %in% c("lambda", "phi")),
      !anyDuplicated(paste(z$prior, z$parameter)), all(z$fit_status %in% c("success", "failure")))
    ok <- z$fit_status == "success"
    stopifnot(all(is.finite(z$estimate[ok])), all(z$estimate[ok] > 0),
      all(is.finite(z$lower[ok])), all(z$lower[ok] > 0),
      all(is.finite(z$upper[ok])), all(z$upper[ok] >= z$lower[ok]),
      all(z$rhat[ok] <= cfg$rhat), all(z$ess_bulk[ok] >= cfg$ess),
      all(z$ess_tail[ok] >= cfg$ess), all(z$mean_mcse[ok] / z$posterior_sd[ok] <= cfg$relative_mcse))
  }
  for (a in record$method_attempts) {
    stopifnot(length(a) >= 1L, length(a) <= length(cfg$iter))
  }
  seeds <- task_subseeds(task$seed_state, length(cfg$priors) * length(cfg$iter))
  for (prior in names(record$method_attempts)) {
    k <- match(prior, cfg$priors)
    stopifnot(!is.na(k))
    a <- record$method_attempts[[prior]]
    for (i in seq_along(a)) stopifnot(a[[i]]$attempt == i,
      identical(a[[i]]$seed_state, seeds[[(k - 1L) * length(cfg$iter) + i]]),
      a[[i]]$iterations == cfg$iter[i])
  }
  if (record$status == "success") {
    stopifnot(nrow(z) == 2L * task$expected_fits, all(z$fit_status == "success"), is.null(record$failure))
  } else stopifnot(is.list(record$failure), is.character(record$failure$message),
                   length(record$failure$message) == 1L, nzchar(record$failure$message))
  invisible(TRUE)
}

execute_checkpoint <- function(task, cfg, root = ".", retry_failed = FALSE,
                               task_runner = run_scientific_task) {
  path <- checkpoint_path(root, task)
  previous <- NULL
  if (file.exists(path)) {
    previous <- tryCatch(readRDS(path), error = function(e) stop("Corrupt checkpoint: ", path))
    validate_record(previous, task, cfg)
    if (previous$status == "success" || !retry_failed) return(previous$status)
    archive <- paste0(path, ".terminal-", format(Sys.time(), "%Y%m%dT%H%M%S"), "-", Sys.getpid())
    if (!file.copy(path, archive, overwrite = FALSE)) stop("Cannot archive terminal failure")
  }
  record <- tryCatch(task_runner(task, cfg), error = function(e) {
    list(schema_version = 1L, mode = cfg$mode, config_id = cfg$config_id,
      code_hashes = cfg$code_hashes, task = task, status = "failure", estimates = data.frame(),
      method_attempts = list(), diagnostics_draws = list(), stage = "worker",
      failure = list(stage = "worker", message = conditionMessage(e)),
      started_utc = utc_time(), ended_utc = utc_time(), elapsed_seconds = 0)
  })
  if (!is.null(previous)) record$previous_terminal_failure <- previous$failure
  validate_record(record, task, cfg)
  atomic_rds(record, path, replace = !is.null(previous))
  record$status
}

read_final <- function(path) {
  env <- new.env(parent = emptyenv())
  tryCatch(load(path, envir = env), error = function(e) stop("Cannot read final file: ", path))
  as.list(env)
}

validate_final <- function(object, manifest, cfg, shard) {
  required <- c("successful_results", "failure_records", "task_manifest", "task_status",
    "shard_metadata", "session_info", "diagnostic_draws")
  stopifnot(all(required %in% names(object)))
  m <- object$shard_metadata
  stopifnot(identical(m$mode, cfg$mode), identical(m$config_id, cfg$config_id),
    identical(m$code_hashes, cfg$code_hashes), m$shard_id == shard,
    identical(m$scope, scope_id(manifest)))
  expected <- manifest$tasks[manifest$tasks$shard_id == shard, , drop = FALSE]
  stopifnot(identical(object$task_manifest, expected))
  z <- object$task_status
  stopifnot(nrow(z) == nrow(expected), !anyDuplicated(z$global_task_id),
    setequal(z$global_task_id, expected$global_task_id),
    all(z$status %in% c("success", "failure")))
  z <- z[match(expected$global_task_id, z$global_task_id), , drop = FALSE]
  for (nm in c("scenario_id", "replicate_id", "shard_id")) stopifnot(all(z[[nm]] == expected[[nm]]))
  stopifnot(identical(unclass(z$seed_state), unclass(expected$seed_state)),
    m$expected_tasks == nrow(expected), m$successes == sum(z$status == "success"),
    m$failures == sum(z$status == "failure"), m$successes + m$failures == nrow(expected))
  failed <- vapply(object$failure_records, function(r) r$task$global_task_id, integer(1))
  stopifnot(!anyDuplicated(failed), setequal(failed, z$global_task_id[z$status == "failure"]))
  for (r in object$failure_records) validate_record(r, get_task(manifest, r$task$global_task_id), cfg)
  r <- object$successful_results
  if (nrow(r)) {
    stopifnot(all(r$global_task_id %in% expected$global_task_id),
      !anyDuplicated(paste(r$global_task_id, r$prior, r$parameter)),
      all(r$fit_status == "success"), all(r$prior %in% cfg$priors),
      all(r$parameter %in% c("lambda", "phi")), all(is.finite(r$estimate)),
      all(r$estimate > 0), all(is.finite(r$lower)), all(r$lower > 0),
      all(is.finite(r$upper)), all(r$upper >= r$lower),
      all(is.finite(r$rhat)), all(r$rhat <= cfg$rhat),
      all(is.finite(r$ess_bulk)), all(r$ess_bulk >= cfg$ess),
      all(is.finite(r$ess_tail)), all(r$ess_tail >= cfg$ess),
      all(is.finite(r$mean_mcse / r$posterior_sd)),
      all(r$mean_mcse / r$posterior_sd <= cfg$relative_mcse))
    match_task <- match(r$global_task_id, expected$global_task_id)
    for (nm in c("scenario_id", "replicate_id", "shard_id")) stopifnot(all(r[[nm]] == expected[[nm]][match_task]))
  }
  counts <- table(factor(r$global_task_id, levels = z$global_task_id))
  stopifnot(all(as.integer(counts) == 2L * z$successful_fits),
            all(as.integer(counts)[z$status == "success"] == length(cfg$priors) * 2L),
            sum(z$successful_fits) * 2L == nrow(r))
  invisible(TRUE)
}

finalize_shard <- function(manifest, cfg, shard, root = ".", workers = 1L, started = Sys.time()) {
  path <- shard_result_path(root, manifest, cfg, shard)
  if (file.exists(path)) {
    validate_final(read_final(path), manifest, cfg, shard)
    return(invisible(path))
  }
  selected <- manifest$tasks[manifest$tasks$shard_id == shard, , drop = FALSE]
  records <- lapply(selected$global_task_id, function(id) {
    task <- get_task(manifest, id)
    p <- checkpoint_path(root, task)
    if (!file.exists(p)) stop("Missing checkpoint for task ", id)
    r <- readRDS(p)
    validate_record(r, task, cfg)
    r
  })
  status <- selected[, c("global_task_id", "scenario_id", "replicate_id", "shard_id", "seed_state")]
  status$status <- vapply(records, `[[`, character(1), "status")
  status$successful_fits <- vapply(records, function(r) sum(r$estimates$fit_status == "success") %/% 2L, integer(1))
  status$elapsed_seconds <- vapply(records, `[[`, numeric(1), "elapsed_seconds")
  successful <- lapply(records, function(r) r$estimates[r$estimates$fit_status == "success", , drop = FALSE])
  successful <- Filter(function(x) nrow(x) > 0L, successful)
  object <- list(successful_results = if (length(successful)) do.call(rbind, successful) else data.frame(),
    failure_records = records[status$status == "failure"], task_manifest = selected, task_status = status,
    diagnostic_draws = setNames(lapply(records[status$replicate_id == 1L], function(r)
      list(task = r$task, data = r$observed_data, chains = r$diagnostics_draws)),
      status$global_task_id[status$replicate_id == 1L]),
    shard_metadata = list(schema_version = 1L, mode = cfg$mode, config_id = cfg$config_id,
      code_hashes = cfg$code_hashes, shard_id = shard, prefix = cfg$prefix, scope = scope_id(manifest),
      execution_settings = cfg$execution_settings,
      expected_tasks = nrow(selected), successes = sum(status$status == "success"),
      failures = sum(status$status == "failure"), expected_fits = sum(selected$expected_fits),
      workers = workers, PBS_JOBID = Sys.getenv("PBS_JOBID", unset = "local-test"),
      hostname = unname(Sys.info()["nodename"]), started_utc = utc_time(started),
      ended_utc = utc_time(), elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      R_version = R.version.string, backend = "fitdistrBayes 0.5.0 source functions",
      package_versions = vapply(c("base", "stats", "parallel", "compiler", "utils", "tools"),
        function(p) as.character(packageVersion(p)), character(1))), session_info = sessionInfo())
  validate_final(object, manifest, cfg, shard)
  atomic_rdata(object, path)
  path
}
