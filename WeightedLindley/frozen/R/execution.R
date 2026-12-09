execution_settings <- function(stage, started = Sys.time()) {
  x <- read.csv("execution_config.csv", stringsAsFactors = FALSE, na.strings = "")
  stopifnot(identical(as.integer(x$stage), 1:2), all(x$soft_limit_hours > 0),
    all(x$soft_limit_hours <= 18), all(x$dispatch_guard_minutes >= 0))
  row <- x[x$stage == as.integer(stage), ]
  limit <- as.numeric(Sys.getenv("MAX_RUN_SECONDS", as.character(row$soft_limit_hours * 3600)))
  guard <- row$dispatch_guard_minutes * 60
  if (!is.finite(limit) || limit <= guard || limit > 18 * 3600)
    stop("MAX_RUN_SECONDS must exceed the dispatch guard and not exceed 18 hours")
  text <- Sys.getenv("STOP_BEFORE_UTC", if (is.na(row$stop_before_utc)) "NONE" else row$stop_before_utc)
  finish <- started + limit
  if (toupper(text) != "NONE") {
    deadline <- as.POSIXct(text, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
    if (is.na(deadline)) stop("STOP_BEFORE_UTC must be NONE or YYYY-MM-DD HH:MM:SS in UTC")
    finish <- min(finish, deadline)
  }
  list(stage = as.integer(stage), soft_limit_seconds = limit,
    stop_before_utc = text, dispatch_guard_seconds = guard,
    finish_before = finish, dispatch_before = finish - guard)
}

ordered_stage_ids <- function(manifest, shard) {
  z <- manifest$tasks[manifest$tasks$shard_id == shard, , drop = FALSE]
  # Interleave scenarios from the beginning, instead of exhausting the easy ones first.
  z$global_task_id[order(z$replicate_id, z$scenario_id)]
}

run_stage_tasks <- function(manifest, cfg, shard, settings, root = ".", workers = 20L,
    retry_failed = FALSE, started = Sys.time(), task_runner = run_scientific_task,
    now = Sys.time, dispatch = NULL) {
  stopifnot(workers >= 1L, workers <= 20L)
  ids <- ordered_stage_ids(manifest, shard)
  statuses <- rep("missing", length(ids))
  for (i in seq_along(ids)) {
    task <- get_task(manifest, ids[i])
    path <- checkpoint_path(root, task)
    if (file.exists(path)) {
      record <- readRDS(path)
      validate_record(record, task, cfg)
      statuses[i] <- record$status
    }
  }
  pending <- which(statuses == "missing" | (retry_failed & statuses == "failure"))
  save_progress <- function() {
    atomic_rds(list(shard_id = shard, scope = scope_id(manifest), config_id = cfg$config_id,
      code_hashes = cfg$code_hashes, ids = ids, statuses = statuses, updated_utc = utc_time(),
      PBS_JOBID = Sys.getenv("PBS_JOBID"), execution_settings = settings),
      file.path(root, "progress", scope_id(manifest), sprintf("shard%02d.rds", shard)), replace = TRUE)
    cat(utc_time(), scope_id(manifest), "shard", shard, "success", sum(statuses == "success"),
      "failure", sum(statuses == "failure"), "missing", sum(statuses == "missing"), "\n")
  }
  save_progress()
  if (is.null(dispatch)) dispatch <- function(ids, fun) parallel::mclapply(ids, fun,
    mc.cores = workers, mc.preschedule = FALSE, mc.set.seed = FALSE, mc.allow.recursive = FALSE)
  # Four tasks per core reduce idle time; each child checks the deadline before starting.
  for (wave in split(pending, ceiling(seq_along(pending) / (4L * workers)))) {
    if (now() >= settings$dispatch_before) {
      cat("Dispatch deadline reached; unfinished tasks remain pending, not failures.\n")
      return(75L)
    }
    answers <- dispatch(ids[wave], function(id) {
      if (now() >= settings$dispatch_before) return("deferred")
      execute_checkpoint(get_task(manifest, id), cfg, root, retry_failed, task_runner)
    })
    if (any(!vapply(answers, function(x) is.character(x) && length(x) == 1L &&
      x %in% c("success", "failure", "deferred"), logical(1))))
      stop("Worker failure outside scientific error handling; checkpoints retained")
    answers <- unlist(answers, use.names = FALSE)
    done <- answers != "deferred"
    statuses[wave[done]] <- answers[done]
    save_progress()
    if (any(!done)) return(75L)
  }
  stopifnot(all(statuses %in% c("success", "failure")))
  finalize_shard(manifest, cfg, shard, root, workers, started)
  0L
}
