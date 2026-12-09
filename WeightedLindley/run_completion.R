source("R/completion.R")
ctx <- completion_bootstrap()
args <- commandArgs(trailingOnly = TRUE)
shard <- as.integer(args[1L])
if (length(args) != 1L || is.na(shard) || !shard %in% 1:20) stop("Usage: run_completion.R SHARD (01..20)")
if (.Platform$OS.type != "unix" || !nzchar(Sys.getenv("PBS_JOBID")))
  stop("Production requires Linux PBS; use tests for local validation")
roots <- completion_sources(ctx)
final <- completion_final_path(ctx, shard)
if (file.exists(final)) {
  validate_completion_final(readRDS(final), ctx, shard)
  cat("Job already complete; no fits repeated.\n")
  quit(status = 0)
}
lock <- file.path(ctx$root, "locks", sprintf("shard%02d.lock", shard))
dir.create(dirname(lock), recursive = TRUE, showWarnings = FALSE)
if (!dir.create(lock, showWarnings = FALSE)) stop("Job lock exists: inspect owner and qstat before removing a stale lock")
writeLines(c(Sys.getenv("PBS_JOBID"), utc_time()), file.path(lock, "owner.txt"))
status_code <- tryCatch({
  index <- baseline_index(ctx, shard, roots)
  status <- completion_status(ctx, shard, index)
  limit <- as.numeric(Sys.getenv("MAX_RUN_SECONDS", "64800"))
  if (!is.finite(limit) || limit <= 1800 || limit > 64800) stop("Runtime limit must be between 1800 and 64800 seconds")
  deadline <- Sys.time() + limit
  absolute <- Sys.getenv("STOP_BEFORE_UTC", "NONE")
  if (absolute != "NONE") {
    at <- as.POSIXct(absolute, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
    if (is.na(at)) stop("Invalid STOP_BEFORE_UTC")
    deadline <- min(deadline, at)
  }
  dispatch_before <- deadline - 1800
  save_progress <- function() {
    snapshot <- list(shard = shard, expected = nrow(status), status = status,
      legacy_known = length(ls(index)), updated_utc = utc_time(), PBS_JOBID = Sys.getenv("PBS_JOBID"),
      completion_hashes = ctx$hashes, dispatch_before = dispatch_before)
    atomic_rds(snapshot, file.path(ctx$root, "progress", sprintf("shard%02d.rds", shard)), replace = TRUE)
    cat(utc_time(), "shard", shard, "success", sum(status$status == "success"),
      "failure", sum(status$status == "failure"), "pending", sum(status$status == "pending"), "\n")
    flush.console()
  }
  save_progress()
  pending <- which(status$status == "pending")
  pending <- pending[order(status$replicate_id[pending], status$scenario_id[pending])]
  for (wave in split(pending, ceiling(seq_along(pending) / 80L))) {
    if (Sys.time() >= dispatch_before) break
    answers <- parallel::mclapply(status$global_task_id[wave], function(id) {
      if (Sys.time() >= dispatch_before) return("deferred")
      completion_one(get_task(ctx$manifest, id), ctx, index)
    }, mc.cores = 20L, mc.preschedule = FALSE, mc.set.seed = FALSE, mc.allow.recursive = FALSE)
    if (any(!vapply(answers, function(z) is.character(z) && length(z) == 1L &&
        z %in% c("success", "failure", "deferred"), logical(1))))
      stop("Worker failure outside fit handling; checkpoints retained")
    answers <- unlist(answers, use.names = FALSE)
    done <- answers != "deferred"
    status$status[wave[done]] <- answers[done]
    save_progress()
    if (any(!done)) break
  }
  if (any(status$status == "pending")) {
    cat("Planned pause; resume this job to finish pending tasks.\n")
    75L
  } else {
    finalize_completion(ctx, shard, roots)
    0L
  }
}, error = function(e) {message(conditionMessage(e)); 1L})
unlink(lock, recursive = TRUE)
quit(status = status_code)
