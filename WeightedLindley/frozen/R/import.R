import_checkpoint_directory <- function(source_root, manifest, cfg, root = ".") {
  source_root <- normalizePath(source_root, mustWork = TRUE)
  root <- normalizePath(root, mustWork = TRUE)
  if (identical(source_root, root)) stop("Source and destination must differ")
  for (directory in c(source_root, root)) {
    locks <- list.files(file.path(directory, "locks"), pattern = "\\.lock$", full.names = TRUE)
    if (length(locks)) stop("Import requires both runs stopped with no active/stale locks: ", directory)
  }
  previous <- readRDS(file.path(source_root, "task_manifest.rds"))
  stopifnot(record_hashes_match(previous$code_hashes, cfg),
    identical(previous$config_id, cfg$config_id), identical(previous$tasks, manifest$tasks))
  old_cfg <- cfg
  old_cfg$code_hashes <- previous$code_hashes
  audit_manifest(previous, old_cfg)
  imported <- skipped <- 0L
  for (shard in seq_len(cfg$shards)) {
    files <- list.files(file.path(source_root, "checkpoints", sprintf("shard%02d", shard)),
      pattern = "^task_[0-9]{6}\\.rds$", full.names = TRUE)
    for (path in files) {
      id <- as.integer(sub("^task_([0-9]{6})\\.rds$", "\\1", basename(path)))
      task <- get_task(manifest, id)
      stopifnot(task$shard_id == shard)
      record <- readRDS(path)
      validate_record(record, task, cfg)
      target <- checkpoint_path(root, task)
      if (file.exists(target)) {
        existing <- readRDS(target)
        validate_record(existing, task, cfg)
        if (!identical(existing, record)) stop("Conflicting checkpoint, not overwritten: ", target)
        skipped <- skipped + 1L
      } else {
        atomic_write(target, function(tmp) {
          if (!file.copy(path, tmp, overwrite = FALSE)) stop("Checkpoint copy failed")
        })
        imported <- imported + 1L
      }
    }
  }
  report <- list(source = source_root, imported = imported, unchanged = skipped,
    imported_utc = utc_time(), source_code_hashes = previous$code_hashes,
    config_id = cfg$config_id, target_code_hashes = cfg$code_hashes)
  path <- tempfile("import-", tmpdir = file.path(root, "validation"), fileext = ".rds")
  atomic_rds(report, path)
  report
}
