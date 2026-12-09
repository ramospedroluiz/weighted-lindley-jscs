source("R/runtime.R")
source("R/study_core.R")
source("R/execution.R")

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L || !grepl("^(0[1-9]|1[0-9]|20)$", args)) stop("Usage: run_simulation.R XX (01..20)")
  shard <- as.integer(args)
  cfg <- load_config()
  manifest <- readRDS("task_manifest.rds")
  audit_manifest(manifest, cfg)
  stage <- Sys.getenv("RUN_STAGE", "1")
  if (!stage %in% c("1", "2")) stop("RUN_STAGE must be 1 or 2")
  scoped <- scope_manifest(manifest, cfg, stage)
  final <- shard_result_path(".", scoped, cfg, shard)
  if (file.exists(final)) {
    validate_final(read_final(final), scoped, cfg, shard)
    cat("Existing stage final is valid; nothing to do.\n")
    return(0L)
  }
  if (.Platform$OS.type != "unix") stop("Production execution requires Linux; use run_local_tests.R locally")
  allocated <- suppressWarnings(as.integer(Sys.getenv("PBS_NCPUS", "20")))
  if (!is.na(allocated) && allocated < 20L) stop("PBS allocation is below 20 CPUs")
  if (!nzchar(Sys.getenv("PBS_JOBID"))) stop("Production runs must be submitted through PBS")
  started <- Sys.time()
  settings <- execution_settings(stage, started)
  cfg$execution_settings <- settings
  lock <- sprintf("locks/shard%02d.lock", shard)
  dir.create("locks", showWarnings = FALSE)
  if (!dir.create(lock, showWarnings = FALSE)) stop("Shard lock exists: ", lock,
    ". Check PBS before removing a stale lock; see README.")
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  writeLines(c(Sys.getenv("PBS_JOBID"), paste0("stage", stage), utc_time(), Sys.info()["nodename"]),
    file.path(lock, "owner.txt"))
  cat("Stage", stage, "soft finish", utc_time(settings$finish_before),
      "last task dispatch", utc_time(settings$dispatch_before), "\n")
  retry <- identical(toupper(Sys.getenv("RETRY_FAILED", "FALSE")), "TRUE")
  run_stage_tasks(scoped, cfg, shard, settings, workers = 20L,
    retry_failed = retry, started = started)
}

status <- tryCatch(main(), error = function(e) { message(conditionMessage(e)); 1L })
quit(save = "no", status = status)
