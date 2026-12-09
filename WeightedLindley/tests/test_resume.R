source("R/completion.R")
ctx <- completion_bootstrap()
bundle <- ctx$root
fixture <- tempfile("resume-fixture-", tmpdir = file.path(bundle, "validation"))
dir.create(fixture, recursive = TRUE)
ctx$root <- file.path(fixture, "new")
dir.create(ctx$root)
ctx$manifest$tasks <- ctx$manifest$tasks[ctx$manifest$tasks$replicate_id <= 20L, ]
ctx$cfg$scenarios$B <- 20L
ctx$cfg$mode <- ctx$manifest$mode <- "synthetic-test"
legacy <- file.path(fixture, "old")
dir.create(legacy)
counts <- c(baseline = 0L, ramos = 0L)
fake_rows <- function(task, priors) {
  do.call(rbind, lapply(priors, function(prior) do.call(rbind,
    lapply(c("lambda", "phi"), function(parameter) {
      s <- ctx$cfg$scenarios[task$scenario_id, ]
      truth <- s[[parameter]]
      data.frame(global_task_id=task$global_task_id,scenario_id=task$scenario_id,
        replicate_id=task$replicate_id,shard_id=task$shard_id,prior=prior,parameter=parameter,
        fit_status="success",truth=truth,estimate=truth*1.01,error=truth*.01,
        squared_error=(truth*.01)^2,lower=truth*.8,upper=truth*1.2,covered=TRUE,width=truth*.4,
        events=as.integer(s$n*(1-s$censoring)),actual_censoring=s$censoring,rhat=1,
        ess_bulk=4000,ess_tail=4000,mean_mcse=.001,posterior_sd=.1,attempts=1L,seconds=.1)
    }))))
}
fake_baseline <- function(task, cfg) {
  counts["baseline"] <<- counts["baseline"] + 1L
  list(schema_version=1L,mode=cfg$mode,config_id=cfg$config_id,code_hashes=cfg$code_hashes,
    task=task,status="success",estimates=fake_rows(task,cfg$priors),method_attempts=list(),
    diagnostics_draws=list(),failure=NULL,elapsed_seconds=.1)
}
fake_ramos <- function(task, ctx) {
  counts["ramos"] <<- counts["ramos"] + 1L
  failed <- task$global_task_id == 3L
  list(task=task,config_id=ctx$cfg$config_id,completion_hashes=ctx$hashes,prior="ramos",
    status=if(failed) "failure" else "success",
    estimates=if(failed) data.frame() else fake_rows(task,"ramos"),
    attempts=list(list(seed_state=task_subseeds(task$seed_state,18L)[[16L]])),
    error=if(failed) "Injected terminal test failure" else NULL)
}
expect_error <- function(expr) stopifnot(inherits(tryCatch({force(expr);NULL},error=identity),"error"))
ids1 <- ctx$manifest$tasks$global_task_id[ctx$manifest$tasks$shard_id == 1L]
ids2 <- head(ctx$manifest$tasks$global_task_id[ctx$manifest$tasks$shard_id == 2L],6L)
for (id in c(ids1,ids2)) execute_checkpoint(get_task(ctx$manifest,id),ctx$cfg,legacy,task_runner=fake_baseline)
finalize_shard(ctx$manifest,ctx$cfg,1L,legacy)
legacy_files <- list.files(legacy, recursive=TRUE, full.names=TRUE)
before <- tools::md5sum(legacy_files)
counts[] <- 0L
expect_error(combine_completion(ctx))
for (shard in 1:20) {
  index <- baseline_index(ctx,shard,legacy)
  ids <- ctx$manifest$tasks$global_task_id[ctx$manifest$tasks$shard_id==shard]
  for (id in ids) completion_one(get_task(ctx$manifest,id),ctx,index,fake_baseline,fake_ramos)
  saved <- counts
  for (id in ids) completion_one(get_task(ctx$manifest,id),ctx,index,fake_baseline,fake_ramos)
  stopifnot(identical(counts,saved))
  finalize_completion(ctx,shard,legacy)
}
stopifnot(counts["baseline"]==450L,counts["ramos"]==480L,
  identical(before,tools::md5sum(legacy_files)))
all <- combine_completion(ctx)
again <- combine_completion(ctx)
stopifnot(identical(all,again),nrow(all$task_status)==480L,
  sum(all$task_status$status=="failure")==1L)
summary <- read.csv(file.path(ctx$root,"results","wl6_summary_B5000.csv"))
stopifnot(nrow(summary)==288L,all(summary$B_expected==20L),
  all(summary$B_success[summary$prior=="ramos" & summary$scenario_id==1L]==19L),
  all(summary$B_success[summary$prior!="ramos"]==20L))
task <- get_task(ctx$manifest,1L)
path <- ramos_path(ctx,task)
r <- readRDS(path)
bad <- r
bad$completion_hashes[1L] <- "incompatible"
expect_error(validate_ramos(bad,task,ctx))
bad <- readRDS(completion_final_path(ctx,1L))
bad$successful_results <- bad$successful_results[-1L,]
expect_error(validate_completion_final(bad,ctx,1L))
stopifnot(!identical(task_subseeds(task$seed_state,18L)[[16L]],
  task_subseeds(task$seed_state,18L)[[1L]]))
cat("PASS: 480 synthetic tasks; 30 legacy tasks reused, 450 computed, 480 Ramos additions.\n")
cat("PASS: resume repeats zero fits; legacy hashes unchanged; all 20 shards combine idempotently.\n")
cat("PASS: missing jobs, incompatible hashes, missing estimates rejected; terminal failure remains explicit.\n")
writeLines(c("PASS",utc_time(),"Synthetic fixtures only; no scientific simulation results.",
  "480 tasks; 30 reused; 450 new baseline tasks; 480 new Ramos tasks; 1 injected terminal failure",
  paste("fixture",fixture)),file.path(bundle,"validation","resume_test.txt"))
