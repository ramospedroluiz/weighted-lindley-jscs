# Configure a new run without historical checkpoints.
source("R/completion.R")
ctx <- completion_bootstrap()
if (file.exists("legacy_source.rds")) stop("Already configured. Resume in place.")
saveRDS(list(config_id = ctx$cfg$config_id, completion_hashes = ctx$hashes,
             roots = character()), "legacy_source.rds", version = 2)
cat("Ready for a fresh six-prior run. Reuse this directory for restarts.\n")
