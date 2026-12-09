cat("Job  Success Failure Pending Updated UTC\n")
for (s in 1:20) {
  path <- sprintf("progress/shard%02d.rds", s)
  p <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(p)) cat(sprintf("%02d no readable snapshot yet\n", s)) else
    cat(sprintf("%02d %8d %7d %7d %s\n", s, sum(p$status$status == "success"),
      sum(p$status$status == "failure"), sum(p$status$status == "pending"), p$updated_utc))
  flush.console()
}
cat("Counts refer to datasets processed under all SIX priors. Snapshots may lag one batch.\n")
