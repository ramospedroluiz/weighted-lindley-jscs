source("R/completion.R")
ctx <- completion_bootstrap()
stopifnot(all(ctx$cfg$scenarios$B == 5000L))
combine_completion(ctx)
