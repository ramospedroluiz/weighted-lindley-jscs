source("R/completion.R")
ctx <- completion_bootstrap()
set.seed(19371)
seed_before <- .Random.seed
for (p in list(c(2.5, .7), c(1, 2), c(.02, .2))) {
  lambda <- p[1]
  phi <- p[2]
  expected <- ramos_log_prior(lambda, phi)
  actual <- ramos_backend$.fdb_weighted_lindley_log_prior(lambda, phi, "jeffreys")
  stopifnot(identical(actual, expected))
  jeffreys <- .5 * log((((lambda + phi)^2 + 2 * lambda + phi) *
    (phi * trigamma(phi) - 1) - 1)) - log(lambda) - log(lambda + phi)
  original <- wl_backend$.fdb_weighted_lindley_log_prior(lambda, phi, "jeffreys")
  stopifnot(abs(original - jeffreys) < 1e-12, abs(actual - original) > 1e-4)
}
stopifnot(identical(seed_before, .Random.seed))
task <- get_task(ctx$manifest, 1L)
old_streams <- task_subseeds(task$seed_state, 15L)
new_streams <- task_subseeds(task$seed_state, 18L)
stopifnot(identical(old_streams, new_streams[1:15]),
  !anyDuplicated(vapply(new_streams, paste, collapse = ",", FUN.VALUE = character(1))))
cat("PASS: private Ramos target, unchanged Jeffreys backend, deterministic quadrature and disjoint streams.\n")
