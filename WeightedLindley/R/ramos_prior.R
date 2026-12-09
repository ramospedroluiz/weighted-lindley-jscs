# Ramos cumulative-probability prior for the weighted Lindley distribution.
# Derivatives are at fixed t, then evaluated at z = lambda*t.
ramos_gauss_rule <- local({
  cache <- new.env(parent = emptyenv())
  function(n) {
    key <- as.character(n)
    if (!exists(key, cache, inherits = FALSE)) {
      j <- seq_len(n - 1L)
      off <- j / sqrt(4 * j^2 - 1)
      J <- matrix(0, n, n)
      J[cbind(j, j + 1L)] <- off
      J[cbind(j + 1L, j)] <- off
      e <- eigen(J, symmetric = TRUE)
      ord <- order(e$values)
      assign(key, list(u = (e$values[ord] + 1) / 2,
        w = e$vectors[1L, ord]^2), cache)
    }
    get(key, cache, inherits = FALSE)
  }
})

ramos_shape_terms <- local({
  cache <- new.env(parent = emptyenv())
  keys <- character()
  function(phi, nodes, shape_step) {
  key <- sprintf("%.17g:%d:%.17g", phi, nodes, shape_step)
  if (exists(key, cache, inherits = FALSE)) return(get(key, cache))
  rule <- ramos_gauss_rule(nodes)
  u <- rep(rule$u, 2L)
  z <- c(qgamma(rule$u, shape = phi), qgamma(rule$u, shape = phi + 1))
  logz <- log(z)
  zero <- z == 0
  if (any(zero)) logz[zero] <- (log(u[zero]) + lgamma(phi + 1)) / phi
  a <- exp(phi * logz - z - lgamma(phi))
  h <- shape_step / max(1, sqrt(phi))
  lower <- pgamma(z, shape = phi) <= .5
  deriv <- function(mult) {
    out <- numeric(length(z))
    out[lower] <- pgamma(z[lower], shape = phi * exp(mult * h))
    out[!lower] <- -pgamma(z[!lower], shape = phi * exp(mult * h), lower.tail = FALSE)
    out
  }
  phi_K <- (deriv(-2) - 8 * deriv(-1) + 8 * deriv(1) - deriv(2)) / (12 * h)
  if (any(zero)) phi_K[zero] <- u[zero] * (log(u[zero]) + lgamma(phi + 1) - phi * digamma(phi + 1))
  result <- list(z = z, a = a, phi_K = phi_K, d = logz - digamma(phi), w = rule$w)
  if (length(keys) >= 256L) {
    rm(list = keys[1L], envir = cache)
    keys <<- keys[-1L]
  }
  assign(key, result, cache)
  keys <<- c(keys, key)
  result
  }
})

ramos_log_prior_n <- function(lambda, phi, nodes = 128L, shape_step = 1e-3, details = FALSE) {
  if (length(lambda) != 1L || length(phi) != 1L || !is.finite(lambda) ||
      !is.finite(phi) || lambda <= 0 || phi <= 0) return(-Inf)
  terms <- ramos_shape_terms(phi, nodes, shape_step)
  z <- terms$z
  a <- terms$a
  q <- lambda + phi
  ratio <- lambda / q + z / q
  d_lambda <- a * (ratio + (lambda / q) / q)
  d_phi <- terms$phi_K - a * (phi / q) * (terms$d - 1 / q)
  weights <- c(terms$w * lambda / q, terms$w * phi / q)
  xx <- sum(weights * d_lambda^2)
  slope <- sum(weights * d_lambda * d_phi) / xx
  residual <- d_phi - slope * d_lambda
  rr <- sum(weights * residual^2)
  if (!is.finite(xx) || !is.finite(rr) || xx <= 0 || rr <= 0)
    stop("Ramos quadrature produced a degenerate metric")
  answer <- (log(xx) + log(rr)) / 2 - log(lambda) - log(phi)
  if (details) return(list(log_prior = answer, Gll = xx / lambda^2,
    Gpp = sum(weights * d_phi^2) / phi^2,
    Glp = sum(weights * d_lambda * d_phi) / (lambda * phi)))
  answer
}

ramos_log_prior <- function(lambda, phi, tolerance = 1e-6) {
  previous <- ramos_log_prior_n(lambda, phi, 64L)
  if (identical(previous, -Inf)) return(previous)
  for (n in c(128L, 256L, 512L, 1024L)) {
    current <- ramos_log_prior_n(lambda, phi, n)
    if (abs(current - previous) <= tolerance) return(current)
    previous <- current
  }
  stop("Ramos quadrature did not meet the log-prior tolerance; no surrogate substituted")
}
