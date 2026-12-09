source("R/ramos_prior.R")
dir.create("validation", showWarnings = FALSE)
cases <- expand.grid(phi = c(.001, .01, .05, .1, .3, .7, 2, 10, 100, 1000),
  ratio = c(.001, .01, 1, 100, 10000))
rows <- vector("list", nrow(cases))
for (i in seq_len(nrow(cases))) {
  phi <- cases$phi[i]
  lambda <- phi * cases$ratio[i]
  a <- ramos_log_prior(lambda, phi)
  b <- ramos_log_prior_n(lambda, phi, 1024L)
  c <- ramos_log_prior_n(lambda, phi, 1024L, 5e-4)
  metric <- ramos_log_prior_n(lambda, phi, 1024L, details = TRUE)
  q <- lambda + phi
  M <- exp(lgamma(3 * phi) - 3 * phi * log(3) - 3 * lgamma(phi))
  analytic <- M * (q^2 * phi * (phi + 1/3) * (phi + 2/3) +
    lambda * q * (3 * q + 2) * phi * (phi + 1/3) +
    lambda^2 * (q + 1) * (3 * q + 1) * phi + lambda^3 * (q + 1)^2) / (lambda^2 * q^5)
  rows[[i]] <- data.frame(lambda = lambda, phi = phi, log_prior = a,
    log_error = a - b, derivative_step_error = b - c, Gll_relative_error = metric$Gll / analytic - 1)
  stopifnot(abs(a - b) < 3e-6, abs(b - c) < 1e-6, abs(metric$Gll / analytic - 1) < 2e-6)
}
rows <- do.call(rbind, rows)
write.csv(rows, "validation/quadrature_checks.csv", row.names = FALSE)

# Independent adaptive integration on log z and direct CDF finite differences.
cdf <- function(t, lambda, phi) (lambda * pgamma(lambda*t, phi) + phi * pgamma(lambda*t, phi+1)) / (lambda+phi)
direct_metric <- function(lambda, phi) {
  hl <- 1e-4 * lambda
  hp <- 1e-4 * phi
  integrand <- function(y, j, k) {
    z <- exp(y)
    t <- z / lambda
    dl <- (cdf(t, lambda+hl, phi) - cdf(t, lambda-hl, phi)) / (2*hl)
    dp <- (cdf(t, lambda, phi+hp) - cdf(t, lambda, phi-hp)) / (2*hp)
    d <- list(dl, dp)
    d[[j]] * d[[k]] * exp(dgamma(z, phi, log=TRUE) + y) * (lambda+z)/(lambda+phi)
  }
  lower <- log(qgamma(1e-10, phi))
  upper <- log(qgamma(1-1e-10, phi+1))
  gll <- integrate(integrand, lower, upper, j=1,k=1,rel.tol=1e-9,subdivisions=500L)$value
  gpp <- integrate(integrand, lower, upper, j=2,k=2,rel.tol=1e-9,subdivisions=500L)$value
  glp <- integrate(integrand, lower, upper, j=1,k=2,rel.tol=1e-9,subdivisions=500L)$value
  .5 * log(gll*gpp-glp^2)
}
for (p in list(c(2.5,.7), c(1,2), c(.02,.2), c(30,10)))
  stopifnot(abs(ramos_log_prior(p[1],p[2]) - direct_metric(p[1],p[2])) < 5e-6)
stopifnot(identical(ramos_log_prior(-1,.7), -Inf), identical(ramos_log_prior(2.5,0), -Inf))
cat("PASS: adaptive quadrature, analytic Gll, derivative-step checks, independent direct-CDF integration.\n")
print(apply(abs(rows[,c("log_error","derivative_step_error","Gll_relative_error")]),2,max))
