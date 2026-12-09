dir.create("analysis/application", recursive=TRUE, showWarnings=FALSE)
dir.create("manuscrito", showWarnings=FALSE)
dir.create("figuras", showWarnings=FALSE)
options(stringsAsFactors = FALSE)
x <- c(17.88,28.92,33,41.52,42.12,45.60,48.80,51.84,51.96,54.12,55.56,
  67.80,68.64,68.64,68.88,84.12,93.12,98.64,105.12,105.84,127.92,128.04,173.40)
logsum <- function(a) { m <- max(a); m + log(sum(exp(a-m))) }
gauss <- function(n, L) {
  k <- seq_len(n-1); b <- k/sqrt(4*k*k-1)
  J <- matrix(0,n,n); J[cbind(k,k+1)] <- b; J[cbind(k+1,k)] <- b
  e <- eigen(J, symmetric=TRUE)
  list(x=e$values*L, w=2*e$vectors[1,]^2*L)
}
logdensity <- function(eta, t, model) {
  eta <- matrix(eta,ncol=2)
  if (model == "WL") {
    l <- exp(eta[,1]); p <- exp(eta[,2])
    (p+1)*eta[,1]-log(l+p)-lgamma(p)+(p-1)*log(t)+log1p(t)-l*t
  } else if (model == "Lognormal") {
    dlnorm(t,meanlog=eta[,1],sdlog=exp(eta[,2]),log=TRUE)
  } else dweibull(t,shape=exp(eta[,1]),scale=exp(eta[,2]),log=TRUE)
}
loglike <- function(eta, data, model) {
  eta <- matrix(eta,ncol=2)
  n <- length(data)
  if (model == "WL") {
    l <- exp(eta[,1]); p <- exp(eta[,2])
    n*((p+1)*eta[,1]-log(l+p)-lgamma(p))+(p-1)*sum(log(data))+
      sum(log1p(data))-l*sum(data)
  } else if (model == "Lognormal") {
    -sum(log(data))-n*(eta[,2]+.5*log(2*pi))-
      (sum(log(data)^2)-2*eta[,1]*sum(log(data))+n*eta[,1]^2)/(2*exp(2*eta[,2]))
  } else {
    k <- exp(eta[,1]); b <- eta[,2]
    n*(eta[,1]-k*b)+(k-1)*sum(log(data))-
      rowSums(exp(outer(k,log(data))-k*b))
  }
}
grid <- function(data,model,N,L,full=FALSE) {
  start <- switch(model,WL=log(c(.05,3)),Lognormal=c(mean(log(data)),log(sd(log(data)))),
    Weibull=c(log(2),log(mean(data))))
  mode <- optim(start,function(e) -loglike(e,data,model),method="BFGS",
    hessian=TRUE,control=list(reltol=1e-12,maxit=1000))
  stopifnot(mode$convergence==0)
  A <- chol(solve(mode$hessian))
  g <- gauss(N,L); ij <- expand.grid(i=seq_len(N),j=seq_len(N))
  eta <- cbind(g$x[ij$i],g$x[ij$j]) %*% A
  eta <- sweep(eta,2,mode$par,"+")
  logw <- log(g$w[ij$i])+log(g$w[ij$j])+sum(log(diag(A)))
  ll <- loglike(eta,data,model)
  # All three chosen priors are constant in these integration coordinates.
  logZ <- logsum(ll+logw)
  if (!full) return(logZ)
  w <- exp(ll+logw-logZ)
  keep <- w > 1e-100
  eta <- eta[keep,,drop=FALSE]; ll <- ll[keep]; w <- w[keep]/sum(w[keep])
  pm <- colSums(eta*w)
  point <- sapply(data,function(t) logdensity(eta,t,model))
  lppd <- apply(point,2,function(a) logsum(a+log(w)))
  ml <- colSums(point*w)
  v <- colSums(sweep(point,2,ml,"-")^2*w)
  Dbar <- -2*sum(w*ll)
  list(logZ=logZ,eta=eta,w=w,model=model,N=N,L=L,
    criteria=c(BIC=-2*loglike(mode$par,data,model)+2*log(length(data)),
      DIC=2*Dbar+2*loglike(pm,data,model),WAIC=-2*sum(lppd-v)),
    waic_point=lppd-v,coordinate_means=pm,
    natural_means=if(model=="WL") colSums(exp(eta)*w) else NULL)
}
dir.create("analysis/application",showWarnings=FALSE)
all <- list(); checks <- list()
for (model in c("WL","Lognormal","Weibull")) {
  previous <- NULL
  for (j in 1:5) {
    N <- c(100,160,240,360,480)[j]; L <- c(14,20,24,24,28)[j]
    cat(model,"quadrature",N,L,"\n"); flush.console()
    f <- grid(x,model,N,L,TRUE)
    minus <- vapply(seq_along(x),function(i) grid(x[-i],model,N,L),numeric(1))
    f$loo_point <- f$logZ-minus
    f$criteria <- c(f$criteria,LOOIC=-2*sum(f$loo_point))
    checks[[length(checks)+1L]] <- data.frame(model=model,N=N,L=L,
      logZ=f$logZ,t(f$criteria),max_loo_change=if(is.null(previous)) NA_real_ else
        max(abs(f$loo_point-previous$loo_point)))
    print(checks[[length(checks)]])
    if(j==5) stopifnot(max(abs(f$criteria-previous$criteria))<1e-5,
      max(abs(f$loo_point-previous$loo_point))<1e-6)
    previous <- f
  }
  all[[model]] <- f
}
saveRDS(all,"analysis/application/predictive_quadrature.rds",version=2)
write.csv(do.call(rbind,checks),"analysis/application/quadrature_checks.csv",row.names=FALSE)
criteria <- do.call(rbind,lapply(all,function(f) data.frame(model=f$model,t(f$criteria))))
write.csv(criteria,"analysis/application/criteria.csv",row.names=FALSE)
print(criteria)
for(model in c("Lognormal","Weibull")) {
  d <- -2*(all[[model]]$loo_point-all$WL$loo_point)
  cat(model,"minus WL LOOIC",sum(d),"SE",sqrt(length(x)*var(d)),"\n")
}
