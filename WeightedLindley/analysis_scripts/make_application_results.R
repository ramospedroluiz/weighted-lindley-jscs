dir.create("analysis/application", recursive=TRUE, showWarnings=FALSE)
dir.create("manuscrito", showWarnings=FALSE)
dir.create("figuras", showWarnings=FALSE)
options(stringsAsFactors=FALSE)
x <- c(17.88,28.92,33,41.52,42.12,45.60,48.80,51.84,51.96,54.12,55.56,
  67.80,68.64,68.64,68.88,84.12,93.12,98.64,105.12,105.84,127.92,128.04,173.40)
p <- c("first-rule","jeffreys","independence-jeffreys","reference-lambda","reference-phi","ramos")
tag <- c("Jeffreys first rule","Jeffreys","Independence Jeffreys","Reference ($\\lambda$)","Reference ($\\phi$)","Ramos")
hpd <- function(v) { v<-sort(v); k<-ceiling(.95*length(v)); i<-which.min(v[k:length(v)]-v[1:(length(v)-k+1)]); c(v[i],v[i+k-1]) }
out <- c("\\begin{table}[htbp]","\\centering\\small",
  "\\caption{Bearing data: posterior means, mean MCSEs, and marginal 95\\% HPD intervals under the six WL priors.}",
  "\\label{tab:application-priors}","\\begin{tabular}{llrrr}","\\toprule",
  "Prior & Parameter & Mean & MCSE & 95\\% HPD interval \\\\","\\midrule")
rows <- list(); fits <- list()
for(i in seq_along(p)) {
  a <- readRDS(paste0("analysis/application/wl_",p[i],".rds")); stopifnot(a$passed)
  fits[[p[i]]] <- a$fit
  for(j in 1:2) {
    v <- a$fit$draws[[c("lambda","phi")[j]]]; ci <- hpd(v)
    row <- data.frame(prior=p[i],parameter=c("lambda","phi")[j],mean=mean(v),
      mcse=a$fit$summary$mcse_mean[j],lower=ci[1],upper=ci[2])
    rows[[length(rows)+1]] <- row
    out <- c(out,paste0(if(j==1) paste0("\\multirow{2}{*}{",tag[i],"}") else "",
      " & $\\",row$parameter,"$ & ",sprintf("%.4f & %.4f & (%.4f, %.4f)",row$mean,row$mcse,row$lower,row$upper)," \\\\"))
  }
  if(i<6) out <- c(out,"\\addlinespace[3pt]")
}
write.csv(do.call(rbind,rows),"analysis/application/estimates.csv",row.names=FALSE)
writeLines(c(out,"\\bottomrule","\\end{tabular}","\\end{table}"),"manuscrito/application_estimates.tex")
q <- readRDS("analysis/application/predictive_quadrature.rds")
crit <- read.csv("analysis/application/criteria.csv")
out <- c("\\begin{table}[htbp]","\\centering",
  "\\caption{Bearing data: model comparison. Smaller values are preferred; differences are small relative to predictive uncertainty.}",
  "\\label{tab:model-criteria}","\\begin{tabular}{lrrrr}","\\toprule",
  "Model & BIC & DIC & WAIC & LOOIC \\\\","\\midrule")
for(i in 1:3) out <- c(out,paste0(paste(c(crit$model[i],sprintf("%.2f",unlist(crit[i,-1]))),collapse=" & ")," \\\\"))
writeLines(c(out,"\\bottomrule","\\end{tabular}","\\end{table}"),"manuscrito/application_criteria.tex")
# Independent analytic checks, not a second discretization of the same grid.
ln_loo <- vapply(seq_along(x),function(i) {
  y<-log(x[-i]); n<-length(y); scale<-sd(y)*sqrt(1+1/n)
  dt((log(x[i])-mean(y))/scale,df=n-1,log=TRUE)-log(scale)-log(x[i])
},numeric(1))
stopifnot(max(abs(ln_loo-q$Lognormal$loo_point))<1e-8)
weibullZ <- function(data) {
  n<-length(data); y<-log(data); d<-y-max(y)
  f <- function(u) vapply(u,function(z) {
    if(!is.finite(z) || z>30 || z < -700) return(-Inf)
    k<-exp(z)
    lgamma(n)+(n-1)*z + k*sum(d)-sum(y)-n*log(sum(exp(k*d)))
  },numeric(1))
  m<-optimize(function(u) -f(u),c(-10,5))$minimum; peak<-f(m)
  peak+log(integrate(function(u) exp(f(u)-peak),-Inf,Inf,rel.tol=1e-10,subdivisions=1000)$value)
}
wb <- weibullZ(x)
wb_loo <- wb-vapply(seq_along(x),function(i) weibullZ(x[-i]),numeric(1))
stopifnot(max(abs(wb_loo-q$Weibull$loo_point))<1e-8)
m <- fits[["first-rule"]]$summary
stopifnot(all(abs(m$mean-q$WL$natural_means)<4*m$mcse_mean))
writeLines(c(paste("Max lognormal LOO discrepancy",max(abs(ln_loo-q$Lognormal$loo_point))),
  paste("Max Weibull LOO discrepancy",max(abs(wb_loo-q$Weibull$loo_point))),
  paste("WL quadrature posterior means",paste(q$WL$natural_means,collapse=", ")),
  paste("WL MCMC means",paste(m$mean,collapse=", "))),"analysis/application/independent_checks.txt")
t <- seq(0,200,length.out=301)
curves <- sapply(q,function(f) vapply(t,function(time) {
  e<-f$eta; w<-f$w
  surv<-if(f$model=="WL") { l<-exp(e[,1]);p<-exp(e[,2]);
    l/(l+p)*pgamma(time,p,rate=l,lower.tail=FALSE)+p/(l+p)*pgamma(time,p+1,rate=l,lower.tail=FALSE)
  } else if(f$model=="Lognormal") plnorm(time,e[,1],exp(e[,2]),lower.tail=FALSE) else
    pweibull(time,exp(e[,1]),exp(e[,2]),lower.tail=FALSE)
  sum(surv*w)
},numeric(1)))
write.csv(data.frame(time=t,curves),"analysis/application/survival_curves.csv",row.names=FALSE)
pdf("figuras/bearing_posterior_survival.pdf",width=7.1,height=4.6,pointsize=11)
par(mar=c(4,4,1,1),mgp=c(2.5,.7,0))
plot(c(0,sort(x),200),c(1,1-seq_along(x)/length(x),0),type="s",xlim=c(0,200),ylim=c(0,1),
  xlab="Bearing lifetime (millions of revolutions)",ylab="Survival probability",col="grey35",lwd=1.3)
matlines(t,curves,col=c("#0072B2","#D55E00","#009E73"),lty=1:3,lwd=2)
legend("topright",legend=c("Empirical survival","WL: Jeffreys first rule","Lognormal: reference","Weibull: reference"),
  col=c("grey35","#0072B2","#D55E00","#009E73"),lty=c(1,1,2,3),lwd=c(1.3,2,2,2),bty="n",cex=.8)
dev.off()
cat("Application tables, survival curves and independent checks completed.\n")
