dir.create("analysis/application", recursive=TRUE, showWarnings=FALSE)
dir.create("manuscrito", showWarnings=FALSE)
dir.create("figuras", showWarnings=FALSE)
options(stringsAsFactors=FALSE)
s <- read.csv("analysis/simulation_summary.csv")
d <- read.csv("analysis/diagnostics.csv")
p <- c("first-rule","jeffreys","independence-jeffreys","reference-lambda","reference-phi","ramos")
tag <- setNames(c("JR","J","IJ","$R_\\lambda$","$R_\\phi$","Ra"),p)
num <- function(x,k=4) sprintf(paste0("%.",k,"f"),x)
pair <- function(x,y,k=4) {
  digits <- function(v) if(v==0) k else min(8,max(k,ceiling(-log10(abs(v)))+1))
  paste0(num(x,digits(x))," (",num(y,digits(y)),")")
}
out <- app <- character()
for (censored in c(FALSE,TRUE)) for(setting in 1:2) {
  subset <- s[s$setting==setting & (s$target_censoring>0)==censored,]
  ids <- unique(subset$scenario_id)
  suffix <- paste0(if(censored) "cens" else "complete",setting)
  param <- if(setting==1) "(2.5,0.7)" else "(1,2)"
  head <- c("\\begin{table}[p]", "\\centering\\small",
    paste0("\\caption{",if(censored) "Right-censored" else "Complete", " data, $(\\lambda,\\phi)=",param,
      "$: posterior-mean bias, MSE (MCSE in parentheses), and 95\\% HPD coverage (CP). Each row uses 5000 datasets.}"),
    paste0("\\label{tab:sim-",suffix,"}"),"\\setlength{\\tabcolsep}{3pt}",
    paste0("\\begin{tabular}{",if(censored) "rrlrrrrrr" else "rlrrrrrr","}"),"\\toprule",
    paste0(if(censored) "$q$ & " else "","$n$ & Prior & \\multicolumn{3}{c}{$\\lambda$} & \\multicolumn{3}{c}{$\\phi$} \\\\"),
    paste0(if(censored) " & " else ""," & & Bias & MSE (MCSE) & CP & Bias & MSE (MCSE) & CP \\\\","\\midrule"))
  widths <- c("\\begin{table}[p]","\\centering\\small",
    paste0("\\caption{Mean widths of 95\\% HPD intervals (MCSE in parentheses), ",
      if(censored) "right-censored" else "complete", " data, $(\\lambda,\\phi)=",param,"$.}"),
    paste0("\\label{tab:width-",suffix,"}"),
    paste0("\\begin{tabular}{",if(censored) "rrlrr" else "rlrr","}"),"\\toprule",
    paste0(if(censored) "$q$ & " else "","$n$ & Prior & $\\lambda$ & $\\phi$ \\\\","\\midrule"))
  for (id in ids) {
    r <- subset[subset$scenario_id==id,]
    for (i in seq_along(p)) {
      a <- r[r$prior==p[i] & r$parameter=="lambda",]; b <- r[r$prior==p[i] & r$parameter=="phi",]
      prefix <- c(if(censored) if(i==1) paste0("\\multirow{6}{*}{",num(a$target_censoring,1),"}") else "",
        if(i==1) paste0("\\multirow{6}{*}{",a$n,"}") else "",tag[p[i]])
      head <- c(head,paste0(paste(c(prefix,num(a$bias,3),pair(a$mse,a$mse_mcse),num(a$coverage),
        num(b$bias,3),pair(b$mse,b$mse_mcse),num(b$coverage)),collapse=" & ")," \\\\"))
      widths <- c(widths,paste0(paste(c(prefix,pair(a$mean_width,a$width_mcse,3),pair(b$mean_width,b$width_mcse,3)),
        collapse=" & ")," \\\\"))
    }
    if(id!=tail(ids,1)) { head<-c(head,"\\addlinespace[3pt]"); widths<-c(widths,"\\addlinespace[3pt]") }
  }
  foot <- c("\\bottomrule","\\end{tabular}","\\end{table}")
  out <- c(out,head,foot)
  app <- c(app,widths,foot)
}
writeLines(out,"manuscrito/simulation_tables.tex")
diag <- c("\\begin{table}[htbp]","\\centering\\small",
  "\\caption{Diagnostic extrema over all 120000 fits per prior, considering both parameters. Extended fits use 16000 iterations per chain.}",
  "\\label{tab:diagnostics}","\\begin{tabular}{lrrrrr}","\\toprule",
  "Prior & Max. $\\widehat R$ & Min. bulk ESS & Min. tail ESS & Max. relative MCSE & Extended \\\\","\\midrule")
for(i in seq_len(nrow(d))) diag <- c(diag,paste0(paste(c(tag[d$prior[i]],num(d$max_rhat[i],4),
  floor(d$min_bulk_ess[i]),floor(d$min_tail_ess[i]),num(d$max_relative_mcse[i],4),d$extended[i]),collapse=" & ")," \\\\"))
writeLines(c(diag,"\\bottomrule","\\end{tabular}","\\end{table}",app),"manuscrito/simulation_tables_appendix.tex")
draws <- readRDS("analysis/ramos_diagnostic_draws.rds")
plot_diagnostic <- function(chains,path,title) {
  pdf(path,width=7.4,height=5.4,pointsize=10)
  par(mfrow=c(2,2),mar=c(3.3,3.7,2.3,.7),mgp=c(2,.6,0),oma=c(0,0,1,0))
  colors <- c("#0072B2","#D55E00","#009E73","#CC79A7")
  for(j in 1:2) {
    values <- sapply(chains,function(m) m[,j]); name <- colnames(chains[[1]])[j]
    matplot(values,type="l",lty=1,lwd=.35,col=adjustcolor(colors,.55),
      xlab="Retained iteration",ylab=name,main=paste(name,"trace"))
    a <- sapply(chains,function(m) as.numeric(acf(m[,j],lag.max=50,plot=FALSE)$acf))
    matplot(0:50,a,type="l",lty=1,col=colors,xlab="Lag",ylab="Autocorrelation",ylim=c(min(0,min(a)),1),
      main=paste(name,"ACF")); abline(h=0,col="grey70")
    if(j==1) legend("topright",legend=paste("Chain",1:4),col=colors,lty=1,bty="n",cex=.7)
  }
  mtext(title,outer=TRUE,cex=.9);dev.off()
}
# Replicate 1 is fixed in advance, rather than selected by visual appearance.
plot_diagnostic(draws[["110001"]]$chains,"figuras/ramos_censored_diagnostics.pdf",
  "Ramos prior: setting 1, n = 120, 40% expected censoring, replicate 1")
a <- readRDS("analysis/application/wl_first-rule.rds")
plot_diagnostic(a$fit$chains,"figuras/application_diagnostics.pdf","Bearing data: Jeffreys first-rule prior")
cat("Generated all 24 scenario tables, interval widths, diagnostics and two diagnostic figures.\n")
