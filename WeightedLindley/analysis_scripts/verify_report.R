dir.create("analysis/application", recursive=TRUE, showWarnings=FALSE)
dir.create("manuscrito", showWarnings=FALSE)
dir.create("figuras", showWarnings=FALSE)
options(stringsAsFactors=FALSE)
o <- readRDS("results/wl6_combined_B5000.rds")
s <- read.csv("analysis/simulation_summary.csv")
z <- o$successful_results
key <- function(x) paste(x$scenario_id,x$prior,x$parameter,sep="|")
groups <- split(seq_len(nrow(z)),key(z))
stopifnot(length(groups)==288,all(lengths(groups)==5000),nrow(z)==1440000,
  all(o$task_status$status=="success"),length(o$failure_records)==0)
for(i in seq_len(nrow(s))) {
  r <- z[groups[[key(s[i,])]],]
  e <- r$estimate-r$truth
  values <- c(bias=sum(e)/5000,mse=sum(e^2)/5000,
    coverage=sum(r$lower<=r$truth & r$upper>=r$truth)/5000,
    mean_width=sum(r$upper-r$lower)/5000,
    bias_mcse=sqrt(var(e)/5000),mse_mcse=sqrt(var(e^2)/5000),
    width_mcse=sqrt(var(r$upper-r$lower)/5000))
  stopifnot(max(abs(values-unlist(s[i,names(values)])))<1e-11)
}
stopifnot(sum(z$attempts[z$parameter=="lambda"]>1)==3,
  all(z$ess_bulk>=1000),all(z$ess_tail>=1000),all(z$rhat<=1.01),
  all(z$mean_mcse/z$posterior_sd<=.025))
writeLines(c("PASS: independently recomputed all 288 summary cells from 1440000 parameter records.",
  "PASS: exactly 5000 replications per scenario/prior/parameter, 120000 datasets, 720000 fits.",
  "PASS: no terminal failures; all stored diagnostics meet thresholds; exactly three extended fits."),
  "analysis/independent_verification.txt")
cat(readLines("analysis/independent_verification.txt"),sep="\n")
