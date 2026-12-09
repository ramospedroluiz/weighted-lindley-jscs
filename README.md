# Objective Bayesian Analysis for Weighted Lindley Lifetime Models

Enrique Achire, Pedro L. Ramos, Fernando A. Moala and Vera L.D. Tomazella.
Accepted by the Journal of Statistical Computation and Simulation.

[WeightedLindley](WeightedLindley) contains the R implementation, the 23 bearing
lifetimes (in `analysis_scripts/fit_application.R`), simulation design, seeds,
numerical summaries and diagnostic draws. Run the commands below from that
directory. Use R >= 4.1. The original cluster used R 4.4.3 on Linux.

These scripts are provided for replication. They include code prepared with
OpenAI Codex assistance. The authors report that they independently implemented
the analyses used for the accepted manuscript. Comparisons should use the
numerical values in the published article as the reference.

## Reproduce the numerical tables and plots

```sh
cd WeightedLindley
Rscript --vanilla run_local_tests.R
Rscript --vanilla reproduce.R
```

The tests check quadrature, the sampler interface and restart behavior using
synthetic tasks. The reproduction script fits all six weighted Lindley priors
to the bearing data, computes model comparisons by quadrature and generates
the survival and chain plots. This step includes MCMC and may take time.
It uses the published simulation summaries and selected diagnostic draws on a
fresh checkout. It reuses local analysis inputs if all three are present.

- `published/` contains the reference numerical results, including full-precision
  simulation summaries. The large individual simulation shards are excluded.
- `analysis/` holds regenerated results. Compare its application CSVs with
  `published/application/`. Small platform differences are possible.
- `manuscrito/` contains LaTeX table fragments. The article combines some
  panels and adjusts captions, spacing and table layout.
- `figuras/` contains the three PDF plots.

## Recompute the entire simulation (optional, computationally expensive)

There are 24 scenarios, 5,000 replications per scenario and six fits per
dataset. The five baseline methods in `frozen/study_config.csv` and the
Ramos method in `R/ramos_backend.R` use the same simulated samples.
The study originally reused validated baseline fits. The following procedure
computes every fit from scratch using the original task manifest.

On a Linux PBS cluster, adapt the R module and resource requests in the job
wrappers to local policy. The supplied wrappers request 20 CPUs each. Run the
initialization once in a fresh checkout, then submit the jobs.

```sh
Rscript --vanilla init_fresh.R
for f in run_complete??.job; do qsub "$f" || break; done
Rscript --vanilla check_progress.R
```

A planned pause returns code 75. Once a job has stopped, resubmit that same
wrapper in the same directory to resume. Retain all checkpoints. Run the
following only when all 20 final shards are present. Use a fresh checkout for
this workflow if you previously used the summary-only route.

```sh
Rscript --vanilla analysis_scripts/audit_simulation.R
Rscript --vanilla analysis_scripts/verify_report.R
Rscript --vanilla reproduce.R
```

The audit combines and validates all 20 shards, including failure records.
The independent check compares the recomputed numerical summaries. Archive
files in `published/` remain separate. Avoid editing the frozen code or
converting line endings because the implementation checks file hashes.

## Software provenance

The R routines needed from fitdistrBayes 0.5.0 are included under
`frozen/` with their [GPL-3 license](WeightedLindley/frozen/LICENSE) and
[source provenance](WeightedLindley/frozen/PROVENANCE.txt). The Ramos
adapter is specific to this study. No package download is needed.

