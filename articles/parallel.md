# Parallel computing and long runs

[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
runs its resamples in parallel through the future framework, and saves
them as they finish so that a run that stops can resume, on a laptop or
on a computing cluster.

## Fit the models

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)
```

The clinical model, a Cox model of a first cardiovascular event.

``` r

cvd <- qDT(cvd)
clinical <- coxph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa,
  data = cvd,
  x = TRUE # the design matrix, which cpmeval uses
)
```

The three models, named as they appear in tables and plots.

``` r

models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)
```

The variables and groups in words.

``` r

labels <- c(
  age = "Age",
  sex = "Sex",
  smoking = "Smoking",
  sbp = "Systolic blood pressure",
  tc_hdl = "Total to HDL cholesterol ratio",
  diabetes = "Diabetes",
  bp_lowering = "Blood pressure-lowering medicine",
  lipid_lowering = "Lipid-lowering medicine",
  af = "Atrial fibrillation",
  seifa = "IRSD quintile",
  prs = "Polygenic risk score",
  Overall = "Whole cohort"
)
```

## Run the resamples in parallel on your computer

A plan, set once per session, runs the resamples on several workers.

``` r

future::plan(future::multisession, workers = 2) # two background R sessions
```

The validation then runs as usual.

``` r

parallel_run <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "ipa"),
  reference = "Clinical",
  B = 10,
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE # TRUE shows a bar of the resamples done
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The plan back to one session.

``` r

future::plan(future::sequential)
```

Every core but one, on a computer of your own.

``` r

future::plan(future::multisession, workers = parallelly::availableCores() - 1)
```

## Get the same results in parallel and in sequence

`seed` fixes the random numbers of every resample, whatever the number
of workers.

``` r

sequential_run <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "ipa"),
  reference = "Clinical",
  B = 10,
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The two runs give the same estimates.

``` r

all.equal(parallel_run$estimates, sequential_run$estimates)
#> [1] TRUE
```

## Save a long run and resume it

With `save_dir`, the resamples are saved about once a minute, and the
same call resumes a run that stopped or reads a finished one.

``` r

future::plan(future::multisession, workers = 6)
validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  thresholds = seq(0, 0.15, by = 0.01),
  reference = "Clinical",
  added_value = TRUE,
  by = "sex",
  B = 500,
  keep_bootstrap = TRUE,
  save_dir = "runs/validation_500" # one folder per run
)
```

The call must keep the same models, data and arguments, and only
`show_progress` and the plan may change.
[`?validate_performance`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
lists the files of the folder.

## Run on a computing cluster

An R script, `validate.R`, starts one worker per core the scheduler gave
the job, each with one thread.

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)

clinical <- coxph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa,
  data = cvd,
  x = TRUE
)
models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)

workers <- parallelly::availableWorkers() # the cores from the scheduler
cluster <- parallelly::makeClusterPSOCK(
  workers,
  homogeneous = TRUE,
  rscript_libs = .libPaths(), # the same R library on every node
  rscript_envs = c(
    # one thread each, so that the workers do not compete for the cores
    OPENBLAS_NUM_THREADS = "1",
    OMP_NUM_THREADS = "1",
    MKL_NUM_THREADS = "1",
    R_DATATABLE_NUM_THREADS = "1"
  )
)
future::plan(future::cluster, workers = cluster)

validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  thresholds = seq(0, 0.15, by = 0.01),
  reference = "Clinical",
  by = "sex",
  B = 1000,
  save_dir = "runs/validation_1000", # resamples and result.rds
  show_progress = FALSE
)

future::plan(future::sequential)
parallel::stopCluster(cluster)
```

A PBS Pro job file, `validate.pbs`, asking for one node with 48 cores.

``` bash
#!/bin/bash
#PBS -N validate
#PBS -l select=1:ncpus=48:mpiprocs=48:mem=64gb
#PBS -l walltime=12:00:00
#PBS -j oe

cd "$PBS_O_WORKDIR"
module load R
Rscript validate.R
```

`mpiprocs` must equal `ncpus`, so that `availableWorkers()` sees every
core, and raising `select` adds nodes. The job is submitted with
`qsub validate.pbs`, and submitting it again after it runs out of time
resumes the run.
