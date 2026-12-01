# Reproducing cpmeval's results with other packages

Each section below computes a result with cpmeval and with the package
it was modelled on, for the same model and data, and puts the two side
by side. Variable names start with the package that produced the result,
such as `cpmeval_c` and `survival_c`.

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

The comparisons use the clinical model and the model with the score.

``` r

models <- models[c("Clinical", "Clinical+PRS")]
```

The other packages need the rows with a missing predictor removed
beforehand, and each model’s predicted 5-year risk.

``` r

risks <- na_omit(cvd, cols = c("smoking", "sbp", "tc_hdl", "seifa")) # complete rows
risks[,
  clinical := predict_risk(model = models$Clinical, data = risks, tau = 5)
]
risks[,
  with_prs := predict_risk(
    model = models[["Clinical+PRS"]],
    data = risks,
    tau = 5
  )
]
```

cpmeval evaluates the two models once.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("harrell_c", "auc", "brier", "ipa"),
  thresholds = c(0.05, 0.10, 0.15),
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
estimates <- extract_data(x = performance, what = "estimates")
```

A small function picks out one metric, one value per model.

``` r

cpmeval_value <- function(id) fsubset(estimates, metric_id == id)$estimate
```

## Harrell’s C, with survival

[`survival::concordance()`](https://rdrr.io/pkg/survival/man/concordance.html)
with follow-up truncated at 5 years (`ymax = 5`), counting a pair as
concordant when the higher risk has the earlier event
(`reverse = TRUE`).

``` r

survival_c <- c(
  concordance(
    Surv(time, status) ~ clinical,
    data = risks,
    reverse = TRUE,
    ymax = 5
  )$concordance,
  concordance(
    Surv(time, status) ~ with_prs,
    data = risks,
    reverse = TRUE,
    ymax = 5
  )$concordance
)
```

The two side by side.

``` r

data.table(
  model = names(models),
  cpmeval_c = cpmeval_value("harrell_c"),
  survival_c = survival_c
)
#>           model cpmeval_c survival_c
#>          <char>     <num>      <num>
#> 1:     Clinical 0.7648130  0.7648130
#> 2: Clinical+PRS 0.8027682  0.8027682
```

## AUC, Brier score and IPA, with riskRegression

[`riskRegression::Score()`](https://rdrr.io/pkg/riskRegression/man/Score.html)
at 5 years.

``` r

score <- riskRegression::Score(
  list(Clinical = risks$clinical, "Clinical+PRS" = risks$with_prs),
  formula = Surv(time, status) ~ 1,
  data = risks,
  times = 5,
  metrics = c("auc", "brier"),
  summary = "ipa",
  se.fit = FALSE,
  conf.int = FALSE,
  contrasts = FALSE
)
riskRegression_brier <- qDT(score$Brier$score) |> fsubset(model != "Null model")
```

The two side by side.

``` r

data.table(
  model = names(models),
  cpmeval_auc = cpmeval_value("auc"),
  riskRegression_auc = score$AUC$score$AUC,
  cpmeval_brier = cpmeval_value("brier"),
  riskRegression_brier = riskRegression_brier$Brier,
  cpmeval_ipa = cpmeval_value("ipa"),
  riskRegression_ipa = riskRegression_brier$IPA
)
#>           model cpmeval_auc riskRegression_auc cpmeval_brier
#>          <char>       <num>              <num>         <num>
#> 1:     Clinical   0.7787496          0.7787496    0.06710939
#> 2: Clinical+PRS   0.8179649          0.8179649    0.06596112
#>    riskRegression_brier cpmeval_ipa riskRegression_ipa
#>                   <num>       <num>              <num>
#> 1:           0.06710939   0.1525942          0.1525942
#> 2:           0.06596112   0.1670936          0.1670936
```

## R², D, U, Q, g and the calibration slope, with rms

The model with the score refitted with
[`cph()`](https://rdrr.io/pkg/rms/man/cph.html), which both packages
take.

``` r

cph_fit <- cph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa +
    prs,
  data = cvd,
  x = TRUE,
  y = TRUE,
  surv = TRUE
)
```

The apparent values of
[`rms::validate()`](https://rdrr.io/pkg/rms/man/validate.html), which do
not depend on the resamples.

``` r

set.seed(2026)
rms_metrics <- validate(cph_fit, B = 2)[, "index.orig"] # apparent values only
```

rms uses the whole follow-up, so cpmeval’s `tau` is the end of
follow-up, 10 years.

``` r

cpmeval_metrics <- eval_performance(
  model = list(cph = cph_fit),
  data = cvd,
  tau = 10,
  metrics = c("dxy", "r2_nag", "slope", "d", "u", "q", "g"),
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The two side by side.

``` r

data.table(
  metric = names(rms_metrics),
  cpmeval = extract_data(x = cpmeval_metrics, what = "estimates")$estimate,
  rms = rms_metrics
)
#>    metric       cpmeval           rms
#>    <char>         <num>         <num>
#> 1:    Dxy  0.6027121278  0.6027121278
#> 2:     R2  0.1651569542  0.1651569542
#> 3:  Slope  1.0000000000  1.0000000000
#> 4:      D  0.0767026629  0.0767026629
#> 5:      U -0.0001308657 -0.0001308657
#> 6:      Q  0.0768335286  0.0768335286
#> 7:      g  1.2080833673  1.2080833673
```

A logistic regression of the 5-year outcome, fitted with
[`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html).

``` r

lrm_fit <- lrm(
  cvd_5y ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa +
    prs,
  data = cvd,
  x = TRUE,
  y = TRUE
)
```

Its apparent values from
[`rms::validate()`](https://rdrr.io/pkg/rms/man/validate.html), without
its Emax, which is 0 in the fitting data.

``` r

set.seed(2026)
rms_metrics <- validate(lrm_fit, B = 2)[, "index.orig"]
rms_metrics <- rms_metrics[names(rms_metrics) != "Emax"]
```

The same metrics from cpmeval.

``` r

cpmeval_metrics <- eval_performance(
  model = list(lrm = lrm_fit),
  data = cvd,
  metrics = c(
    "dxy",
    "r2_nag",
    "recal_intercept",
    "slope",
    "d",
    "u",
    "q",
    "brier",
    "g",
    "gp"
  ),
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The two side by side.

``` r

data.table(
  metric = names(rms_metrics),
  cpmeval = extract_data(x = cpmeval_metrics, what = "estimates")$estimate,
  rms = rms_metrics
)
#>        metric       cpmeval           rms
#>        <char>         <num>         <num>
#>  1:       Dxy  0.6248209141  0.6248209141
#>  2:        R2  0.2415718172  0.2415718172
#>  3: Intercept  0.0000000000  0.0000000000
#>  4:     Slope  1.0000000000  1.0000000000
#>  5:         D  0.1124233973  0.1124233973
#>  6:         U -0.0002631579 -0.0002631579
#>  7:         Q  0.1126865552  0.1126865552
#>  8:         B  0.0658755420  0.0658755420
#>  9:         g  1.3220120991  1.3220120991
#> 10:        gp  0.0944654041  0.0944654041
```

The calibration metrics of
[`rms::val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html), from the
lowess calibration curve.

``` r

rms_calibration <- val.prob(
  plogis(lrm_fit$linear.predictors),
  lrm_fit$y,
  pl = FALSE
)
```

The same metrics from cpmeval.

``` r

cpmeval_calibration <- eval_performance(
  model = list(lrm = lrm_fit),
  data = cvd,
  metrics = c("ici", "e90", "emax"),
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The two side by side.

``` r

data.table(
  metric = c("ICI (Eavg)", "E90", "Emax"),
  cpmeval = extract_data(x = cpmeval_calibration, what = "estimates")$estimate,
  rms = rms_calibration[c("Eavg", "E90", "Emax")]
)
#>        metric     cpmeval         rms
#>        <char>       <num>       <num>
#> 1: ICI (Eavg) 0.005034957 0.005034957
#> 2:        E90 0.008645672 0.008645672
#> 3:       Emax 0.136950787 0.136950787
```

## Net benefit, with dcurves

[`dcurves::dca()`](http://www.danieldsjoberg.com/dcurves/reference/dca.md)
at 5 years.

``` r

dcurves_nb <- dcurves::dca(
  Surv(time, status) ~ clinical + with_prs,
  data = risks,
  time = 5,
  thresholds = c(0.05, 0.10, 0.15),
  label = list(clinical = "Clinical", with_prs = "Clinical+PRS")
)
dcurves_nb <- qDT(dcurves_nb$dca) |>
  fselect(model = label, threshold, dcurves_nb = net_benefit)
```

cpmeval’s net benefits, with Treat All and Treat None.

``` r

cpmeval_nb <- extract_data(x = performance, what = "dca")
cpmeval_nb <- fsubset(
  cpmeval_nb,
  measure == "net_benefit",
  model,
  threshold,
  cpmeval_nb = estimate
)
```

The two side by side, matched by model and threshold.

``` r

join(
  cpmeval_nb,
  dcurves_nb,
  on = c("model", "threshold"),
  how = "inner",
  verbose = FALSE
)
#>           model threshold  cpmeval_nb  dcurves_nb
#> 1      Clinical      0.05  0.04851540  0.04851540
#> 2      Clinical      0.10  0.03209654  0.03209654
#> 3      Clinical      0.15  0.02624653  0.02624653
#> 4  Clinical+PRS      0.05  0.05443730  0.05443730
#> 5  Clinical+PRS      0.10  0.03792036  0.03792036
#> 6  Clinical+PRS      0.15  0.02797758  0.02797758
#> 7     Treat All      0.05  0.03864534  0.03864534
#> 8     Treat All      0.10 -0.01476325 -0.01476325
#> 9     Treat All      0.15 -0.07445521 -0.07445521
#> 10   Treat None      0.05  0.00000000  0.00000000
#> 11   Treat None      0.10  0.00000000  0.00000000
#> 12   Treat None      0.15  0.00000000  0.00000000
```

## Integrated weighted expected cost, with JMbayes2

The weight of the thresholds.

``` r

weight <- beta_weight(interval = c(0.05, 0.10), mode = 0.08)
```

cpmeval’s IWEC of the model with the score, with each kind of censoring
weights.

``` r

cpmeval_iwec <- sapply(c("ipcw", "model-based"), function(censoring) {
  iwec <- eval_performance(
    model = models["Clinical+PRS"],
    data = cvd,
    tau = 5,
    metrics = "iwec",
    threshold_weight = weight,
    iwec_censoring = censoring,
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  extract_data(x = iwec, what = "estimates")$estimate
})
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
#> Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

[`JMbayes2::tvIWEC()`](https://drizopoulos.github.io/JMbayes2/reference/tvIWEC.html)
with the same weight.

``` r

JMbayes2_iwec <- sapply(c("IPCW", "model-based"), function(censoring) {
  JMbayes2::tvIWEC(
    models[["Clinical+PRS"]],
    newdata = risks,
    Tstart = 0,
    Thoriz = 5,
    type_weights = censoring,
    shape1 = weight$shapes[1],
    shape2 = weight$shapes[2]
  )$metric
})
```

The two side by side.

``` r

data.table(
  censoring_weights = c("Inverse probability of censoring", "Model-based"),
  cpmeval_iwec = cpmeval_iwec,
  JMbayes2_iwec = JMbayes2_iwec
)
#>                   censoring_weights cpmeval_iwec JMbayes2_iwec
#>                              <char>        <num>         <num>
#> 1: Inverse probability of censoring   0.04088124    0.04088312
#> 2:                      Model-based   0.04145765    0.04146631
```

With inverse probability of censoring weights the two differ in the
sixth decimal. cpmeval reads the probability of remaining uncensored
just before each event time, as
[`riskRegression::Score()`](https://rdrr.io/pkg/riskRegression/man/Score.html)
does for the Brier score, and JMbayes2 reads it at the event time. With
model-based weights, cpmeval reads each censored row at its own
censoring time, whereas JMbayes2 0.6-6 reads every censored row at the
first censored row’s time.

## Tests of the predictors, with survival and rms

The likelihood-ratio test of the two nested models from
[`anova()`](https://rdrr.io/r/stats/anova.html).

``` r

survival_lr <- anova(models$Clinical, models[["Clinical+PRS"]])
```

cpmeval’s likelihood-ratio test of the score.

``` r

cpmeval_lr <- eval_anova(model = models, data = cvd) |>
  extract_data(what = "anova")
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
cpmeval_lr <- fsubset(cpmeval_lr, model == "Clinical+PRS" & variable == "prs")
```

The two side by side.

``` r

data.table(
  package = c("cpmeval", "survival"),
  statistic = c(cpmeval_lr$statistic, survival_lr$Chisq[2]),
  df = c(cpmeval_lr$df, survival_lr$Df[2]),
  p_value = c(cpmeval_lr$p.value, survival_lr[["Pr(>|Chi|)"]][2])
)
#>     package statistic    df      p_value
#>      <char>     <num> <num>        <num>
#> 1:  cpmeval  213.0379     1 2.986094e-48
#> 2: survival  213.0379     1 2.986094e-48
```

cpmeval’s Wald tests of each predictor and its nonlinear terms.

``` r

cpmeval_wald <- eval_anova(
  model = list(cph = cph_fit),
  data = cvd,
  test = "Chisq"
) |>
  extract_data(what = "anova")
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The same tests from `rms::anova()`.

``` r

rms_wald <- anova(cph_fit)
```

The two side by side.

``` r

data.table(
  term = cpmeval_wald$term,
  cpmeval_statistic = cpmeval_wald$statistic,
  rms_statistic = rms_wald[, "Chi-Square"],
  cpmeval_df = cpmeval_wald$df,
  rms_df = rms_wald[, "d.f."]
)
#>                term cpmeval_statistic rms_statistic cpmeval_df rms_df
#>              <char>             <num>         <num>      <num>  <num>
#>  1:             age      3.581110e+02  3.581110e+02          3      3
#>  2:       Nonlinear      3.426668e+01  3.426668e+01          2      2
#>  3:             sex      3.692849e+01  3.692849e+01          1      1
#>  4:         smoking      4.169414e+01  4.169414e+01          2      2
#>  5:             sbp      4.149336e+01  4.149336e+01          3      3
#>  6:       Nonlinear      5.498815e-01  5.498815e-01          2      2
#>  7:          tc_hdl      2.341370e+01  2.341370e+01          3      3
#>  8:       Nonlinear      5.095489e+00  5.095489e+00          2      2
#>  9:        diabetes      8.046836e+01  8.046836e+01          1      1
#> 10:     bp_lowering      1.899366e+01  1.899366e+01          1      1
#> 11:  lipid_lowering      4.468767e-02  4.468767e-02          1      1
#> 12:              af      1.613676e+01  1.613676e+01          1      1
#> 13:           seifa      1.439686e+01  1.439686e+01          4      4
#> 14:             prs      2.143663e+02  2.143663e+02          1      1
#> 15: TOTAL NONLINEAR      3.968646e+01  3.968646e+01          6      6
#> 16:           TOTAL      1.333510e+03  1.333510e+03         21     21
```

## Partial effects, with rms

cpmeval’s partial effect of age on the log odds.

``` r

cpmeval_effects <- eval_effects(model = list(lrm = lrm_fit), data = cvd)
cpmeval_age <- fsubset(cpmeval_effects$partial, variable == "age")
```

The same effect from
[`rms::Predict()`](https://rdrr.io/pkg/rms/man/Predict.html), centred at
the reference value.

``` r

distribution <- datadist(cvd)
options(datadist = distribution)
lrm_fit <- update(lrm_fit)
rms_age <- Predict(
  lrm_fit,
  age = as.numeric(cpmeval_age$value),
  ref.zero = TRUE
)
```

The two side by side at three ages.

``` r

data.table(
  age = as.numeric(cpmeval_age$value),
  cpmeval_log_odds = cpmeval_age$estimate,
  rms_log_odds = rms_age$yhat
)[c(1, 50, 100)]
#>         age cpmeval_log_odds rms_log_odds
#>       <num>            <num>        <num>
#> 1: 30.00000     -1.260146579 -1.260146579
#> 2: 54.25253      0.006352919  0.006352919
#> 3: 79.00000      2.199664130  2.199664130
```

The odds ratios between quartiles from
[`summary()`](https://rdrr.io/r/base/summary.html) of rms.

``` r

rms_summary <- summary(lrm_fit)
rms_summary <- rms_summary[rownames(rms_summary) == " Odds Ratio", ]
```

cpmeval’s odds ratios beside them.

``` r

cpmeval_summary <- fsubset(
  cpmeval_effects$summary,
  variable %in% c("age", "sbp", "tc_hdl", "prs")
)
data.table(
  predictor = cpmeval_summary$variable,
  cpmeval_odds_ratio = cpmeval_summary$ratio,
  rms_odds_ratio = rms_summary[1:4, "Effect"]
)
#>    predictor cpmeval_odds_ratio rms_odds_ratio
#>       <char>              <num>          <num>
#> 1:       age           1.331554       1.331554
#> 2:       sbp           1.474825       1.474825
#> 3:    tc_hdl           1.301335       1.301335
#> 4:       prs           2.196126       2.196126
```

## Proportional hazards, with survival

cpmeval’s tests of proportional hazards.

``` r

cpmeval_ph <- eval_ph(model = models[["Clinical+PRS"]])$tests
```

The same tests from
[`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html).

``` r

survival_ph <- cox.zph(models[["Clinical+PRS"]])$table
```

The two side by side.

``` r

data.table(
  term = cpmeval_ph$term,
  cpmeval_statistic = cpmeval_ph$statistic,
  survival_statistic = survival_ph[, "chisq"]
)
#>               term cpmeval_statistic survival_statistic
#>             <char>             <num>              <num>
#>  1:    rcs(age, 4)         2.5523890          2.5523890
#>  2:            sex         1.1282806          1.1282806
#>  3:        smoking         0.1371446          0.1371446
#>  4:    rcs(sbp, 4)         0.9927355          0.9927355
#>  5: rcs(tc_hdl, 4)         1.9443708          1.9443708
#>  6:       diabetes         0.1278787          0.1278787
#>  7:    bp_lowering         0.7298532          0.7298532
#>  8: lipid_lowering         0.2906757          0.2906757
#>  9:             af         0.8310027          0.8310027
#> 10:          seifa         1.4063346          1.4063346
#> 11:            prs         4.0621308          4.0621308
#> 12:         GLOBAL        15.3416605         15.3416605
```

## Cumulative incidence, with survival and cmprsk

cpmeval’s cumulative incidence of each cause at 5 years.

``` r

cpmeval_incidence <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause",
  tau = 5
) |>
  extract_data(what = "estimates")
```

The Aalen-Johansen estimates of survival and of cmprsk.

``` r

survival_incidence <- summary(
  survfit(Surv(time, factor(cause)) ~ 1, data = cvd),
  times = 5
)
cmprsk_incidence <- cmprsk::timepoints(
  cmprsk::cuminc(cvd$time, cvd$cause),
  5
)$est
```

The three side by side.

``` r

data.table(
  cause = c("Cardiovascular event", "Death from another cause"),
  cpmeval = cpmeval_incidence$estimate,
  survival = as.numeric(survival_incidence$pstate[, 2:3]),
  cmprsk = as.numeric(cmprsk_incidence)
)
#>                       cause cpmeval survival cmprsk
#>                      <char>   <num>    <num>  <num>
#> 1:     Cardiovascular event  0.0830   0.0830 0.0830
#> 2: Death from another cause  0.0412   0.0412 0.0412
```
