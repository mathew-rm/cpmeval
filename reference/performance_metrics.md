# Performance metrics

The metrics computed by
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
and how each is computed.

In the formulas below, \\\hat p_i\\ is the predicted risk of row \\i\\,
which for survival models is the risk of the event by \\\tau\\, \\1 -
\hat S_i(\tau)\\. \\\eta_i\\ is the linear predictor and \\n\\ the
number of rows evaluated. \\\bar y\\ is the observed risk, which is the
proportion of events for binary outcomes and one minus the Kaplan-Meier
estimate at \\\tau\\ for survival outcomes.

For survival models every metric is at \\\tau\\. Those from the linear
predictor (`dxy` aside: `d`, `slope`, `u`, `q`, `g`, the R² measures and
the fraction of new information from the likelihood ratio) use the
follow-up censored at \\\tau\\: an event after \\\tau\\ counts as
censored at \\\tau\\. With \\\tau\\ at the last follow-up time they are
those of
[`rms::validate.cph()`](https://rdrr.io/pkg/rms/man/validate.cph.html).

Survival models are cause-specific. When competing events are coded as
censored, \\1 - \hat S_i(\tau)\\ is the risk in the absence of competing
events, not the cumulative incidence.

## Metrics

|                   |              |                |                     |
|-------------------|--------------|----------------|---------------------|
| id                | Binary label | Survival label | Category            |
| `harrell_c`       |              | Harrell's C    | Discrimination      |
| `uno_c`           |              | Uno's C        | Discrimination      |
| `auc`             | AUC          | AUC(t)         | Discrimination      |
| `dxy`             | Dxy          | Dxy            | Discrimination      |
| `d`               | D            | D              | Discrimination      |
| `oe`              | O/E ratio    | O/E ratio      | Calibration         |
| `citl`            | CITL         |                | Calibration         |
| `recal_intercept` | Intercept    |                | Calibration         |
| `slope`           | Slope        | Slope          | Calibration         |
| `ici`             | ICI          | ICI            | Calibration         |
| `e50`             | E50          | E50            | Calibration         |
| `e90`             | E90          | E90            | Calibration         |
| `emax`            | Emax         | Emax           | Calibration         |
| `eci`             | ECI          | ECI            | Calibration         |
| `u`               | U            | U              | Calibration         |
| `brier`           | Brier        | Brier          | Overall performance |
| `ipa`             | IPA          | IPA            | Overall performance |
| `q`               | Q            | Q              | Overall performance |
| `g`               | g            | g              | Risk separation     |
| `gp`              | gp           |                | Risk separation     |
| `tg`              | TG           | TG             | Risk separation     |
| `tg_std`          | TG (Std)     | TG (Std)       | Risk separation     |
| `r2_nag`          | R²(Nag)      | R²(Nag)        | Pseudo-R2           |
| `r2_n`            | R²(n)        | R²(n)          | Pseudo-R2           |
| `r2_pn`           | R²(p,n)      | R²(p,n)        | Pseudo-R2           |
| `r2_m`            | R²(m)        | R²(m)          | Pseudo-R2           |
| `r2_pm`           | R²(p,m)      | R²(p,m)        | Pseudo-R2           |
| `iwec`            | IWEC         | IWEC           | Clinical utility    |

`"all"` includes `iwec` when `threshold_weight` is given.

## Default metrics

`metrics = "core"`, the default, computes the following metrics:

- survival models: `harrell_c`, `auc`, `oe`, `slope`, `ici`, `brier`,
  `ipa`, `r2_nag` and `r2_pm`;

- binary models: `auc`, `oe`, `slope`, `ici`, `brier`, `ipa`, `r2_nag`
  and `r2_pm`.

Other metrics can be added to these, for example with
`metrics = c("core", "tg_std")`.

## Recalibration fit

The recalibration intercept \\a\\ and slope \\b\\, D, U, Q, g, gp and
the pseudo-R² come from a regression of the outcome on \\\eta\\ in
`data` (Harrell 2015; Van Calster et al. 2016): a logistic regression
for binary models, and a Cox regression that keeps the model's strata
for survival models.

\\LR\\ is the likelihood-ratio \\\chi^2\\ of this fit and
\\L\_{\mathrm{recal}}\\ its \\-2\\ log-likelihood. \\L_0\\ is the \\-2\\
log-likelihood of the null model, and \\L\_{01}\\ that of the
predictions as issued (intercept 0, slope 1).

With `fitting_data = TRUE`, the models are taken as fitted. Then \\a =
0\\ and \\b = 1\\, \\LR\\ is that of the model, U is \\-2 / n\\ for
binary and \\-2 / L_0\\ for survival models, and the recalibrated risks
are the predicted risks. A survival model is taken as fitted only when
no event falls after \\\tau\\, the only case in which a refit would give
\\b = 1\\. Otherwise it is refitted on the follow-up censored at
\\\tau\\, as on new data, and U is \\(L\_{01} - L\_{\mathrm{recal}} - 2)
/ L_0\\, which is \\-2 / L_0\\ when the two likelihoods coincide. For a
penalised [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) fit, D
uses the fit's `"Model L.R."` and the pseudo-R² the penalised likelihood
ratio, as in
[`rms::validate.lrm()`](https://rdrr.io/pkg/rms/man/validate.lrm.html).

## Discrimination

- `harrell_c`: the proportion of comparable pairs in which the row with
  the earlier event has the higher \\\hat p\\, for event times up to
  \\\tau\\ (Harrell et al. 1996).

- `uno_c`: Harrell's C with Uno's inverse probability of censoring
  weights (Uno et al. 2011).

- `auc`: the area under the ROC curve. For survival models it is the
  cumulative/dynamic AUC(t), in which cases have the event by \\\tau\\
  and controls are event-free at \\\tau\\, with inverse probability of
  censoring weights (Blanche et al. 2013).

- `dxy`: Somers' rank correlation (Harrell 2015). For binary models it
  is (concordant - discordant) / (concordant + discordant + pairs tied
  on \\\eta\\). For survival models it is \\2C - 1\\, with \\C\\ the
  Harrell's C above.

- `d`: the discrimination index, \\(LR - 1) / n\\ for binary and
  \\(LR - 1) / L_0\\ for survival models (Harrell 2015).

## Calibration

- `oe`: \\\bar y\\ divided by the mean of \\\hat p\\ (Debray et al.
  2017).

- `citl`: calibration-in-the-large, the intercept with the slope fixed
  at 1 (a logistic regression with \\\eta\\ as offset) (Van Calster et
  al. 2016).

- `recal_intercept`, `slope`: \\a\\ and \\b\\; 0 and 1 for a calibrated
  model (Van Calster et al. 2016). The calibrated linear predictor is
  \\a + b\eta\\. For survival models, \\b\\ is the coefficient of a Cox
  regression of the outcome on \\\eta\\, on the follow-up censored at
  \\\tau\\ (McLernon et al. 2023).

- `ici`, `e50`, `e90`, `emax`: the mean, median, 90th percentile and
  maximum of \\\|\hat p_i - \tilde p_i\|\\, where \\\tilde p_i\\ is the
  smoothed observed risk at \\\hat p_i\\. `eci` is 100 times the mean of
  \\(\hat p_i - \tilde p_i)^2\\. Their optimism-corrected values in
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
  are read from the corrected calibration curve instead; see its
  Details. The smoothers, chosen with `smooth_method`, are

  - `"lowess"`, binary, the default: locally weighted linear regression
    of the outcome on \\\hat p\\, with span `span` (2/3 by default) and
    without robustness iterations, as
    [`rms::val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html).

  - `"loess"`, survival, the default: LOESScd (van Klaveren et al.
    2026), as `rms::val.surv(method = "loess")`. The indicators of an
    event before \\\tau\\, each divided by its probability of remaining
    uncensored (from a Cox model of the censoring on `cens_formula`),
    are smoothed on \\1 - \hat p\\ by lowess with span `span` (0.75 by
    default) and without robustness iterations, and limited to \\\[0,
    1\]\\.

  - `"loess"`, binary: local quadratic regression of the outcome on
    \\\hat p\\ with span `span` (0.75 by default), limited to \\\[0,
    1\]\\.

  - `"rcs"`, binary: logistic regression of the outcome on a restricted
    cubic spline of \\\mathrm{logit}(\hat p)\\ with `n_knots` knots.

  - `"rcs"`, survival: Cox regression of the outcome on a restricted
    cubic spline of \\\log(-\log(1 - \hat p))\\, read at \\\tau\\
    (Austin et al. 2020).

  - `"hare"`: hazard regression (HARE) of the outcome on
    \\\log(-\log(1 - \hat p))\\ with at most `hare_maxdim` dimensions,
    read at \\\tau\\.

- `u`: the unreliability index, \\(L\_{01} - L\_{\mathrm{recal}} - 2) /
  n\\ for binary and \\(L\_{01} - L\_{\mathrm{recal}}) / L_0\\ for
  survival models (Harrell 2015).

## Overall performance

- `brier`: the mean of \\(y_i - \hat p_i)^2\\; for survival models, at
  \\\tau\\ with inverse probability of censoring weights (Gerds and
  Schumacher 2006).

- `ipa`: the index of prediction accuracy, one minus the ratio of the
  Brier score to that of the null model, which predicts \\\bar y\\ for
  every row (Kattan and Gerds 2018).

- `q`: the quality index, D - U, a logarithmic score of the predictions
  (Harrell 2015).

## Risk separation

- `g`: Gini's mean difference of \\b\eta\\ (Harrell 2015). For a
  stratified Cox model, it is taken over all strata together, as by
  [`rms::validate.cph()`](https://rdrr.io/pkg/rms/man/validate.cph.html).

- `gp`: Gini's mean difference of the recalibrated risks,
  \\\mathrm{logit}^{-1}(a + b\eta)\\ (Harrell 2015).

- `tg`, `tg_std`: the total gain, the mean of \\\|\hat p_i - \bar y\|\\,
  and the standardised total gain, TG divided by \\2 \bar y (1 - \bar
  y)\\ (Choodari-Oskooei et al. 2015).

## Pseudo-R2

- `r2_nag`: Nagelkerke's R², \\(1 - e^{-LR/n}) / (1 - e^{-L_0/n})\\
  (Nagelkerke 1991).

- `r2_n`, `r2_pn`, `r2_m`, `r2_pm` (Harrell, *Pseudo R² measures*): the
  likelihood-ratio R², \\1 - e^{-LR/n}\\, and its version adjusted for
  \\p\\ parameters, \\1 - e^{-\max(LR - p, 0)/n}\\, with \\n\\ or, in
  `r2_m` and `r2_pm`, the effective sample size \\m\\ in its place. For
  binary models \\m = n(1 - \sum_k P_k^3)\\, where \\P_k\\ are the
  proportions of events and non-events, and for survival models \\m\\ is
  the number of events by \\\tau\\. \\p\\ is 1, the recalibration slope,
  or with `fitting_data = TRUE` the number of model parameters.

## Clinical utility

- `iwec`: the integrated weighted expected cost (Rizopoulos et al.
  2026), the expected cost of the decision curves averaged over all
  thresholds with the weight given by `threshold_weight`. It summarises
  in one number how costly the model's decisions are over the thresholds
  that matter. Lower is better, and 0 means no wrong decisions. With
  every threshold weighted alike, it is half the Brier score.

For Cox models, values can differ slightly from JMbayes2's `tvIWEC()`
with the same settings. With model-based weights, cpmeval reads each
censored row at its own censoring time, whereas JMbayes2 0.6-6 reads
every censored row at the first censored row's time. With inverse
probability of censoring weights, cpmeval weights each event by the
probability of remaining uncensored just before the event time, as
[`riskRegression::Score()`](https://rdrr.io/pkg/riskRegression/man/Score.html)
does for the Brier score, so an event tied with a censoring counts as
happening first. JMbayes2 reads that probability at the event time.

## Calibration curves

With `calibration_curve = TRUE`, the smoother is evaluated at
`grid_length` equally spaced predicted risks, as
[`rms::calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html) places
them: from the 5th smallest to the 5th largest predicted risk for binary
models, and between the quantiles \\q\\ and \\1 - q\\, \\q = 10 /
\max(n, 200)\\, for survival models. Pointwise confidence bands at level
`1 - alpha` come from the standard errors on the logit scale (`"rcs"`,
binary), the loess standard errors (`"loess"`, binary), and the log-log
confidence interval of the survival estimate (`"rcs"`, survival).
`"lowess"`, `"loess"` for survival models and `"hare"` have no bands,
and `"lowess"` and `"loess"` for survival models are `NA` outside the
range of the predicted risks.

## References

Austin PC, Harrell FE Jr, van Klaveren D (2020). Graphical calibration
curves and the integrated calibration index (ICI) for survival models.
*Statistics in Medicine*, 39, 2714-2742.
[doi:10.1002/sim.8570](https://doi.org/10.1002/sim.8570)

Blanche P, Dartigues JF, Jacqmin-Gadda H (2013). Estimating and
comparing time-dependent areas under receiver operating characteristic
curves for censored event times with competing risks. *Statistics in
Medicine*, 32, 5381-5397.
[doi:10.1002/sim.5958](https://doi.org/10.1002/sim.5958)

Choodari-Oskooei B, Royston P, Parmar MKB (2015). The extension of total
gain (TG) statistic in survival models: properties and applications.
*BMC Medical Research Methodology*, 15, 50.
[doi:10.1186/s12874-015-0042-x](https://doi.org/10.1186/s12874-015-0042-x)

Debray TPA, Damen JAAG, Snell KIE, et al. (2017). A guide to systematic
review and meta-analysis of prediction model performance. *BMJ*, 356,
i6460. [doi:10.1136/bmj.i6460](https://doi.org/10.1136/bmj.i6460)

Gerds TA, Schumacher M (2006). Consistent estimation of the expected
Brier score in general survival models with right-censored event times.
*Biometrical Journal*, 48, 1029-1040.
[doi:10.1002/bimj.200610301](https://doi.org/10.1002/bimj.200610301)

Harrell FE Jr (2015). *Regression Modeling Strategies*, 2nd ed.
Springer.
[doi:10.1007/978-3-319-19425-7](https://doi.org/10.1007/978-3-319-19425-7)

Harrell FE Jr. *Pseudo R² measures*. <https://hbiostat.org/bib/r2.html>

Harrell FE Jr, Lee KL, Mark DB (1996). Multivariable prognostic models:
issues in developing models, evaluating assumptions and adequacy, and
measuring and reducing errors. *Statistics in Medicine*, 15, 361-387.
[doi:10.1002/(SICI)1097-0258(19960229)15:4\<361::AID-SIM168\>3.0.CO;2-4](https://doi.org/10.1002/%28SICI%291097-0258%2819960229%2915%3A4%3C361%3A%3AAID-SIM168%3E3.0.CO%3B2-4)

Kattan MW, Gerds TA (2018). The index of prediction accuracy: an
intuitive measure useful for evaluating risk prediction models.
*Diagnostic and Prognostic Research*, 2, 7.
[doi:10.1186/s41512-018-0029-2](https://doi.org/10.1186/s41512-018-0029-2)

McLernon DJ, Giardiello D, Van Calster B, et al. (2023). Assessing
performance and clinical usefulness in prediction models with survival
outcomes: practical guidance for Cox proportional hazards models.
*Annals of Internal Medicine*, 176, 105-114.
[doi:10.7326/M22-0844](https://doi.org/10.7326/M22-0844)

Nagelkerke NJD (1991). A note on a general definition of the coefficient
of determination. *Biometrika*, 78, 691-692.
[doi:10.1093/biomet/78.3.691](https://doi.org/10.1093/biomet/78.3.691)

Rizopoulos D, Miranda-Afonso P, Papageorgiou G (2026). *JMbayes2:
Extended Joint Models for Longitudinal and Time-to-Event Data*. R
package version 0.6-6, with the vignette *Clinical Utility Metrics* by
A. Garcia-Fernández. <https://drizopoulos.github.io/JMbayes2/>

Uno H, Cai T, Pencina MJ, D'Agostino RB, Wei LJ (2011). On the
C-statistics for evaluating overall adequacy of risk prediction
procedures with censored survival data. *Statistics in Medicine*, 30,
1105-1117. [doi:10.1002/sim.4154](https://doi.org/10.1002/sim.4154)

Van Calster B, Collins GS, Vickers AJ, et al. (2025). Evaluation of
performance measures in predictive artificial intelligence models to
support medical decisions: overview and guidance. *The Lancet Digital
Health*, 7, 100916.
[doi:10.1016/j.landig.2025.100916](https://doi.org/10.1016/j.landig.2025.100916)

Van Calster B, Nieboer D, Vergouwe Y, et al. (2016). A calibration
hierarchy for risk models was defined: from utopia to empirical data.
*Journal of Clinical Epidemiology*, 74, 167-176.
[doi:10.1016/j.jclinepi.2015.12.005](https://doi.org/10.1016/j.jclinepi.2015.12.005)

van Klaveren D, Austin PC, Serruys PW, Van Calster B, Harrell FE Jr
(2026). Locally estimated scatterplot smoothing for censored survival
data. *Statistics in Medicine*.
[doi:10.1002/sim.70783](https://doi.org/10.1002/sim.70783)

## See also

[`rms::validate()`](https://rdrr.io/pkg/rms/man/validate.html),
[`rms::val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html),
[`rms::val.surv()`](https://rdrr.io/pkg/rms/man/val.surv.html),
[`riskRegression::Score()`](https://rdrr.io/pkg/riskRegression/man/Score.html),
[`survival::concordance()`](https://rdrr.io/pkg/survival/man/concordance.html)
and
[`Hmisc::R2Measures()`](https://rdrr.io/pkg/Hmisc/man/R2Measures.html),
which implement several of these metrics.
