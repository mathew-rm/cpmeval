# cpmeval: Evaluate Performance and Clinical Utility of Prediction Models

Evaluates clinical prediction models for time-to-event and binary
outcomes, fitted with coxph() from 'survival', glm(), or cph(), Glm()
and lrm() from 'rms'. Predictive performance is assessed by
discrimination, calibration and overall accuracy, and clinical utility
by net benefit (Vickers and Elkin (2006)
[doi:10.1177/0272989X06295361](https://doi.org/10.1177/0272989X06295361)
) and expected cost. Estimates can be corrected for optimism by
bootstrap or cross-validation (Steyerberg et al. (2001)
[doi:10.1016/S0895-4356(01)00341-9](https://doi.org/10.1016/S0895-4356%2801%2900341-9)
), and the stability of individual predictions examined (Riley and
Collins (2023)
[doi:10.1002/bimj.202200302](https://doi.org/10.1002/bimj.202200302) ).
A single model can be evaluated on its own, or several compared with a
reference model by paired differences and reclassification. Where
required, the analysis extends to subgroups and to models fitted to
multiply imputed data, with estimates pooled across the imputed
datasets. Resampling runs in parallel through the 'future' framework.
Results are returned as tables, 'ggplot2' figures and data frames.

## See also

Useful links:

- <https://mathew-rm.github.io/cpmeval/>

- <https://github.com/mathew-rm/cpmeval>

- Report bugs at <https://github.com/mathew-rm/cpmeval/issues>

## Author

**Maintainer**: Mathew Muyinda <mathewmuyinda1@gmail.com> \[copyright
holder\]

Authors:

- Mathew Muyinda <mathewmuyinda1@gmail.com> \[copyright holder\]

Other contributors:

- Frank E Harrell Jr (methods of rms and Hmisc re-implemented: bootstrap
  validation, calibration curves, analysis of variance, effect
  summaries, pooling over imputations, spike histograms, extended box
  plots and frequency displays) \[contributor\]

- Daniel D. Sjoberg (decision curve calculations of dcurves
  re-implemented) \[contributor\]

- Thomas Alexander Gerds (inverse probability of censoring weights of
  riskRegression re-implemented) \[contributor\]

- Dimitris Rizopoulos (code from JMbayes2 for the expected cost and its
  threshold weights) \[contributor, copyright holder\]

- Pedro Miranda-Afonso (code from JMbayes2 for the expected cost and its
  threshold weights) \[contributor, copyright holder\]

- Grigorios Papageorgiou (code from JMbayes2 for the expected cost and
  its threshold weights) \[contributor, copyright holder\]
