# Correcting performance for optimism

[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
estimates the optimism of each metric by refitting each model in
bootstrap resamples, or by cross-validation, and subtracts it from the
apparent performance. The differences between models, the calibration
curves and the decision curves are corrected too.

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

## Validation

The models validated with 20 bootstrap resamples, with the intervals of
Harrell (2025).

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  thresholds = seq(0, 0.15, by = 0.005), # decision curves
  reference = "Clinical",
  added_value = TRUE,
  by = "sex",
  B = 20, # bootstrap resamples
  seed = 2026, # leaves the session's random numbers unchanged
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
validation
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome      Surv(time, status)
#> Horizon      tau = 5
#> Rows         7,600 of 10,000 used; 2,400 dropped (24.0%)
#> Missing      sbp 1,090 (10.9%), tc_hdl 816 (8.2%), smoking 416 (4.2%), seifa
#>              296 (3.0%)
#> Calibration  LOESScd smoother, span 0.75
#> DCA          net benefit at seq(0, 0.15, by = 0.005)
#> Reference    Clinical
#> Validation   bootstrap, 20 resamples, seed 2026
#> Intervals    95% ABCLOC
#> Run time     27.5 seconds
#> 
#> Groups
#>  group_var   group     n events censored  risk
#>    Overall Overall 7,600    645      326  8.7%
#>        sex  Female 3,767    227      167  6.2%
#>        sex    Male 3,833    418      159 11.1%
#> 
#> Models (fitting data)
#>             model class     n events parameters  EPP
#>          Clinical coxph 7,600    877         20 43.9
#>      Clinical+PRS coxph 7,600    877         21 41.8
#>  Clinical+PRS×age coxph 7,600    877         22 39.9
#> EPP = events / parameters
#> 
#> ── Estimates: Overall ──────────────────────────────────────────────────────────
#>       metric            model original training   test optimism corrected
#>  Harrell's C         Clinical   0.7648   0.7705 0.7628   0.0077    0.7571
#>  Harrell's C     Clinical+PRS   0.8028   0.8061 0.8000   0.0061    0.7967
#>  Harrell's C Clinical+PRS×age   0.8102   0.8133 0.8084   0.0049    0.8053
#>       AUC(t)         Clinical   0.7787   0.7848 0.7767   0.0081    0.7706
#>       AUC(t)     Clinical+PRS   0.8180   0.8216 0.8151   0.0065    0.8115
#>       AUC(t) Clinical+PRS×age   0.8259   0.8293 0.8240   0.0053    0.8206
#>    O/E ratio         Clinical   0.9781   0.9795 0.9789   0.0006    0.9775
#>    O/E ratio     Clinical+PRS   0.9934   0.9941 0.9951  -0.0010    0.9944
#>    O/E ratio Clinical+PRS×age   0.9799   0.9814 0.9818  -0.0004    0.9803
#>        Slope         Clinical   0.9960   0.9953 0.9716   0.0236    0.9724
#>        Slope     Clinical+PRS   0.9825   0.9810 0.9554   0.0256    0.9569
#>        Slope Clinical+PRS×age   0.9919   0.9886 0.9639   0.0247    0.9672
#>          ICI         Clinical   0.0039       NA     NA       NA    0.0056
#>          ICI     Clinical+PRS   0.0069       NA     NA       NA    0.0065
#>          ICI Clinical+PRS×age   0.0038       NA     NA       NA    0.0046
#>        Brier         Clinical   0.0671   0.0669 0.0673  -0.0004    0.0675
#>        Brier     Clinical+PRS   0.0660   0.0658 0.0662  -0.0005    0.0664
#>        Brier Clinical+PRS×age   0.0648   0.0646 0.0651  -0.0005    0.0654
#>          IPA         Clinical   0.1526   0.1583 0.1497   0.0087    0.1439
#>          IPA     Clinical+PRS   0.1671   0.1732 0.1636   0.0097    0.1574
#>          IPA Clinical+PRS×age   0.1815   0.1879 0.1776   0.0102    0.1713
#>      R²(Nag)         Clinical   0.1188   0.1232 0.1167   0.0066    0.1122
#>      R²(Nag)     Clinical+PRS   0.1399   0.1443 0.1376   0.0067    0.1331
#>      R²(Nag) Clinical+PRS×age   0.1521   0.1562 0.1497   0.0065    0.1456
#>      R²(p,m)         Clinical   0.6711   0.6828 0.6737   0.0091    0.6620
#>      R²(p,m)     Clinical+PRS   0.7343   0.7441 0.7362   0.0079    0.7263
#>      R²(p,m) Clinical+PRS×age   0.7654   0.7730 0.7672   0.0057    0.7596
#>    lower  upper  n
#>   0.7366 0.7821 20
#>   0.7804 0.8177 20
#>   0.7876 0.8283 20
#>   0.7486 0.7970 20
#>   0.7943 0.8340 20
#>   0.8019 0.8451 20
#>   0.8741 1.0583 20
#>   0.9042 1.0966 20
#>   0.8888 1.0711 20
#>   0.8683 1.0604 20
#>   0.8676 1.0276 20
#>   0.8763 1.0633 20
#>   0.0012 0.0130 20
#>   0.0022 0.0126 20
#>  -0.0007 0.0097 20
#>   0.0632 0.0724 20
#>   0.0619 0.0710 20
#>   0.0607 0.0695 20
#>   0.1113 0.1774 20
#>   0.1274 0.1854 20
#>   0.1374 0.2053 20
#>   0.0908 0.1360 20
#>   0.1144 0.1540 20
#>   0.1248 0.1706 20
#>   0.5989 0.7282 20
#>   0.6800 0.7695 20
#>   0.7158 0.8116 20
#> 
#> ── Estimates: sex = Female ─────────────────────────────────────────────────────
#>       metric            model original training   test optimism corrected
#>  Harrell's C         Clinical   0.7597   0.7656 0.7579   0.0078    0.7519
#>  Harrell's C     Clinical+PRS   0.7983   0.8016 0.7951   0.0064    0.7919
#>  Harrell's C Clinical+PRS×age   0.8081   0.8119 0.8065   0.0054    0.8027
#>       AUC(t)         Clinical   0.7695   0.7760 0.7676   0.0083    0.7612
#>       AUC(t)     Clinical+PRS   0.8091   0.8128 0.8057   0.0070    0.8020
#>       AUC(t) Clinical+PRS×age   0.8192   0.8235 0.8175   0.0061    0.8131
#>    O/E ratio         Clinical   0.9824   0.9882 0.9699   0.0182    0.9642
#>    O/E ratio     Clinical+PRS   0.9975   1.0048 0.9854   0.0194    0.9781
#>    O/E ratio Clinical+PRS×age   0.9872   0.9941 0.9739   0.0203    0.9669
#>        Slope         Clinical   1.0649   1.0599 1.0330   0.0269    1.0380
#>        Slope     Clinical+PRS   1.0450   1.0344 1.0070   0.0274    1.0175
#>        Slope Clinical+PRS×age   1.0516   1.0409 1.0136   0.0273    1.0243
#>          ICI         Clinical   0.0055       NA     NA       NA    0.0060
#>          ICI     Clinical+PRS   0.0054       NA     NA       NA    0.0051
#>          ICI Clinical+PRS×age   0.0035       NA     NA       NA    0.0041
#>        Brier         Clinical   0.0501   0.0507 0.0502   0.0005    0.0496
#>        Brier     Clinical+PRS   0.0505   0.0513 0.0507   0.0006    0.0500
#>        Brier Clinical+PRS×age   0.0494   0.0501 0.0496   0.0006    0.0488
#>          IPA         Clinical   0.1339   0.1414 0.1319   0.0095    0.1244
#>          IPA     Clinical+PRS   0.1264   0.1328 0.1235   0.0093    0.1171
#>          IPA Clinical+PRS×age   0.1464   0.1518 0.1433   0.0085    0.1379
#>      R²(Nag)         Clinical   0.1121   0.1174 0.1097   0.0077    0.1044
#>      R²(Nag)     Clinical+PRS   0.1240   0.1284 0.1212   0.0073    0.1167
#>      R²(Nag) Clinical+PRS×age   0.1393   0.1435 0.1365   0.0069    0.1323
#>      R²(p,m)         Clinical   0.7002   0.7099 0.6921   0.0178    0.6824
#>      R²(p,m)     Clinical+PRS   0.7377   0.7441 0.7291   0.0149    0.7228
#>      R²(p,m) Clinical+PRS×age   0.7795   0.7835 0.7724   0.0111    0.7684
#>    lower  upper  n
#>   0.7262 0.7923 20
#>   0.7686 0.8259 20
#>   0.7786 0.8378 20
#>   0.7353 0.8025 20
#>   0.7783 0.8364 20
#>   0.7858 0.8437 20
#>   0.8314 1.1066 20
#>   0.8486 1.1452 20
#>   0.8458 1.1219 20
#>   0.8868 1.1883 20
#>   0.9006 1.1725 20
#>   0.8785 1.1800 20
#>   0.0007 0.0117 20
#>   0.0016 0.0142 20
#>  -0.0004 0.0104 20
#>   0.0432 0.0548 20
#>   0.0438 0.0555 20
#>   0.0422 0.0542 20
#>   0.0786 0.1652 20
#>   0.0723 0.1587 20
#>   0.0944 0.1816 20
#>   0.0697 0.1359 20
#>   0.0862 0.1455 20
#>   0.0989 0.1625 20
#>   0.5944 0.7952 20
#>   0.6569 0.8238 20
#>   0.6992 0.8483 20
#> 
#> ── Estimates: sex = Male ───────────────────────────────────────────────────────
#>       metric            model original training   test optimism corrected
#>  Harrell's C         Clinical   0.7456   0.7533 0.7438   0.0095    0.7361
#>  Harrell's C     Clinical+PRS   0.7924   0.7973 0.7897   0.0075    0.7849
#>  Harrell's C Clinical+PRS×age   0.7978   0.8022 0.7961   0.0061    0.7917
#>       AUC(t)         Clinical   0.7629   0.7709 0.7610   0.0099    0.7529
#>       AUC(t)     Clinical+PRS   0.8119   0.8168 0.8091   0.0078    0.8041
#>       AUC(t) Clinical+PRS×age   0.8178   0.8223 0.8160   0.0062    0.8115
#>    O/E ratio         Clinical   0.9754   0.9743 0.9843  -0.0099    0.9854
#>    O/E ratio     Clinical+PRS   0.9908   0.9879 1.0013  -0.0133    1.0041
#>    O/E ratio Clinical+PRS×age   0.9756   0.9740 0.9867  -0.0127    0.9883
#>        Slope         Clinical   0.9634   0.9646 0.9365   0.0281    0.9353
#>        Slope     Clinical+PRS   0.9577   0.9604 0.9291   0.0312    0.9264
#>        Slope Clinical+PRS×age   0.9663   0.9673 0.9357   0.0315    0.9347
#>          ICI         Clinical   0.0071       NA     NA       NA    0.0091
#>          ICI     Clinical+PRS   0.0098       NA     NA       NA    0.0100
#>          ICI Clinical+PRS×age   0.0057       NA     NA       NA    0.0067
#>        Brier         Clinical   0.0838   0.0828 0.0841  -0.0013    0.0851
#>        Brier     Clinical+PRS   0.0811   0.0800 0.0815  -0.0015    0.0826
#>        Brier Clinical+PRS×age   0.0800   0.0788 0.0804  -0.0016    0.0816
#>          IPA         Clinical   0.1529   0.1584 0.1494   0.0090    0.1439
#>          IPA     Clinical+PRS   0.1802   0.1874 0.1763   0.0111    0.1691
#>          IPA Clinical+PRS×age   0.1915   0.1996 0.1872   0.0124    0.1791
#>      R²(Nag)         Clinical   0.1206   0.1260 0.1185   0.0075    0.1131
#>      R²(Nag)     Clinical+PRS   0.1507   0.1566 0.1485   0.0082    0.1425
#>      R²(Nag) Clinical+PRS×age   0.1621   0.1676 0.1597   0.0079    0.1541
#>      R²(p,m)         Clinical   0.6199   0.6354 0.6129   0.0226    0.5973
#>      R²(p,m)     Clinical+PRS   0.7065   0.7208 0.7007   0.0201    0.6863
#>      R²(p,m) Clinical+PRS×age   0.7344   0.7463 0.7287   0.0175    0.7168
#>    lower  upper  n
#>   0.7114 0.7814 20
#>   0.7648 0.8187 20
#>   0.7710 0.8271 20
#>   0.7247 0.7975 20
#>   0.7818 0.8405 20
#>   0.7887 0.8496 20
#>   0.8715 1.0803 20
#>   0.8930 1.1192 20
#>   0.8821 1.1013 20
#>   0.8344 1.0912 20
#>   0.8334 1.0162 20
#>   0.8327 1.0570 20
#>  -0.0017 0.0174 20
#>   0.0026 0.0168 20
#>  -0.0007 0.0132 20
#>   0.0779 0.0925 20
#>   0.0747 0.0892 20
#>   0.0729 0.0874 20
#>   0.0990 0.1862 20
#>   0.1203 0.2047 20
#>   0.1320 0.2274 20
#>   0.0847 0.1486 20
#>   0.1142 0.1723 20
#>   0.1238 0.1893 20
#>   0.5135 0.7024 20
#>   0.6265 0.7581 20
#>   0.6582 0.7972 20
#> 
#> Also in this result: comparisons, added value, and decision curves.
#> Show them with tabulate_performance(x, what = ...).
```

## Corrected performance

`type` shows the original values beside the corrected ones.

``` r

tabulate_performance(
  x = validation,
  type = c("original", "corrected"),
  group = "Overall",
  shape = term ~ model + type, # original and corrected side by side
  labels = labels
)
```

|  | Clinical |  | Clinical+PRS |  | Clinical+PRS×age |  |
|----|----|----|----|----|----|----|
|  | original | corrected | original | corrected | original | corrected |
| Harrell's C | 0.7648 \[0.7503, 0.7893\] | 0.7571 \[0.7366, 0.7821\] | 0.8028 \[0.7896, 0.8193\] | 0.7967 \[0.7804, 0.8177\] | 0.8102 \[0.7941, 0.8270\] | 0.8053 \[0.7876, 0.8283\] |
| AUC(t) | 0.7787 \[0.7634, 0.8045\] | 0.7706 \[0.7486, 0.7970\] | 0.8180 \[0.8034, 0.8350\] | 0.8115 \[0.7943, 0.8340\] | 0.8259 \[0.8084, 0.8441\] | 0.8206 \[0.8019, 0.8451\] |
| O/E ratio | 0.9781 \[0.9710, 0.9864\] | 0.9775 \[0.8741, 1.0583\] | 0.9934 \[0.9818, 1.0011\] | 0.9944 \[0.9042, 1.0966\] | 0.9799 \[0.9719, 0.9871\] | 0.9803 \[0.8888, 1.0711\] |
| Slope | 0.9960 \[0.9654, 1.0157\] | 0.9724 \[0.8683, 1.0604\] | 0.9825 \[0.9601, 1.0046\] | 0.9569 \[0.8676, 1.0276\] | 0.9919 \[0.9598, 1.0172\] | 0.9672 \[0.8763, 1.0633\] |
| ICI | 0.0039 \[0.0027, 0.0076\] | 0.0056 \[0.0012, 0.0130\] | 0.0069 \[0.0046, 0.0104\] | 0.0065 \[0.0022, 0.0126\] | 0.0038 \[0.0032, 0.0073\] | 0.0046 \[-0.0007, 0.0097\] |
| Brier | 0.0671 \[0.0633, 0.0709\] | 0.0675 \[0.0632, 0.0724\] | 0.0660 \[0.0624, 0.0697\] | 0.0664 \[0.0619, 0.0710\] | 0.0648 \[0.0610, 0.0684\] | 0.0654 \[0.0607, 0.0695\] |
| IPA | 0.1526 \[0.1320, 0.1865\] | 0.1439 \[0.1113, 0.1774\] | 0.1671 \[0.1500, 0.1996\] | 0.1574 \[0.1274, 0.1854\] | 0.1815 \[0.1605, 0.2157\] | 0.1713 \[0.1374, 0.2053\] |
| R²(Nag) | 0.1188 \[0.1054, 0.1411\] | 0.1122 \[0.0908, 0.1360\] | 0.1399 \[0.1298, 0.1595\] | 0.1331 \[0.1144, 0.1540\] | 0.1521 \[0.1385, 0.1724\] | 0.1456 \[0.1248, 0.1706\] |
| R²(p,m) | 0.6711 \[0.6332, 0.7383\] | 0.6620 \[0.5989, 0.7282\] | 0.7343 \[0.7111, 0.7832\] | 0.7263 \[0.6800, 0.7695\] | 0.7654 \[0.7357, 0.8101\] | 0.7596 \[0.7158, 0.8116\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals; original values with percentile intervals. |  |  |  |  |  |  |

The corrected differences from the clinical model.

``` r

tabulate_performance(
  x = validation,
  what = "comparisons",
  labels = labels
)
```

| Variable |  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | Whole cohort | Harrell's C | 0.0396 \[0.0300, 0.0472\] | 0.0482 \[0.0383, 0.0584\] |
|  |  | AUC(t) | 0.0409 \[0.0309, 0.0489\] | 0.0500 \[0.0396, 0.0609\] |
|  |  | O/E ratio | 0.0169 \[-0.0007, 0.0358\] | 0.0028 \[-0.0200, 0.0206\] |
|  |  | Slope | -0.0155 \[-0.0788, 0.0362\] | -0.0052 \[-0.0414, 0.0379\] |
|  |  | ICI | 0.0009 \[-0.0050, 0.0106\] | -0.0010 \[-0.0054, 0.0034\] |
|  |  | Brier | -0.0011 \[-0.0019, -0.0002\] | -0.0022 \[-0.0030, -0.0013\] |
|  |  | IPA | 0.0135 \[0.0029, 0.0250\] | 0.0273 \[0.0178, 0.0383\] |
|  |  | R²(Nag) | 0.0209 \[0.0139, 0.0295\] | 0.0334 \[0.0255, 0.0418\] |
|  |  | R²(p,m) | 0.0644 \[0.0383, 0.0952\] | 0.0977 \[0.0710, 0.1266\] |
| Sex | Female | Harrell's C | 0.0400 \[0.0220, 0.0526\] | 0.0507 \[0.0301, 0.0709\] |
|  |  | AUC(t) | 0.0409 \[0.0222, 0.0541\] | 0.0519 \[0.0292, 0.0716\] |
|  |  | O/E ratio | 0.0139 \[-0.0035, 0.0393\] | 0.0027 \[-0.0179, 0.0214\] |
|  |  | Slope | -0.0204 \[-0.1267, 0.0760\] | -0.0136 \[-0.0625, 0.0535\] |
|  |  | ICI | -0.0009 \[-0.0077, 0.0048\] | -0.0019 \[-0.0066, 0.0031\] |
|  |  | Brier | 0.0004 \[-0.0006, 0.0012\] | -0.0008 \[-0.0015, 0.0000\] |
|  |  | IPA | -0.0074 \[-0.0215, 0.0100\] | 0.0135 \[-0.0003, 0.0259\] |
|  |  | R²(Nag) | 0.0123 \[-0.0009, 0.0263\] | 0.0280 \[0.0136, 0.0418\] |
|  |  | R²(p,m) | 0.0404 \[-0.0078, 0.0802\] | 0.0861 \[0.0355, 0.1289\] |
|  | Male | Harrell's C | 0.0488 \[0.0359, 0.0624\] | 0.0557 \[0.0402, 0.0717\] |
|  |  | AUC(t) | 0.0512 \[0.0373, 0.0655\] | 0.0586 \[0.0420, 0.0757\] |
|  |  | O/E ratio | 0.0187 \[-0.0046, 0.0422\] | 0.0030 \[-0.0224, 0.0269\] |
|  |  | Slope | -0.0089 \[-0.0777, 0.0523\] | -0.0006 \[-0.0536, 0.0460\] |
|  |  | ICI | 0.0009 \[-0.0082, 0.0147\] | -0.0023 \[-0.0082, 0.0027\] |
|  |  | Brier | -0.0025 \[-0.0038, -0.0013\] | -0.0035 \[-0.0048, -0.0014\] |
|  |  | IPA | 0.0253 \[0.0140, 0.0397\] | 0.0353 \[0.0145, 0.0465\] |
|  |  | R²(Nag) | 0.0294 \[0.0209, 0.0421\] | 0.0410 \[0.0272, 0.0520\] |
|  |  | R²(p,m) | 0.0890 \[0.0501, 0.1280\] | 0.1195 \[0.0835, 0.1654\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |
| Differences from the reference Clinical model. |  |  |  |  |

The corrected fractions of new information.

``` r

tabulate_performance(
  x = validation,
  what = "added_value",
  labels = labels,
  fmt = 1 # round to 1 dp
)
```

| Variable |  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | Whole cohort | Fraction of new information (LR) | 0.2 \[0.1, 0.2\] | 0.2 \[0.2, 0.3\] |
|  |  | Fraction of new information (variance) | 0.1 \[0.1, 0.2\] | 0.2 \[0.1, 0.2\] |
| Sex | Female | Fraction of new information (LR) | 0.1 \[0.0, 0.2\] | 0.2 \[0.1, 0.3\] |
|  |  | Fraction of new information (variance) | 0.1 \[0.0, 0.1\] | 0.1 \[0.1, 0.2\] |
|  | Male | Fraction of new information (LR) | 0.2 \[0.1, 0.3\] | 0.3 \[0.2, 0.4\] |
|  |  | Fraction of new information (variance) | 0.1 \[0.1, 0.2\] | 0.2 \[0.2, 0.2\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |
| Differences from the reference Clinical model. |  |  |  |  |

The corrected estimates and differences, with the fractions of new
information.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "harrell_c", "slope", "ici", "ipa"),
  group = "Overall",
  added_value = TRUE,
  labels = labels
)
```

![](optimism-correction_files/figure-html/unnamed-chunk-7-1.png)

The optimism of the AUC and IPA in each group.

``` r

plot_estimates(
  x = validation,
  type = "optimism", # the optimism, not the corrected values
  metrics = c("auc", "ipa"),
  group_layout = "rows",
  labels = labels
)
```

![](optimism-correction_files/figure-html/unnamed-chunk-8-1.png)

The corrected calibration curve is the original curve minus the optimism
at each point.

``` r

plot_calibration(
  x = validation,
  type = "corrected", # the default
  group = "Overall",
  labels = labels,
  theme = theme_cpmeval(grid = "XY")
)
```

![](optimism-correction_files/figure-html/unnamed-chunk-9-1.png)

The corrected decision curves.

``` r

plot_dca(
  x = validation,
  group = "Overall",
  per = 1000,
  labels = labels,
  theme = theme_cpmeval(grid = "XY")
)
```

![](optimism-correction_files/figure-html/unnamed-chunk-10-1.png)

The corrected calibration metrics with their confidence limits, written
on the curves.

``` r

plot_calibration(
  x = validation,
  group = "Overall",
  labels = labels,
  theme = theme_cpmeval(grid = "XY")
) |>
  add_distribution(outcome_labels = c(Event = "CVD", "Non-event" = "No CVD")) |>
  add_metrics(
    metrics = c("oe", "slope", "ici"),
    ci = TRUE, # with the confidence limits
    digits = 3
  )
```

![](optimism-correction_files/figure-html/unnamed-chunk-11-1.png)

## Resampling methods and confidence intervals

The .632 bootstrap needs every person left out of at least one resample.

``` r

point_632 <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "slope", "ipa"),
  method = ".632",
  B = 50,
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Its corrected performance.

``` r

tabulate_performance(x = point_632, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC(t) | 0.7720 \[0.7241, 0.8318\] | 0.8128 \[0.7727, 0.8579\] | 0.8219 \[0.7841, 0.8677\] |
|  | Slope | 0.9627 \[0.7817, 1.1418\] | 0.9538 \[0.7682, 1.1083\] | 0.9603 \[0.8042, 1.1321\] |
|  | IPA | 0.1439 \[0.0761, 0.2030\] | 0.1586 \[0.0943, 0.2279\] | 0.1720 \[0.1039, 0.2305\] |
| Values corrected for optimism by .632 bootstrap (50 resamples), with 95% ABCLOC intervals. |  |  |  |  |

Ten-fold cross-validation.

``` r

cross_validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "slope", "ipa"),
  method = "crossvalidation",
  B = 10, # folds
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Its corrected performance.

``` r

tabulate_performance(x = cross_validation, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC(t) | 0.7732 \[0.6472, 0.8559\] | 0.8118 \[0.7218, 0.8906\] | 0.8198 \[0.7367, 0.8963\] |
|  | Slope | 0.9771 \[0.5722, 1.3618\] | 0.9702 \[0.5901, 1.3468\] | 0.9738 \[0.5850, 1.3228\] |
|  | IPA | 0.1395 \[-0.0195, 0.2904\] | 0.1519 \[-0.0306, 0.3182\] | 0.1657 \[-0.0079, 0.3679\] |
| Values corrected for optimism by cross-validation (10 resamples), with 95% ABCLOC intervals. |  |  |  |  |

`ci_method = "shifted"` moves the interval of the original values by the
optimism (Noma et al. 2021).

``` r

shifted <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "ipa"),
  B = 20,
  ci_method = "shifted",
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Its intervals.

``` r

tabulate_performance(x = shifted, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC(t) | 0.7706 \[0.7553, 0.7964\] | 0.8115 \[0.7969, 0.8285\] | 0.8206 \[0.8031, 0.8388\] |
|  | IPA | 0.1439 \[0.1233, 0.1778\] | 0.1574 \[0.1404, 0.1900\] | 0.1713 \[0.1502, 0.2055\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% location-shifted intervals. |  |  |  |  |

`ci_method = "two_stage"` validates each of `n_outer` bootstrap samples
with `n_inner` resamples (Noma et al. 2021).

``` r

two_stage <- validate_performance(
  model = models[["Clinical+PRS"]],
  data = cvd,
  tau = 5,
  metrics = c("auc", "ipa"),
  B = 5,
  ci_method = "two_stage",
  n_outer = 5,
  n_inner = 5,
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Its intervals.

``` r

tabulate_performance(x = two_stage, labels = labels)
```

|  |  | Model |
|----|----|----|
| Whole cohort | AUC(t) | 0.8070 \[0.8052, 0.8218\] |
|  | IPA | 0.1516 \[0.1414, 0.1727\] |
| Values corrected for optimism by bootstrap (5 resamples), with 95% two-stage intervals. |  |  |

## References

Harrell FE (2025). Bootstrap confidence limits for bootstrap
overfitting-corrected model performance.
<https://www.fharrell.com/post/bootcal/>

Noma H, Shinozaki T, Iba K, Teramukai S, Furukawa TA (2021). Confidence
intervals of prediction accuracy measures for multivariable prediction
models based on the bootstrap-based optimism correction methods.
*Statistics in Medicine*, 40, 5691–5701.
<https://doi.org/10.1002/sim.9148>
