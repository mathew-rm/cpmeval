# Tabulate the results of eval_performance() and validate_performance()

Builds a publication table from one section of a result with the
modelsummary package: the performance metrics, the differences from the
reference model, the fractions of new information, or the decision
curves. Models are columns and metrics rows by default; `shape`
rearranges them, and every formatting and output option of
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html)
applies.

## Usage

``` r
tabulate_performance(
  x,
  what = "performance",
  model = NULL,
  metrics = NULL,
  type = "corrected",
  group = NULL,
  thresholds = NULL,
  references = c("Treat All", "Treat None", "Perfect"),
  imputation = NULL,
  per = 1,
  percent = FALSE,
  shape = NULL,
  estimate = NULL,
  statistic = NULL,
  fmt = 4L,
  notes = NULL,
  labels = NULL,
  column_labels = NULL,
  output = "tinytable",
  ...
)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- what:

  The section to tabulate: `"performance"` (the default) for the
  metrics, `"comparisons"` for the differences from the reference model,
  `"added_value"` for the fractions of new information, or `"dca"` for
  the decision curves. `c("comparisons", "added_value")` gives both in
  one table; the other sections are tabulated one at a time.

- model:

  `NULL` for all models, or the names of the models to show, in that
  order. For `"comparisons"` and `"added_value"` the reference model is
  shown only when named here; its differences are blank.

- metrics:

  `NULL` for all, or the metric ids to show, in that order (see
  [performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)).
  For `"dca"`, the measures to show among `"net_benefit"`,
  `"net_benefit_untreated"`, `"expected_cost"`,
  `"weighted_expected_cost"`, `"standardised_net_benefit"`,
  `"test_tradeoff"`, `"test_tradeoff_tn"`, `"net_benefit_difference"`,
  `"standardised_net_benefit_difference"`,
  `"incremental_test_tradeoff"`, `"incremental_test_tradeoff_tn"`,
  `"expected_cost_difference"` and
  `"weighted_expected_cost_difference"`.

- type:

  For a validation, the values to show: `"corrected"`, `"original"`, or
  both, in that order.

- group:

  `NULL` for every group, or the names of the group variables to show,
  in that order; `"Overall"` is the whole data.

- thresholds:

  For `"dca"`, `NULL` for every threshold evaluated, or the thresholds
  to show, as proportions (`0.1`); the table shows them as percentages
  (`10%`).

- references:

  For `"dca"`, the reference strategies to show, as columns after the
  models, in this order: any of `"Treat All"`, `"Treat None"` and
  `"Perfect"` (all three by default), or
  [`character()`](https://rdrr.io/r/base/character.html) for none.

- imputation:

  With multiple imputation, `NULL` for the results pooled over the
  imputed datasets (the default), or the number of one imputed dataset
  for its own results.

- per:

  For `"dca"`, the number of people the net benefits and expected costs
  are expressed for: `1` (the default) gives them per person, `1000` per
  1,000 people. Tradeoffs are not scaled.

- percent:

  Which metrics to show multiplied by 100. `FALSE` (the default)
  multiplies none, so every metric is on its own scale. `TRUE`
  multiplies the shares shown (`"ipa"`, the R² metrics, `"tg_std"`,
  `"fni_lr"`, `"fni_var"`), labelled "(%)", and the Brier score,
  labelled "(×100)". Metric ids multiply those only, chosen from the
  same metrics, `"harrell_c"`, `"uno_c"` and `"auc"`, labelled "(%)",
  and `"ici"`, `"e50"`, `"e90"`, `"emax"`, `"gp"` and `"tg"`, labelled
  "(×100)". Their intervals, differences and own values are multiplied
  too. Metric ids are not for `"dca"`, which `TRUE` leaves unchanged.
  [`modelsummary::fmt_term()`](https://modelsummary.com/man/fmt_term.html)
  then names them by their new label, such as `fmt_term("IPA (%)" = 2)`.

- shape:

  The layout, a formula with the row dimensions on the left and the
  column dimensions on the right, passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).
  The dimensions are `term` (the metric or measure), `model`,
  `statistic`, `group_var`, `group`, `type`, `threshold` and `category`.
  `NULL` puts the models in columns and, in rows, the group variable
  (when more than one is shown), the group (when any subgroup is shown),
  the type (when both are shown), the threshold (when more than one is
  shown), the category (when `what` has two sections) and then the term;
  `statistic` joins the columns when given. A dimension can be left out
  when the others still tell every row apart, such as `group_var` when
  the groups have distinct names, or `model` when one is shown, whose
  name then heads no columns.

- estimate:

  What each cell shows, a glue string over the columns of the table
  behind the section (see Details), passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).
  `NULL` gives `"{estimate}"` for an evaluation,
  `"{estimate} [{conf.low}, {conf.high}]"` for a validation and
  `"{display}"` for `"dca"`. For a metric without an interval, the
  brackets around its limits are dropped, whatever separates the limits,
  such as `" to "` in `"{estimate} ({conf.low} to {conf.high})"`.

- statistic:

  Further cells per estimate, glue strings as for `estimate`, passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html);
  a named vector labels them. `NULL` (the default) shows none.

- fmt:

  The number format, passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html):
  the number of decimal places (`4` by default), a format string such as
  `"%.2f"`, or a function of modelsummary:

  - [`modelsummary::fmt_decimal()`](https://modelsummary.com/man/fmt_decimal.html),
    [`modelsummary::fmt_significant()`](https://modelsummary.com/man/fmt_significant.html)
    or
    [`modelsummary::fmt_sprintf()`](https://modelsummary.com/man/fmt_sprintf.html)
    for every value;

  - [`modelsummary::fmt_statistic()`](https://modelsummary.com/man/fmt_statistic.html)
    by column (Details), such as
    `fmt_statistic(model_estimate = 3, model_conf.low = 3, model_conf.high = 3, estimate = 4, conf.low = 4, conf.high = 4)`
    for the models' own values with 3 decimals and their differences
    with 4; the columns not named take `default` (3);

  - [`modelsummary::fmt_term()`](https://modelsummary.com/man/fmt_term.html)
    by metric, named by its label in the table, such as
    `fmt_term(AUC = 2, Brier = 5)`; the metrics not named take `default`
    (3).

  With `"dca"`, cpmeval formats the values: a number gives the decimal
  places, with the tradeoffs, which count people, as whole numbers; a
  format string,
  [`modelsummary::fmt_decimal()`](https://modelsummary.com/man/fmt_decimal.html),
  [`modelsummary::fmt_significant()`](https://modelsummary.com/man/fmt_significant.html)
  or
  [`modelsummary::fmt_sprintf()`](https://modelsummary.com/man/fmt_sprintf.html)
  formats every value.
  [`modelsummary::fmt_statistic()`](https://modelsummary.com/man/fmt_statistic.html)
  and
  [`modelsummary::fmt_term()`](https://modelsummary.com/man/fmt_term.html)
  are refused, as they need modelsummary's table.

- notes:

  The notes under the table: `NULL` for the notes written by this
  function, one per line (the resamples and intervals of a validation,
  the reference of the differences, the unit and markers of the net
  benefits), a character vector for your own, one line per element, or
  `FALSE` for none.

- labels:

  `NULL`, or a named character vector of labels for the metrics and
  decision curve measures (named by id or name), group variables and
  groups, such as
  `c(auc = "C-statistic", Overall = "Full cohort", sex = "Sex")`.

- column_labels:

  `NULL`, or headers replacing the defaults of the dimensions in rows,
  named by `"group_var"` ("Variable"), `"type"` ("Type"), `"threshold"`
  ("Threshold") or `"category"` ("Section"), each a single word, such as
  `"Subgroup"`, as modelsummary reads them as names.

- output:

  The output, passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html):
  `"tinytable"` (the default), `"flextable"`, `"gt"`, `"kableExtra"`,
  `"markdown"`, `"dataframe"`, or a file name such as `"table.docx"`.

- ...:

  Further arguments to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html),
  such as `title`, `align` and `escape`, or to the table it builds, such
  as `width` for a tinytable. Other names are refused.

## Value

The table in the format `output` asks for, as returned by
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).

## Details

The table behind each section is a long table with one row per metric,
model and, where present, group, type and threshold, and these columns
that `estimate`, `statistic` and `shape` can use:

- `"performance"`: `estimate`, `conf.low` and `conf.high` (the limits of
  the corrected value in a validation; blank for an evaluation).

- `"comparisons"` and `"added_value"`: `estimate`, `conf.low` and
  `conf.high` are the model's difference from the reference with the
  limits of the paired difference, and `model_estimate`,
  `model_conf.low`, `model_conf.high`, `reference_estimate`,
  `reference_conf.low` and `reference_conf.high` are the two models' own
  values of the metric. The fractions of new information have no values
  of their own.

- `"dca"`: `estimate` is the value and `display` the formatted cell. No
  cell is blank: a test tradeoff shows `"∞"` when the model's net
  benefit equals the net benefit of the better of Treat All and Treat
  None, and `"Worse"` when the model's net benefit is lower; an
  incremental test tradeoff shows the same against the reference model's
  net benefit; the reference model shows `"Ref."` in the rows of the
  differences and incremental test tradeoffs; `"—"` marks a measure not
  computed for Treat All, Treat None and Perfect, which use no model
  (their tradeoffs and differences); `"N/A"` marks a value that is
  undefined (at threshold 0%, the net benefit for the untreated with
  false negatives and the tradeoffs per true negative) or cannot be
  estimated (see
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)).
  The notes define the test tradeoffs and the marks that occur, one
  measure per line.

A validation shows the corrected values by default. With `"dca"`, the
reference strategies, which involve no model and so no optimism, show
their values under every type shown.

## See also

[`print.cpmeval_performance()`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_performance.md)
and
[`print.cpmeval_validation()`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_validation.md)
for a quick look at the same sections;
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html)
for the layout and output options.

## Author

Mathew Muyinda

## Examples

``` r
base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
            family = binomial, data = cvd, x = TRUE)
models <- list(Base = base, Full = update(base, . ~ . + prs))

# Performance on the fitting data, overall and by sex
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = c("auc", "slope", "brier"),
  thresholds = c(0.05, 0.1),
  reference = "Base",
  added_value = TRUE,
  by = "sex",
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
tabulate_performance(x = performance, group = "Overall")
#> 
#> +-------+--------+--------+
#> |       | Base   | Full   |
#> +=======+========+========+
#> | AUC   | 0.7512 | 0.7894 |
#> +-------+--------+--------+
#> | Slope | 1.0000 | 1.0000 |
#> +-------+--------+--------+
#> | Brier | 0.0695 | 0.0683 |
#> +-------+--------+--------+ 
tabulate_performance(x = performance, labels = c(sex = "Sex"), fmt = 2)
#> 
#> +----------+---------+-------+------+------+
#> | Variable |         |       | Base | Full |
#> +==========+=========+=======+======+======+
#> | Overall  | Overall | AUC   | 0.75 | 0.79 |
#> +----------+---------+-------+------+------+
#> |          |         | Slope | 1.00 | 1.00 |
#> +----------+---------+-------+------+------+
#> |          |         | Brier | 0.07 | 0.07 |
#> +----------+---------+-------+------+------+
#> | Sex      | Female  | AUC   | 0.74 | 0.78 |
#> +----------+---------+-------+------+------+
#> |          |         | Slope | 1.04 | 0.99 |
#> +----------+---------+-------+------+------+
#> |          |         | Brier | 0.05 | 0.05 |
#> +----------+---------+-------+------+------+
#> |          | Male    | AUC   | 0.74 | 0.78 |
#> +----------+---------+-------+------+------+
#> |          |         | Slope | 0.98 | 1.01 |
#> +----------+---------+-------+------+------+
#> |          |         | Brier | 0.09 | 0.08 |
#> +----------+---------+-------+------+------+ 
# The Brier score with 5 decimals, the other metrics with 3
tabulate_performance(
  x = performance,
  group = "Overall",
  fmt = modelsummary::fmt_term(Brier = 5)
)
#> 
#> +-------+---------+---------+
#> |       | Base    | Full    |
#> +=======+=========+=========+
#> | AUC   | 0.751   | 0.789   |
#> +-------+---------+---------+
#> | Slope | 1.000   | 1.000   |
#> +-------+---------+---------+
#> | Brier | 0.06948 | 0.06826 |
#> +-------+---------+---------+ 
# Groups as columns
tabulate_performance(
  x = performance,
  group = "sex",
  shape = term ~ group + model
)
#> +-------+--------+--------+--------+--------+
#> |       | Female          | Male            |
#> +-------+--------+--------+--------+--------+
#> |       | Base   | Full   | Base   | Full   |
#> +=======+========+========+========+========+
#> | AUC   | 0.7405 | 0.7781 | 0.7353 | 0.7826 |
#> +-------+--------+--------+--------+--------+
#> | Slope | 1.0371 | 0.9876 | 0.9783 | 1.0072 |
#> +-------+--------+--------+--------+--------+
#> | Brier | 0.0518 | 0.0522 | 0.0870 | 0.0841 |
#> +-------+--------+--------+--------+--------+ 

# Decision curves
tabulate_performance(x = performance, what = "dca", group = "Overall")
#> 
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> | Threshold |                                     | Base   | Full    | Treat All | Treat None | Perfect |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | 5%        | Net benefit                         | 0.0440 | 0.0496  | 0.0366    | 0.0000     | 0.0847  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Net benefit (untreated)             | 0.1407 | 0.2482  | 0.0000    | -0.6950    | 0.9153  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Standardised net benefit            | 0.5189 | 0.5858  | 0.4316    | 0.0000     | 1.0000  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Expected cost                       | 0.0387 | 0.0334  | 0.0458    | 0.0805     | 0.0000  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Test tradeoff (TP)                  | 135    | 77      | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Test tradeoff (TN)                  | 7      | 4       | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Net benefit difference              | Ref.   | 0.0057  | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Standardised net benefit difference | Ref.   | 0.0668  | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TP)      | Ref.   | 177     | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TN)      | Ref.   | 9       | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Expected cost difference            | Ref.   | -0.0054 | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> | 10%       | Net benefit                         | 0.0274 | 0.0311  | -0.0169   | 0.0000     | 0.0847  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Net benefit (untreated)             | 0.3994 | 0.4320  | 0.0000    | 0.1525     | 0.9153  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Standardised net benefit            | 0.3236 | 0.3665  | -0.2000   | 0.0000     | 1.0000  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Expected cost                       | 0.0516 | 0.0483  | 0.0915    | 0.0763     | 0.0000  |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Test tradeoff (TP)                  | 36     | 32      | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Test tradeoff (TN)                  | 4      | 4       | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Net benefit difference              | Ref.   | 0.0036  | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Standardised net benefit difference | Ref.   | 0.0428  | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TP)      | Ref.   | 275     | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TN)      | Ref.   | 31      | —         | —          | —       |
#> +-----------+-------------------------------------+--------+---------+-----------+------------+---------+
#> |           | Expected cost difference            | Ref.   | -0.0033 | —         | —          | —       |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Test tradeoff: number of people who must be tested to gain one true positive (TP) or true negative    |
#> | (TN) over the better of Treat All and Treat None.                                                     |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Incremental test tradeoff: number of people who must be tested to gain one TP or TN over the          |
#> | reference Base model.                                                                                 |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Net benefit difference: the model's net benefit minus Base's net benefit.                             |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Standardised net benefit: the net benefit divided by the observed risk, the share of the benefit of   |
#> | perfect prediction.                                                                                   |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Standardised net benefit difference: the net benefit difference divided by the observed risk.         |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Expected cost: false positives weighted by the threshold t plus false negatives weighted by 1 - t;    |
#> | lower is better.                                                                                      |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Expected cost difference: the model's expected cost minus Base's; negative is a lower cost.           |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | Ref.: the reference Base model.                                                                       |
#> +===========+=====================================+========+=========+===========+============+=========+
#> | —: not computed for Treat All, Treat None and Perfect, which use no model.                            |
#> +===========+=====================================+========+=========+===========+============+=========+ 
# Per 1,000 people, three measures, no reference strategies
tabulate_performance(
  x = performance,
  what = "dca",
  group = "Overall",
  metrics = c("net_benefit", "test_tradeoff", "net_benefit_difference"),
  references = character(),
  per = 1000,
  fmt = 1
)
#> 
#> +-----------+------------------------+------+------+
#> | Threshold |                        | Base | Full |
#> +===========+========================+======+======+
#> | 5%        | Net benefit            | 44.0 | 49.6 |
#> +-----------+------------------------+------+------+
#> |           | Test tradeoff (TP)     | 135  | 77   |
#> +-----------+------------------------+------+------+
#> |           | Net benefit difference | Ref. | 5.7  |
#> +-----------+------------------------+------+------+
#> | 10%       | Net benefit            | 27.4 | 31.1 |
#> +-----------+------------------------+------+------+
#> |           | Test tradeoff (TP)     | 36   | 32   |
#> +-----------+------------------------+------+------+
#> |           | Net benefit difference | Ref. | 3.6  |
#> +===========+========================+======+======+
#> | Net benefit per 1,000 people.                    |
#> +===========+========================+======+======+
#> | Test tradeoff: number of people who must be      |
#> | tested to gain one true positive (TP) or true    |
#> | negative (TN) over the better of Treat All and   |
#> | Treat None.                                      |
#> +===========+========================+======+======+
#> | Net benefit difference: the model's net benefit  |
#> | minus Base's net benefit.                        |
#> +===========+========================+======+======+
#> | Ref.: the reference Base model.                  |
#> +===========+========================+======+======+ 
# Treat All only, at one threshold
tabulate_performance(
  x = performance,
  what = "dca",
  group = "Overall",
  thresholds = 0.1,
  references = "Treat All"
)
#> 
#> +-------------------------------------+--------+---------+-----------+
#> |                                     | Base   | Full    | Treat All |
#> +=====================================+========+=========+===========+
#> | Net benefit                         | 0.0274 | 0.0311  | -0.0169   |
#> +-------------------------------------+--------+---------+-----------+
#> | Net benefit (untreated)             | 0.3994 | 0.4320  | 0.0000    |
#> +-------------------------------------+--------+---------+-----------+
#> | Standardised net benefit            | 0.3236 | 0.3665  | -0.2000   |
#> +-------------------------------------+--------+---------+-----------+
#> | Expected cost                       | 0.0516 | 0.0483  | 0.0915    |
#> +-------------------------------------+--------+---------+-----------+
#> | Test tradeoff (TP)                  | 36     | 32      | —         |
#> +-------------------------------------+--------+---------+-----------+
#> | Test tradeoff (TN)                  | 4      | 4       | —         |
#> +-------------------------------------+--------+---------+-----------+
#> | Net benefit difference              | Ref.   | 0.0036  | —         |
#> +-------------------------------------+--------+---------+-----------+
#> | Standardised net benefit difference | Ref.   | 0.0428  | —         |
#> +-------------------------------------+--------+---------+-----------+
#> | Incremental test tradeoff (TP)      | Ref.   | 275     | —         |
#> +-------------------------------------+--------+---------+-----------+
#> | Incremental test tradeoff (TN)      | Ref.   | 31      | —         |
#> +-------------------------------------+--------+---------+-----------+
#> | Expected cost difference            | Ref.   | -0.0033 | —         |
#> +=====================================+========+=========+===========+
#> | Test tradeoff: number of people who must be tested to gain one     |
#> | true positive (TP) or true negative (TN) over the better of Treat  |
#> | All and Treat None.                                                |
#> +=====================================+========+=========+===========+
#> | Incremental test tradeoff: number of people who must be tested to  |
#> | gain one TP or TN over the reference Base model.                   |
#> +=====================================+========+=========+===========+
#> | Net benefit difference: the model's net benefit minus Base's net   |
#> | benefit.                                                           |
#> +=====================================+========+=========+===========+
#> | Standardised net benefit: the net benefit divided by the observed  |
#> | risk, the share of the benefit of perfect prediction.              |
#> +=====================================+========+=========+===========+
#> | Standardised net benefit difference: the net benefit difference    |
#> | divided by the observed risk.                                      |
#> +=====================================+========+=========+===========+
#> | Expected cost: false positives weighted by the threshold t plus    |
#> | false negatives weighted by 1 - t; lower is better.                |
#> +=====================================+========+=========+===========+
#> | Expected cost difference: the model's expected cost minus Base's;  |
#> | negative is a lower cost.                                          |
#> +=====================================+========+=========+===========+
#> | Ref.: the reference Base model.                                    |
#> +=====================================+========+=========+===========+
#> | —: not computed for Treat All, which uses no model.                |
#> +=====================================+========+=========+===========+ 

# \donttest{
# Validation
validation <- validate_performance(
  model = models,
  data = cvd,
  metrics = c("auc", "slope", "brier"),
  thresholds = c(0.05, 0.1),
  reference = "Base",
  added_value = TRUE,
  by = "sex",
  B = 3,
  show_progress = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
# Corrected values with intervals, by group
tabulate_performance(x = validation, labels = c(sex = "Sex"))
#> 
#> +----------+---------+-------+-------------------------+-------------------------+
#> | Variable |         |       | Base                    | Full                    |
#> +==========+=========+=======+=========================+=========================+
#> | Overall  | Overall | AUC   | 0.7465 [0.7276, 0.7654] | 0.7844 [0.7768, 0.7921] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          |         | Slope | 0.9738 [0.8691, 1.0785] | 0.9734 [0.9305, 1.0164] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          |         | Brier | 0.0699 [0.0673, 0.0725] | 0.0687 [0.0659, 0.0715] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> | Sex      | Female  | AUC   | 0.7342 [0.7146, 0.7537] | 0.7689 [0.7386, 0.7992] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          |         | Slope | 0.9902 [0.8947, 1.0856] | 0.9276 [0.7948, 1.0603] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          |         | Brier | 0.0522 [0.0483, 0.0561] | 0.0528 [0.0494, 0.0563] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          | Male    | AUC   | 0.7330 [0.6945, 0.7716] | 0.7817 [0.7652, 0.7983] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          |         | Slope | 0.9603 [0.7834, 1.1372] | 0.9987 [0.9198, 1.0775] |
#> +----------+---------+-------+-------------------------+-------------------------+
#> |          |         | Brier | 0.0877 [0.0802, 0.0951] | 0.0846 [0.0774, 0.0918] |
#> +==========+=========+=======+=========================+=========================+
#> | Values corrected for optimism by bootstrap (3 resamples), with 95% ABCLOC      |
#> | intervals.                                                                     |
#> +==========+=========+=======+=========================+=========================+ 
# Original and corrected values, overall
tabulate_performance(
  x = validation,
  type = c("original", "corrected"),
  group = "Overall",
  shape = term ~ model + type
)
#> +-------+-------------------------+-------------------------+-------------------------+-------------------------+
#> |       | Base                                              | Full                                              |
#> +-------+-------------------------+-------------------------+-------------------------+-------------------------+
#> |       | original                | corrected               | original                | corrected               |
#> +=======+=========================+=========================+=========================+=========================+
#> | AUC   | 0.7512 [0.7442, 0.7632] | 0.7465 [0.7276, 0.7654] | 0.7894 [0.7891, 0.7962] | 0.7844 [0.7768, 0.7921] |
#> +-------+-------------------------+-------------------------+-------------------------+-------------------------+
#> | Slope | 1.0000 [1.0000, 1.0000] | 0.9738 [0.8691, 1.0785] | 1.0000 [1.0000, 1.0000] | 0.9734 [0.9305, 1.0164] |
#> +-------+-------------------------+-------------------------+-------------------------+-------------------------+
#> | Brier | 0.0695 [0.0679, 0.0702] | 0.0699 [0.0673, 0.0725] | 0.0683 [0.0667, 0.0690] | 0.0687 [0.0659, 0.0715] |
#> +=======+=========================+=========================+=========================+=========================+
#> | Values corrected for optimism by bootstrap (3 resamples), with 95% ABCLOC intervals; original values with     |
#> | percentile intervals.                                                                                         |
#> +=======+=========================+=========================+=========================+=========================+ 

# Differences from the reference
tabulate_performance(x = validation, what = "comparisons", group = "Overall")
#> 
#> +-------+----------------------------+
#> |       | Full                       |
#> +=======+============================+
#> | AUC   | 0.0379 [0.0189, 0.0569]    |
#> +-------+----------------------------+
#> | Slope | -0.0003 [-0.0723, 0.0716]  |
#> +-------+----------------------------+
#> | Brier | -0.0012 [-0.0015, -0.0010] |
#> +=======+============================+
#> | Values corrected for optimism by   |
#> | bootstrap (3 resamples), with 95%  |
#> | ABCLOC intervals.                  |
#> +=======+============================+
#> | Differences from the reference     |
#> | Base model.                        |
#> +=======+============================+ 
# Each model's value beside its difference from the reference
tabulate_performance(
  x = validation,
  what = "comparisons",
  model = c("Base", "Full"),
  group = "Overall",
  estimate = "{model_estimate} [{model_conf.low}, {model_conf.high}]",
  statistic = c(Difference = "{estimate} [{conf.low}, {conf.high}]"),
  shape = term ~ model + statistic
)
#> +-------+-------------------------+-------------------------+----------------------------+
#> |       | Base                    | Full                                                 |
#> +-------+-------------------------+-------------------------+----------------------------+
#> |       | Est.                    | Est.                    | Difference                 |
#> +=======+=========================+=========================+============================+
#> | AUC   | 0.7465 [0.7276, 0.7654] | 0.7844 [0.7768, 0.7921] | 0.0379 [0.0189, 0.0569]    |
#> +-------+-------------------------+-------------------------+----------------------------+
#> | Slope | 0.9738 [0.8691, 1.0785] | 0.9734 [0.9305, 1.0164] | -0.0003 [-0.0723, 0.0716]  |
#> +-------+-------------------------+-------------------------+----------------------------+
#> | Brier | 0.0699 [0.0673, 0.0725] | 0.0687 [0.0659, 0.0715] | -0.0012 [-0.0015, -0.0010] |
#> +=======+=========================+=========================+============================+
#> | Values corrected for optimism by bootstrap (3 resamples), with 95% ABCLOC intervals.   |
#> +=======+=========================+=========================+============================+
#> | Differences from the reference Base model.                                             |
#> +=======+=========================+=========================+============================+ 
# The same, the values with 3 decimals and the differences with 4
tabulate_performance(
  x = validation,
  what = "comparisons",
  model = c("Base", "Full"),
  group = "Overall",
  estimate = "{model_estimate} [{model_conf.low}, {model_conf.high}]",
  statistic = c(Difference = "{estimate} [{conf.low}, {conf.high}]"),
  shape = term ~ model + statistic,
  fmt = modelsummary::fmt_statistic(
    model_estimate = 3,
    model_conf.low = 3,
    model_conf.high = 3,
    estimate = 4,
    conf.low = 4,
    conf.high = 4
  )
)
#> +-------+----------------------+----------------------+----------------------------+
#> |       | Base                 | Full                                              |
#> +-------+----------------------+----------------------+----------------------------+
#> |       | Est.                 | Est.                 | Difference                 |
#> +=======+======================+======================+============================+
#> | AUC   | 0.747 [0.728, 0.765] | 0.784 [0.777, 0.792] | 0.0379 [0.0189, 0.0569]    |
#> +-------+----------------------+----------------------+----------------------------+
#> | Slope | 0.974 [0.869, 1.078] | 0.973 [0.931, 1.016] | -0.0003 [-0.0723, 0.0716]  |
#> +-------+----------------------+----------------------+----------------------------+
#> | Brier | 0.070 [0.067, 0.072] | 0.069 [0.066, 0.071] | -0.0012 [-0.0015, -0.0010] |
#> +=======+======================+======================+============================+
#> | Values corrected for optimism by bootstrap (3 resamples), with 95% ABCLOC        |
#> | intervals.                                                                       |
#> +=======+======================+======================+============================+
#> | Differences from the reference Base model.                                       |
#> +=======+======================+======================+============================+ 
# The fractions of new information, and both sections in one table
tabulate_performance(x = validation, what = "added_value", group = "Overall")
#> 
#> +----------------------------------------+-------------------------+
#> |                                        | Full                    |
#> +========================================+=========================+
#> | Fraction of new information (LR)       | 0.2211 [0.1361, 0.3062] |
#> +----------------------------------------+-------------------------+
#> | Fraction of new information (variance) | 0.2544 [0.2218, 0.3016] |
#> +========================================+=========================+
#> | Values corrected for optimism by bootstrap (3 resamples), with   |
#> | 95% ABCLOC intervals.                                            |
#> +========================================+=========================+
#> | Differences from the reference Base model.                       |
#> +========================================+=========================+ 
tabulate_performance(
  x = validation,
  what = c("comparisons", "added_value"),
  group = "Overall"
)
#> 
#> +---------------------+----------------------------------------+----------------------------+
#> | Section             |                                        | Full                       |
#> +=====================+========================================+============================+
#> | Discrimination      | AUC                                    | 0.0379 [0.0189, 0.0569]    |
#> +---------------------+----------------------------------------+----------------------------+
#> | Calibration         | Slope                                  | -0.0003 [-0.0723, 0.0716]  |
#> +---------------------+----------------------------------------+----------------------------+
#> | Overall performance | Brier                                  | -0.0012 [-0.0015, -0.0010] |
#> +---------------------+----------------------------------------+----------------------------+
#> | Added value         | Fraction of new information (LR)       | 0.2211 [0.1361, 0.3062]    |
#> +---------------------+----------------------------------------+----------------------------+
#> |                     | Fraction of new information (variance) | 0.2544 [0.2218, 0.3016]    |
#> +=====================+========================================+============================+
#> | Values corrected for optimism by bootstrap (3 resamples), with 95% ABCLOC intervals.      |
#> +=====================+========================================+============================+
#> | Differences from the reference Base model.                                                |
#> +=====================+========================================+============================+ 

# Validated decision curves, per 1,000 people
tabulate_performance(
  x = validation,
  what = "dca",
  group = "Overall",
  thresholds = 0.1,
  type = c("original", "corrected"),
  per = 1000,
  fmt = 1
)
#> 
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> | Type      |                                     | Base  | Full  | Treat All | Treat None | Perfect |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | original  | Net benefit                         | 27.4  | 31.1  | -16.9     | 0.0        | 84.7    |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Net benefit (untreated)             | 399.4 | 432.0 | 0.0       | 152.5      | 915.3   |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Standardised net benefit            | 0.3   | 0.4   | -0.2      | 0.0        | 1.0     |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Expected cost                       | 51.6  | 48.3  | 91.5      | 76.3       | 0.0     |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Test tradeoff (TP)                  | 36    | 32    | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Test tradeoff (TN)                  | 4     | 4     | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Net benefit difference              | Ref.  | 3.6   | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Standardised net benefit difference | Ref.  | 0.0   | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TP)      | Ref.  | 275   | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TN)      | Ref.  | 31    | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Expected cost difference            | Ref.  | -3.3  | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> | corrected | Net benefit                         | 25.8  | 30.1  | -16.9     | 0.0        | 84.7    |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Net benefit (untreated)             | 384.8 | 423.7 | 0.0       | 152.5      | 915.3   |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Standardised net benefit            | 0.3   | 0.4   | -0.2      | 0.0        | 1.0     |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Expected cost                       | 53.0  | 49.2  | 91.5      | 76.3       | 0.0     |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Test tradeoff (TP)                  | 39    | 33    | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Test tradeoff (TN)                  | 4     | 4     | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Net benefit difference              | Ref.  | 4.3   | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Standardised net benefit difference | Ref.  | 0.1   | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TP)      | Ref.  | 231   | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Incremental test tradeoff (TN)      | Ref.  | 26    | —         | —          | —       |
#> +-----------+-------------------------------------+-------+-------+-----------+------------+---------+
#> |           | Expected cost difference            | Ref.  | -3.9  | —         | —          | —       |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Values corrected for optimism by bootstrap (3 resamples).                                          |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Net benefit and expected cost per 1,000 people.                                                    |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Test tradeoff: number of people who must be tested to gain one true positive (TP) or true          |
#> | negative (TN) over the better of Treat All and Treat None.                                         |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Incremental test tradeoff: number of people who must be tested to gain one TP or TN over the       |
#> | reference Base model.                                                                              |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Net benefit difference: the model's net benefit minus Base's net benefit.                          |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Standardised net benefit: the net benefit divided by the observed risk, the share of the benefit   |
#> | of perfect prediction.                                                                             |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Standardised net benefit difference: the net benefit difference divided by the observed risk.      |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Expected cost: false positives weighted by the threshold t plus false negatives weighted by 1 -    |
#> | t; lower is better.                                                                                |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Expected cost difference: the model's expected cost minus Base's; negative is a lower cost.        |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | Ref.: the reference Base model.                                                                    |
#> +===========+=====================================+=======+=======+===========+============+=========+
#> | —: not computed for Treat All, Treat None and Perfect, which use no model.                         |
#> +===========+=====================================+=======+=======+===========+============+=========+ 

# Multiple imputation: pooled, or one imputed dataset
dat <- cvd
dat$sbp[1:300] <- NA
imputation <- Hmisc::aregImpute(
  ~ cvd_5y + age + sex + smoking + sbp + tc_hdl + prs,
  data = dat,
  n.impute = 2,
  pr = FALSE
)
complete <- dat[!is.na(dat$sbp), ]
base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
            family = binomial, data = complete, x = TRUE)
models <- list(Base = base, Full = update(base, . ~ . + prs))
imputed <- validate_performance(
  model = models,
  data = dat,
  imputation = imputation,
  metrics = c("auc", "brier"),
  B = 3,
  show_progress = FALSE
)
tabulate_performance(x = imputed)
#> 
#> +-------+-------------------------+-------------------------+
#> |       | Base                    | Full                    |
#> +=======+=========================+=========================+
#> | AUC   | 0.7420 [0.7286, 0.7555] | 0.7866 [0.7772, 0.7961] |
#> +-------+-------------------------+-------------------------+
#> | Brier | 0.0690 [0.0666, 0.0715] | 0.0677 [0.0655, 0.0699] |
#> +=======+=========================+=========================+
#> | Values corrected for optimism by bootstrap (3             |
#> | resamples), with 95% ABCLOC intervals.                    |
#> +=======+=========================+=========================+
#> | Averaged over 2 imputed datasets.                         |
#> +=======+=========================+=========================+ 
tabulate_performance(x = imputed, imputation = 2)
#> 
#> +-------+-------------------------+-------------------------+
#> |       | Base                    | Full                    |
#> +=======+=========================+=========================+
#> | AUC   | 0.7293 [0.7123, 0.7463] | 0.7739 [0.7620, 0.7858] |
#> +-------+-------------------------+-------------------------+
#> | Brier | 0.0698 [0.0661, 0.0734] | 0.0685 [0.0654, 0.0716] |
#> +=======+=========================+=========================+
#> | Values corrected for optimism by bootstrap (3             |
#> | resamples), with 95% ABCLOC intervals.                    |
#> +=======+=========================+=========================+
#> | Imputed dataset 2 of 2.                                   |
#> +=======+=========================+=========================+ 
# }

# Other modelsummary outputs
if (FALSE) { # \dontrun{
tabulate_performance(
  x = validation,
  output = file.path(tempdir(), "performance.docx")
)
tabulate_performance(x = validation, output = "flextable")
} # }
```
