# Simulated cardiovascular cohort

A simulated cohort of 10,000 adults aged 30 to 79, followed for 5 to 10
years for a first cardiovascular event, with death from another cause as
a competing event. Systolic blood pressure is missing for 1,090 people
(more often the younger), the cholesterol ratio for 816 (more often
those without lipid-lowering medicine), smoking for 416 and the IRSD
quintile for 296. 7,600 people have every value.

## Usage

``` r
cvd
```

## Format

A data frame with 10,000 rows and 16 columns:

- age:

  Age in years.

- age_group:

  `"30-59"` or `"60-79"`.

- sex:

  `"Female"` or `"Male"`.

- smoking:

  `"Never"`, `"Former"` or `"Current"`.

- sbp:

  Systolic blood pressure, mmHg.

- tc_hdl:

  Total to HDL cholesterol ratio.

- diabetes, bp_lowering, lipid_lowering, af:

  Diabetes, blood pressure-lowering medicine, lipid-lowering medicine
  and atrial fibrillation: `"No"` or `"Yes"`.

- seifa:

  Quintile of the Index of Relative Socio-economic Disadvantage (IRSD)
  of the Socio-Economic Indexes for Areas (SEIFA), 1 (most
  disadvantaged) to 5.

- prs:

  Polygenic risk score, standardised. Its log hazard ratio per standard
  deviation is 1.3 up to age 48 and falls by 0.06 a year to 0.2 from age
  67.

- time:

  Years to the first event or censoring.

- status:

  1 for a cardiovascular event, 0 otherwise.

- cause:

  0 censored, 1 cardiovascular event, 2 death from another cause.

- cvd_5y:

  1 for a cardiovascular event within 5 years, 0 otherwise. No one is
  censored before 5 years.

## Source

Simulated: `data-raw/cvd.R` in the package's repository.
