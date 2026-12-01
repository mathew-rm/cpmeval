#' Simulated cardiovascular cohort
#'
#' A simulated cohort of 10,000 adults aged 30 to 79, followed for 5 to 10
#' years for a first cardiovascular event, with death from another cause as
#' a competing event. Systolic blood pressure is missing for 1,090 people
#' (more often the younger), the cholesterol ratio for 816 (more often those
#' without lipid-lowering medicine), smoking for 416 and the IRSD quintile
#' for 296. 7,600 people have every value.
#'
#' @format A data frame with 10,000 rows and 16 columns:
#' \describe{
#'   \item{age}{Age in years.}
#'   \item{age_group}{`"30-59"` or `"60-79"`.}
#'   \item{sex}{`"Female"` or `"Male"`.}
#'   \item{smoking}{`"Never"`, `"Former"` or `"Current"`.}
#'   \item{sbp}{Systolic blood pressure, mmHg.}
#'   \item{tc_hdl}{Total to HDL cholesterol ratio.}
#'   \item{diabetes, bp_lowering, lipid_lowering, af}{Diabetes, blood
#'     pressure-lowering medicine, lipid-lowering medicine and atrial
#'     fibrillation: `"No"` or `"Yes"`.}
#'   \item{seifa}{Quintile of the Index of Relative Socio-economic
#'     Disadvantage (IRSD) of the Socio-Economic Indexes for Areas (SEIFA),
#'     1 (most disadvantaged) to 5.}
#'   \item{prs}{Polygenic risk score, standardised. Its log hazard ratio per
#'     standard deviation is 1.3 up to age 48 and falls by 0.06 a year to 0.2
#'     from age 67.}
#'   \item{time}{Years to the first event or censoring.}
#'   \item{status}{1 for a cardiovascular event, 0 otherwise.}
#'   \item{cause}{0 censored, 1 cardiovascular event, 2 death from another
#'     cause.}
#'   \item{cvd_5y}{1 for a cardiovascular event within 5 years, 0 otherwise.
#'     No one is censored before 5 years.}
#' }
#' @source Simulated: `data-raw/cvd.R` in the package's repository.
#' @concept models
"cvd"
