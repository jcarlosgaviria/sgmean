## Submission notes

This is an update (0.1.2 -> 0.2.0). The behaviour of `sgmean()` is unchanged;
the new version adds functions that build on it:

* Inference for the proportional trimmed mean: `se_trimmed()`, `ci_trimmed()`,
  `ttest_trimmed()`, `ttest_rel_trimmed()`, `ttest_ind_trimmed()` (Yuen-type
  tests returning `htest` objects) and `effect_size_trimmed()`.
* Diagnostics: `diagnose_truncation()` and `plot_trim_profile()`.
* Descriptive statistics: `sg_summary()`, `winsorized_mean()`,
  `winsorized_sigma()`, `sg_quantile()`, `quartiles()`, `iqr()`,
  `geometric_mean()`, `dam()`, `sbi()`, `skewness()`, `kurtosis()`, `cv()`,
  `std_error()`, `sg_mode()`, and `set_language()` for English/Spanish labels
  of the printed tables.
* The package now imports `stats` and `graphics` (base packages).
* The tests include reference values shared with a Python implementation of
  the same methods.

## Test environments

* local Windows 10 x64, R 4.5.3 (ucrt)
* win-builder, R-devel (2026-11-17 r90926 ucrt)

## R CMD check results

0 errors | 0 warnings | 1 note

* Local check: the only NOTE is "Skipping checking math rendering:
  package 'V8' unavailable". It only reports that the optional package
  'V8' is not installed on my machine; it does not concern the package.
* win-builder (R-devel): 1 NOTE, from "checking CRAN incoming
  feasibility". It lists the maintainer and flags as possibly misspelled
  the words 'Hyndman' and 'Yuen' (surnames of authors cited in the
  Description) and 'winsorized' (a standard statistical term). All three
  are spelled correctly.

## Reverse dependencies

There are no reverse dependencies.
