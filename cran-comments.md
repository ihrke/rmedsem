## Update

This is an update of rmedsem (1.1.0 -> 1.2.0). The main changes are:

- Support for models estimated with the package 'plssem'.
- The package was restructured: all computations are generic, and support for
  further estimation packages and further tests can be added by users.
- Corrections of standard errors, effect sizes and classifications in some
  models, and more checks of the input models.
- Three vignettes (getting started; statistical methods; extending the package).

See NEWS.md for details.

## R CMD check results

0 errors | 0 warnings | 1 note

* Examples with CPU or elapsed time > 5s: `rmedsem`. The examples that take
  this long are in `\donttest{}`; they fit and bootstrap small models
  with 'lavaan' and each of the suggested estimation packages (about 20s in
  total; the Bayesian model fitted with 'blavaan' takes about 9s).

## Test environments

* local Ubuntu 25.04, R 4.5.3 (`R CMD check --as-cran --run-donttest`, and
  `R CMD check` with `_R_CHECK_DEPENDS_ONLY_=true`)

## Reverse dependencies

There are currently no reverse dependencies on CRAN.
