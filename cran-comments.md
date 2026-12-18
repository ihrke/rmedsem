## Update

This is an update of rmedsem (1.1.0 -> 1.2.0). The main changes are:

- Support for models estimated with the package 'plssem'.
- The package was restructured: all computations are generic, and support for
  further estimation packages and further tests can be added by users.
- Corrections of standard errors, effect sizes and classifications in some
  models, and more checks of the input models.
- Two vignettes (statistical methods; extending the package).

See NEWS.md for details.

## R CMD check results

0 errors | 0 warnings | 1 note

* Examples with CPU or elapsed time > 5s: `rmedsem`. The examples that take
  this long are in `\donttest{}`; they fit models with the suggested packages
  (most of the time is used by the Bayesian model fitted with 'blavaan').

## Test environments

* local Ubuntu 25.04, R 4.5.3 (`R CMD check --as-cran --run-donttest`, and
  `R CMD check` with `_R_CHECK_DEPENDS_ONLY_=true`)

## Reverse dependencies

There are currently no reverse dependencies on CRAN.
