## Update

This is an update of rmedsem (1.1.0 -> 1.2.0). The main changes are:

- Support for models estimated with the package 'plssem'.
- The package was restructured: all computations are generic, and support for
  further estimation packages and further tests can be added by users.
- Corrections of standard errors, effect sizes and classifications in some
  models, and more checks of the input models.
- Three vignettes (getting started; technical details; extending the package).

See NEWS.md for details.

## R CMD check results

0 errors | 0 warnings | 1 note

* Possibly misspelled words in DESCRIPTION: Iacobucci, et, al. These are
  correct: "Iacobucci et al. (2007)" is a reference.

With `--run-donttest`, there is also a note on examples with CPU or elapsed
time > 5s for `rmedsem`. These examples are in `\donttest{}`; they fit and
bootstrap small models with 'lavaan' and each of the suggested estimation
packages (about 30s in total).

## Test environments

* local Ubuntu 25.04, R 4.5.3 (`R CMD check --as-cran --run-donttest`)
* GitHub Actions: Ubuntu (R-devel and R-release), macOS (R-release),
  Windows (R-release)
* win-builder (R-devel)

## Reverse dependencies

There are currently no reverse dependencies on CRAN.
