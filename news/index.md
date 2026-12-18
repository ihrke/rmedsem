# Changelog

## rmedsem 1.2.0

### Breaking changes

- [`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) is
  a single function for all models instead of an S3 generic, with the
  same argument order for all packages
- Zhao, Lynch & Chen approach: the indirect effect is significant if its
  interval excludes zero (before: normal-theory p-value)
- RIT is signed, and not interpreted if the indirect and direct effects
  have opposite signs
- Moderated mediation uses unstandardized effects by default
- Bayesian models are not classified with the frequentist procedures
- `plot(type = "effect")` is a bar chart instead of a pie chart

### New features

- New estimation packages and user-defined tests can be added (see
  [`vignette("extending")`](https://ihrke.github.io/rmedsem/articles/extending.md))
- New arguments `inference` and `primary` to select the tests, and
  `seed` for reproducible results
- Bootstrap test for lavaan models fitted with `se = "bootstrap"`
- Moderated mediation for all supported packages that estimate
  interactions
- [`summary()`](https://rdrr.io/r/base/summary.html) shows a p-value for
  the total effect
- Moderation effects in
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`coef()`](https://rdrr.io/r/stats/coef.html),
  [`confint()`](https://rdrr.io/r/stats/confint.html) and
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
- Warnings for further paths from X to Y, interactions that are ignored,
  the scale of standardized interactions, ordered variables,
  non-convergence and failed bootstrap samples
- RIT and the effect plot are withheld if X and M interact
- New vignettes: “Get started with rmedsem”, “Technical details” and
  “Adding a backend and an inference method”

### Bug fixes

- lavaan and blavaan: standardized effects, Upsilon and the rule for RIT
  in models with an interaction `X:W` refer to W = 0, like the
  unstandardized effects (before: to the mean of W)
- modsem: corrected standard errors of standardized effects; multi-group
  models are rejected (before: results of the first group)
- lavaan: corrected standard errors for models with equality constraints
- Test functions: the covariance matrix is matched to the coefficients
  by name
- Interaction terms could be confused with other variables of a similar
  name
- Clear errors for fixed paths, feedback loops, missing standard errors
  and invalid arguments

## rmedsem 1.1.1

- New backend for PLS-SEM and PLSc-SEM models estimated with
  [plssem](https://kss2k.github.io/plssem/)

## rmedsem 1.1.0

CRAN release: 2026-09-16

### Breaking changes

- [`summary()`](https://rdrr.io/r/base/summary.html) returns a
  `summary.rmedsem` object
- [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
  a plain data frame
- [`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
  stops with an error for models that previously ran but gave wrong or
  empty results
- `ci.two.tailed` now determines all intervals
- blavaan: the direct effect’s `pval` is now the posterior probability
  of the opposite sign
- `mcreps` defaults to 5000 and is no longer raised to the sample size
- RID is not reported if the direct effect is not significant;
  [`RIT()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md)
  warns if the total effect is too small

### New features

- [`summary()`](https://rdrr.io/r/base/summary.html) method
- New methods [`coef()`](https://rdrr.io/r/stats/coef.html),
  [`confint()`](https://rdrr.io/r/stats/confint.html) and
  [`nobs()`](https://rdrr.io/r/stats/nobs.html) for `rmedsem` objects.
- `rmedsem.blavaan()` gains `ci.two.tailed` and `hdi` (highest-density
  intervals)
- Printing is now an extensible S3 method system
- Result objects gain the elements `zlc.method`
- All exported functions check their arguments and stop with informative
  messages
- lavaan: a warning is given if the model did not converge.
- cSEM: new `seed` argument; results are reproducible with
  [`set.seed()`](https://rdrr.io/r/base/Random.html)

### Bug fixes

- lavaan and modsem models with labelled regression paths (e.g.,
  `read ~ a*math`) now work
- blavaan: the rows of the printed table were shifted relative to their
  labels
- modsem: the moderation effects are printed in causal direction
- cSEM: the bootstrap interval of the indirect effect was taken from the
  incorrect row
- `digits` and `indent` are passed correctly to the effect-size output.
- [`plot_coef()`](https://ihrke.github.io/rmedsem/reference/plot.rmedsem.md)
  no longer emits a `position_dodge()` warning
- Very small p-values are no longer printed as `0`
- [`plot_effect()`](https://ihrke.github.io/rmedsem/reference/plot.rmedsem.md)
  title and caption are wrapped to fit small figures
- [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`plot_effect()`](https://ihrke.github.io/rmedsem/reference/plot.rmedsem.md)
  flag RIT and RID values that should not be interpreted
- Clearer printed output
- Dependencies on dplyr and purrr removed

### Documentation

- Help pages were merged into a compact set:
  [`?rmedsem`](https://ihrke.github.io/rmedsem/reference/rmedsem.md),
  `?rmedsem-methods`, `?effect-sizes` and
  [`?plot.rmedsem`](https://ihrke.github.io/rmedsem/reference/plot.rmedsem.md)
- Examples for all backends
- Corrected and completed the documentation of the datasets
  (incl. sources and response scales)
- New article “Working with the results”
- Added CRAN badge to README

## rmedsem 1.0.0

CRAN release: 2026-03-16

- Initial CRAN release.
- Support for mediation analysis with lavaan (CB-SEM), cSEM (PLS-SEM),
  blavaan (Bayesian SEM), and modsem (moderated mediation).
- Implements Baron and Kenny (1986) and Zhao, Lynch & Chen (2010)
  approaches.
- Reports indirect effects via Sobel, Delta, and Monte-Carlo methods.
- Effect size measures: RIT and RID.
- Summary and plot methods for results.
- Fix standard error calculation for standardized coefficients in
  rmedsem.lavaan and rmedsem.modsem (contributed by Kjell Slupphaug).
- New `ci.two.tailed` parameter for configurable confidence interval
  width.
