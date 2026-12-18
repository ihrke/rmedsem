# Tests of Effects in Mediation Models

These functions are the developer interface of the package. They are
used by
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) and
are not needed to run an analysis.

## Usage

``` r
med_test_sobel(effect, est, draws = NULL, level = 0.95, ...)

med_test_delta(effect, est, draws = NULL, level = 0.95, ...)

med_test_montecarlo(
  effect,
  est,
  draws = NULL,
  level = 0.95,
  R = 5000,
  theta = NULL,
  ...
)

med_test_bootstrap(effect, est, draws, level = 0.95, ...)

med_test_posterior(effect, est, draws, level = 0.95, hdi = FALSE, ...)
```

## Arguments

- effect:

  a
  [med_effect](https://ihrke.github.io/rmedsem/reference/med_effect.md)
  object, the effect to test

- est:

  a list with the estimates of the path coefficients, see section
  'User-defined methods'

- draws:

  `NULL` or a matrix of bootstrap or posterior draws of the path
  coefficients, see section 'User-defined methods'

- level:

  the level of the interval, a number between 0 and 1

- ...:

  further arguments (unused)

- R:

  the number of Monte-Carlo samples

- theta:

  `NULL` or a matrix of Monte-Carlo draws of the path coefficients, with
  one named column per element of `est$coef`; if given, `R` is ignored

- hdi:

  a logical; if `TRUE`, a highest density interval (requires the
  HDInterval package), otherwise an equal-tailed interval

## Value

A named numeric vector with elements `coef`, `se`, `zval`, `pval`,
`lower` and `upper`; `med_test_posterior()` returns in addition `pvpos`,
`pvneg`, `ERpos` and `ERneg`.

## Details

Each function tests an effect (e.g. the indirect effect) from the
estimated path coefficients and, where needed, their bootstrap or
posterior draws. All functions share the signature
`f(effect, est, draws, level, ...)`, so that
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) can
use them interchangeably (argument `inference`). Further methods are
added by writing a function with the same signature and return value,
see section 'User-defined methods'.

- `med_test_sobel()`:

  First-order delta method without the covariances of the path
  coefficients. For the indirect effect a \* b, this is the Sobel test
  with standard error sqrt(b^2 var(a) + a^2 var(b)).

- `med_test_delta()`:

  Delta method: the standard error is sqrt(g' V g), where g is the
  gradient of the effect and V the variance-covariance matrix of the
  path coefficients.

- `med_test_montecarlo()`:

  Monte-Carlo method: `R` samples of the path coefficients are drawn
  from a multivariate normal distribution with the estimates as mean and
  their variance-covariance matrix; the standard error is the standard
  deviation of the effect in these samples, and the interval is given by
  its quantiles (percentile interval). Draws made beforehand can be
  passed as `theta`, so that several effects are computed from the same
  draws.

- `med_test_bootstrap()`:

  Nonparametric bootstrap: as the Monte-Carlo method, but based on the
  bootstrap draws of the model.

- `med_test_posterior()`:

  Posterior summary based on the posterior draws of a Bayesian model:
  the posterior mean and standard deviation of the effect, the posterior
  probabilities of a positive (`pvpos`) and a negative (`pvneg`) effect,
  the evidence ratios for a positive (`ERpos`) and a negative (`ERneg`)
  effect, and an equal-tailed or highest density (`hdi = TRUE`) credible
  interval. `pval` is the smaller of `pvpos` and `pvneg`.

For all frequentist methods, `coef` is the estimate of the effect,
`zval` is `coef / se` and `pval` the two-sided p-value of `zval` under
the standard normal distribution. The intervals of the Sobel and delta
methods are normal-theory intervals. For the Monte-Carlo and bootstrap
methods, `pval` is therefore a normal approximation, which can disagree
with the percentile interval when the distribution of the effect is
skewed (as for the product a \* b).
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) does
not use `pval` to decide whether an effect is significant, but whether
the interval at level `1 - p.threshold` excludes zero; for the Sobel and
delta methods, both rules give the same decision.

## User-defined methods

A test function receives

- `effect`:

  a
  [med_effect](https://ihrke.github.io/rmedsem/reference/med_effect.md)
  object: `effect$fun(theta)` returns the effect for a named vector of
  path coefficients, or for a matrix of draws with named columns;
  [`effect_gradient()`](https://ihrke.github.io/rmedsem/reference/med_effect.md)
  returns its gradient.

- `est`:

  a list with elements `coef`, `se` and `pvalue` (named numeric vectors
  of the path coefficients, named by their role, see
  [med_effect](https://ihrke.github.io/rmedsem/reference/med_effect.md)),
  `vcov` (their variance-covariance matrix) and `standardized`.

- `draws`:

  `NULL` or a matrix of draws of the path coefficients with named
  columns and `attr(, "type")` `"bootstrap"` or `"posterior"`, as
  returned by
  [`med_draws()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md).

- `level`:

  the level of the interval.

It returns a named numeric vector with (at least) elements `coef`, `se`,
`pval`, `lower` and `upper`, and optionally `zval` and further elements.
It is passed to
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) as
an element of a named list, e.g.
`inference = list("sobel", "delta", qb = my_test)`; see
[`vignette("extending", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/extending.md)
for an example.

A test function can describe itself with two optional attributes:
`framework`, `"frequentist"` (default) or `"bayesian"`, and `interval`,
a short description of its interval (e.g. `"normal"` or `"percentile"`;
the built-in methods use `"normal"`, `"percentile"`, `"equal-tailed"`
and `"HDI"`). If the primary method (argument `primary` of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)) is
Bayesian, the type of mediation is not classified; the printed output
notes which methods have percentile intervals.

By default, the last user-defined method is the primary method; it is
used for the Zhao, Lynch & Chen approach, the effect sizes and the total
and moderation effects. The interval at level `1 - p.threshold` decides
whether the indirect effect is significant.

## See also

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md),
[`med_effect()`](https://ihrke.github.io/rmedsem/reference/med_effect.md)

## Examples

``` r
est <- list(coef = c(a = 0.5, b = 0.4, c = 0.2),
            se = c(a = 0.05, b = 0.06, c = 0.07),
            vcov = diag(c(0.05, 0.06, 0.07)^2))
ind <- med_effects()$indirect
med_test_sobel(ind, est)
#>         coef           se         zval         pval        lower        upper 
#> 2.000000e-01 3.605551e-02 5.547002e+00 2.906095e-08 1.293325e-01 2.706675e-01 
med_test_delta(ind, est)
#>         coef           se         zval         pval        lower        upper 
#> 2.000000e-01 3.605551e-02 5.547002e+00 2.906095e-08 1.293325e-01 2.706675e-01 
set.seed(1)
med_test_montecarlo(ind, est, R = 1000)
#>         coef           se         zval         pval        lower        upper 
#> 2.000000e-01 3.712071e-02 5.387828e+00 7.131427e-08 1.283320e-01 2.724055e-01 
```
