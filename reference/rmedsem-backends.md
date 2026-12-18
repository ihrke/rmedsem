# Backends: Extractor Functions for Fitted Models

These functions are the developer interface of the package. They are
used by
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) and
are not needed to run an analysis.

## Usage

``` r
# S3 method for class 'cSEMResults'
med_check(mod, nbootstrap = 1000, seed = NULL, ...)

# S3 method for class 'cSEMResults'
med_structure(mod, ...)

# S3 method for class 'cSEMResults'
med_prepare(mod, nbootstrap = 1000, seed = NULL, ...)

# S3 method for class 'cSEMResults'
med_estimates(mod, paths, standardized = TRUE, ...)

# S3 method for class 'cSEMResults'
med_draws(mod, paths, standardized = TRUE, ...)

# S3 method for class 'cSEMResults'
med_nobs(mod)

# S3 method for class 'lavaan'
med_check(mod, ...)

# S3 method for class 'lavaan'
med_structure(mod, ...)

# S3 method for class 'lavaan'
med_estimates(mod, paths, standardized = TRUE, ...)

# S3 method for class 'lavaan'
med_draws(mod, paths, standardized = TRUE, ...)

# S3 method for class 'lavaan'
med_nobs(mod)

# S3 method for class 'blavaan'
med_check(mod, ...)

# S3 method for class 'blavaan'
med_structure(mod, ...)

# S3 method for class 'blavaan'
med_estimates(mod, paths, standardized = TRUE, ...)

# S3 method for class 'blavaan'
med_prepare(mod, ...)

# S3 method for class 'blavaan'
med_draws(mod, paths, standardized = TRUE, ...)

# S3 method for class 'modsem'
med_check(mod, ...)

# S3 method for class 'modsem'
med_structure(mod, ...)

# S3 method for class 'modsem'
med_estimates(mod, paths, standardized = TRUE, ...)

# S3 method for class 'modsem'
med_nobs(mod)

# S3 method for class 'PlsModel'
med_check(mod, ...)

# S3 method for class 'PlsMultilevelModel'
med_check(mod, ...)

# S3 method for class 'PlsModel'
med_structure(mod, ...)

# S3 method for class 'PlsModel'
med_estimates(mod, paths, standardized = TRUE, ...)

# S3 method for class 'PlsModel'
med_draws(mod, paths, standardized = TRUE, ...)

# S3 method for class 'PlsModel'
med_nobs(mod)

med_structure(mod, ...)

# Default S3 method
med_structure(mod, ...)

med_estimates(mod, paths, standardized = TRUE, ...)

# Default S3 method
med_estimates(mod, paths, standardized = TRUE, ...)

med_draws(mod, paths, standardized = TRUE, ...)

# Default S3 method
med_draws(mod, paths, standardized = TRUE, ...)

med_check(mod, ...)

# Default S3 method
med_check(mod, ...)

med_prepare(mod, ...)

# Default S3 method
med_prepare(mod, ...)

med_nobs(mod)

# Default S3 method
med_nobs(mod)
```

## Arguments

- mod:

  a fitted model

- nbootstrap:

  (`cSEMResults`) the number of bootstrap samples (default 1000)

- seed:

  (`cSEMResults`) `NULL` (default) or a non-negative integer, the seed
  for the bootstrap. If `NULL`, the seed is drawn from R's random number
  generator, so that results can be reproduced with
  [`set.seed()`](https://rdrr.io/r/base/Random.html).

- ...:

  further arguments passed from
  [`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)

- paths:

  a data frame with columns `lhs` and `rhs`, the regression paths
  (`lhs ~ rhs`) for which estimates or draws are requested

- standardized:

  a logical, whether standardized estimates are requested

## Value

See the sections above.

## Details

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
works with any fitted model for which the extractor generics below have
methods. These methods are the only code that is specific to an
estimation package; all effects, tests, classifications and effect sizes
are computed from their output. Methods are provided for `lavaan`,
`blavaan`, `cSEMResults` (cSEM), `PlsModel` (plssem) and `modsem`
objects. Support for another package is added by writing methods for its
model class; see
[`vignette("extending", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/extending.md)
for a complete example.

## Required methods

- `med_structure(mod, ...)`:

  A list with elements `package` (name of the estimation package, a
  string), `vars` (character vector with all variables in the model) and
  `paths` (a data frame with columns `lhs` and `rhs`, one row per
  regression path `lhs ~ rhs`, and optionally a logical column `free`,
  `FALSE` for paths fixed to a value, and a logical column `zero`,
  `TRUE` for paths fixed to zero, which are then not followed when the
  model is searched for other paths from X to Y). Optional elements are
  `ordered` (names of ordered categorical variables), `indicators` (a
  data frame with columns `lhs` and `rhs`, the paths from factors,
  `rhs`, to their indicators, `lhs`, which are followed in this search)
  and `product.scale` (names of terms with `:` whose coefficients are
  standardized with the standard deviation of the product). The result
  is used to check that the mediation paths exist and to resolve the
  names of interaction terms: an interaction of `X` and `W` may be
  called `X:W`, `W:X`, `XW` or `WX`. Standardized coefficients of terms
  with `:` must be standardized with SD(X) SD(W), unless they are in
  `product.scale`; for these and for the other names,
  [`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
  warns that the standard deviation of the product is used. Standardized
  coefficients of X, M and W must be those at a value of 0 of the
  variable they interact with, as for unstandardized coefficients.

- `med_estimates(mod, paths, standardized = TRUE, ...)`:

  The estimates of the regression paths in `paths` (a data frame with
  columns `lhs` and `rhs`). A list with elements

  `coef`

  :   a data frame with columns `lhs`, `rhs`, `est`, `se` and `pvalue`,
      one row per row of `paths`;

  `vcov`

  :   the variance-covariance matrix of the estimates, with rows and
      columns in the order of `paths`;

  `standardized`

  :   whether the estimates are standardized. A backend that can only
      provide standardized (or only unstandardized) estimates returns
      them regardless of the argument `standardized` and sets this flag
      accordingly.

  `prior`

  :   (optional, Bayesian backends) a list with element `beta`, the
      prior of the regression coefficients, which is printed.

## Optional methods

- `med_draws(mod, paths, standardized = TRUE, ...)`:

  Bootstrap or posterior draws of the regression paths in `paths`: a
  numeric matrix with one row per draw and one column per row of
  `paths`, with `attr(, "type")` set to `"bootstrap"` or `"posterior"`,
  and optionally `attr(, "requested")`, the number of requested
  bootstrap samples including failed ones (the rows are the usable
  samples), and `attr(, "inadmissible")`, the number of rows with
  inadmissible solutions. The default method returns `NULL` (no draws),
  and the indirect effect is then tested with the Monte-Carlo method.

- `med_check(mod, ...)`:

  Stops (or warns) for models that are not supported, e.g. multi-group
  or multilevel models or models that did not converge. The default does
  nothing.

- `med_prepare(mod, ...)`:

  Returns the model, possibly modified for the other extractors, e.g.
  re-estimated with bootstrap samples (as for `cSEMResults`, which uses
  the arguments `nbootstrap` and `seed`). The default returns `mod`
  unchanged.

- `med_nobs(mod)`:

  The number of observations. The default calls
  [`stats::nobs()`](https://rdrr.io/r/stats/nobs.html) and returns
  `NULL` if that fails.

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
calls `med_check()`, `med_structure()`, `med_prepare()`,
`med_estimates()` and `med_draws()` in this order. Arguments in `...` of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) are
passed on to all of them.

## See also

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md),
[rmedsem-inference](https://ihrke.github.io/rmedsem/reference/rmedsem-inference.md)
for tests of the effects

## Examples

``` r
mod <- lavaan::sem("read ~ math\nscience ~ read + math",
                   data = rmedsem::hsbdemo)
str(med_structure(mod))
#> List of 6
#>  $ package      : chr "lavaan"
#>  $ vars         : chr [1:3] "read" "science" "math"
#>  $ paths        :'data.frame':   3 obs. of  4 variables:
#>   ..$ lhs : chr [1:3] "read" "science" "science"
#>   ..$ rhs : chr [1:3] "math" "read" "math"
#>   ..$ free: logi [1:3] TRUE TRUE TRUE
#>   ..$ zero: logi [1:3] FALSE FALSE FALSE
#>  $ indicators   :'data.frame':   0 obs. of  2 variables:
#>   ..$ lhs: chr(0) 
#>   ..$ rhs: chr(0) 
#>  $ ordered      : chr(0) 
#>  $ product.scale: NULL
paths <- data.frame(lhs = c("read", "science"), rhs = c("math", "read"))
med_estimates(mod, paths)
#> $coef
#>       lhs  rhs       est         se       pvalue
#> 1    read math 0.6622801 0.03507404 0.000000e+00
#> 2 science read 0.3784138 0.06581191 8.928124e-09
#> 
#> $vcov
#>              [,1]         [,2]
#> [1,] 1.230189e-03 8.340938e-05
#> [2,] 8.340938e-05 4.331208e-03
#> 
#> $standardized
#> [1] TRUE
#> 
med_draws(mod, paths)  # NULL: no bootstrap
#> NULL
med_nobs(mod)
#> [1] 200
```
