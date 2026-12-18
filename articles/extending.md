# Adding a backend and an inference method

``` r

library(rmedsem)
```

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
separates the code that depends on the estimation package from the
statistical computations. It is organized in three layers:

1.  **Extractors** (see
    [`?"rmedsem-backends"`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md))
    are S3 generics with methods for each supported model class. They
    return the regression paths of the model, the estimates of the paths
    with their variance-covariance matrix, and, if available, bootstrap
    or posterior draws. This is the only code that is specific to an
    estimation package.
2.  **Effects and tests** (see
    [`?med_effect`](https://ihrke.github.io/rmedsem/reference/med_effect.md)
    and
    [`?"rmedsem-inference"`](https://ihrke.github.io/rmedsem/reference/rmedsem-inference.md)).
    The indirect, direct and total effects and the index of moderated
    mediation are functions of the path coefficients. Each test (Sobel,
    delta, Monte-Carlo, bootstrap, posterior) is a function with the
    common signature `f(effect, est, draws, level, ...)`.
3.  **Classification and output**. The type of mediation (Baron & Kenny;
    Zhao, Lynch & Chen), the effect sizes and all methods for the result
    ([`print()`](https://rdrr.io/r/base/print.html),
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`coef()`](https://rdrr.io/r/stats/coef.html),
    [`confint()`](https://rdrr.io/r/stats/confint.html),
    [`plot()`](https://rdrr.io/r/graphics/plot.default.html), …) work on
    the single result class `rmedsem`.

A new estimation package therefore needs only extractor methods, and a
new test needs only one function. This vignette shows both, with a toy
backend for mediation models estimated with two linear regressions
([`lm()`](https://rdrr.io/r/stats/lm.html)).

## A toy backend

The model object stores the data and the two regression formulas M ~ X
and Y ~ X + M:

``` r

lm_mediation <- function(data, x, m, y) {
  structure(list(data = data[, c(x, m, y)],
                 formulas = list(reformulate(x, m), reformulate(c(x, m), y))),
            class = "lm_mediation")
}

fit <- lm_mediation(hsbdemo, x = "math", m = "read", y = "science")
```

### Required extractors

Two methods are required.
[`med_structure()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md)
returns the name of the package, all variables, and all regression paths
as a data frame with columns `lhs` and `rhs` (`lhs ~ rhs`).
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) uses
it to check that the paths X -\> M, M -\> Y and X -\> Y exist.

``` r

med_structure.lm_mediation <- function(mod, ...) {
  paths <- do.call(rbind, lapply(mod$formulas, function(f)
    data.frame(lhs = all.vars(f)[1], rhs = all.vars(f)[-1])))
  list(package = "stats (lm)", vars = unique(c(paths$lhs, paths$rhs)),
       paths = paths)
}
```

[`med_estimates()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md)
returns, for the requested `paths`, a data frame `coef` with columns
`lhs`, `rhs`, `est`, `se` and `pvalue`, and the variance-covariance
matrix `vcov` of the estimates. Standardized coefficients are obtained
by fitting the regressions to the standardized data. We set the
covariance of coefficients from different regressions to zero. This is
not a consequence of estimating them separately, but an assumption of
the model: the error terms of the two equations are uncorrelated.

``` r

med_estimates.lm_mediation <- function(mod, paths, standardized = TRUE, ...) {
  data <- if (standardized) as.data.frame(scale(mod$data)) else mod$data
  fits <- lapply(mod$formulas, lm, data = data)
  # the regression in which each path is estimated
  eq <- match(paths$lhs, vapply(mod$formulas, \(f) all.vars(f)[1], ""))
  coef <- do.call(rbind, lapply(seq_len(nrow(paths)), function(i) {
    tab <- summary(fits[[eq[i]]])$coefficients
    data.frame(lhs = paths$lhs[i], rhs = paths$rhs[i],
               est = tab[paths$rhs[i], "Estimate"],
               se = tab[paths$rhs[i], "Std. Error"],
               pvalue = tab[paths$rhs[i], "Pr(>|t|)"])
  }))
  V <- matrix(0, nrow(paths), nrow(paths))
  for (i in seq_len(nrow(paths)))
    for (j in seq_len(nrow(paths)))
      if (eq[i] == eq[j])
        V[i, j] <- vcov(fits[[eq[i]]])[paths$rhs[i], paths$rhs[j]]
  list(coef = coef, vcov = V, standardized = standardized)
}
```

The methods must be registered, so that
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
finds them. In a package, this is done in the `NAMESPACE` file with
`S3method(med_structure, lm_mediation)` (with roxygen2: `@export`). In a
script, [`.S3method()`](https://rdrr.io/r/base/S3method.html) registers
them:

``` r

.S3method("med_structure", "lm_mediation", med_structure.lm_mediation)
.S3method("med_estimates", "lm_mediation", med_estimates.lm_mediation)
```

This is all
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
needs. As the model provides no draws, the indirect effect is tested
with the Sobel, delta and Monte-Carlo methods:

``` r

set.seed(1)
out <- rmedsem(fit, indep = "math", med = "read", dep = "science")
out
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'stats (lm)'
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.050          0.050          0.049
#> z-value                  5.037          5.037          5.088
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.153, 0.348] [0.153, 0.348] [0.156, 0.352]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'math' -> 'read' (X -> M) with B=0.662 and p<0.001
#>    STEP 2 - 'read' -> 'science' (M -> Y) with B=0.378 and p<0.001
#>    STEP 3 - 'math' -> 'science' (X -> Y) with B=0.380 and p<0.001
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'math' -> 'science' (X -> Y) with B=0.380 and p<0.001
#>             As the Monte-Carlo test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.251/0.631) = 0.397
#>          Meaning that about 40% of the effect of 'math'
#>          on 'science' is mediated by 'read'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.251/0.380) = 0.659
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.060
```

All methods for the results work as for the built-in backends:

``` r

summary(out)
#> Mediation analysis: 'math' -> 'read' -> 'science'
#> Estimated with 'stats (lm)' (standardized)
#> 
#> Effects (95% CI):
#>                        Estimate Std. Err. z-value p-value Lower Upper
#> Indirect (Sobel)          0.251     0.050   5.037  <0.001 0.153 0.348
#> Indirect (Delta)          0.251     0.050   5.037  <0.001 0.153 0.348
#> Indirect (Monte-Carlo)    0.251     0.049   5.088  <0.001 0.156 0.352
#> Direct                    0.380     0.069   5.534  <0.001 0.245 0.515
#> Total                     0.631     0.056  11.192  <0.001 0.518 0.741
#> 
#> Type of mediation (significant: p < 0.05):
#>   Baron & Kenny (Iacobucci et al., 2007): partial mediation
#>   Zhao, Lynch & Chen: complementary (partial) mediation
#>     (indirect effect significant if the 95% CI of Monte-Carlo excludes 0)
#> 
#> Effect sizes:
#>   RIT = 0.397
#>   RID = 0.659
#>   Upsilon = 0.060
#>   Upsilon (unadj.) = 0.063
confint(out)
#>              2.5 %    97.5 %
#> indirect 0.1558695 0.3523009
#> direct   0.2454905 0.5147439
#> total    0.5182935 0.7412581
```

The point estimates agree with those of the same model estimated with
**lavaan**. This does not hold for the standard errors of standardized
estimates: our toy backend treats the standard deviations of the
variables as known, while **lavaan** takes into account that they are
estimated.

``` r

mod <- lavaan::sem("read ~ math\nscience ~ read + math", data = hsbdemo)
set.seed(1)
out.lavaan <- rmedsem(mod, indep = "math", med = "read", dep = "science")
coef(out.lavaan)
#>  indirect    direct     total 
#> 0.2506159 0.3801172 0.6307332
coef(out)
#>  indirect    direct     total 
#> 0.2506159 0.3801172 0.6307332
c(lavaan = out.lavaan$delta[["se"]], lm = out$delta[["se"]])
#>     lavaan         lm 
#> 0.04601847 0.04975367
```

### Optional extractors

[`med_nobs()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md)
returns the number of observations (used by
[`nobs()`](https://rdrr.io/r/stats/nobs.html) and in the summary). Its
default calls [`stats::nobs()`](https://rdrr.io/r/stats/nobs.html),
which does not work for our class:

``` r

med_nobs.lm_mediation <- function(mod) nrow(mod$data)
.S3method("med_nobs", "lm_mediation", med_nobs.lm_mediation)
```

[`med_draws()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md)
returns bootstrap or posterior draws of the paths: a matrix with one row
per draw and one column per path, with attribute `type` set to
`"bootstrap"` or `"posterior"`. Here, we draw nonparametric bootstrap
samples of the data and re-estimate the paths:

``` r

med_draws.lm_mediation <- function(mod, paths, standardized = TRUE,
                                   nboot = 500, ...) {
  draws <- t(replicate(nboot, {
    boot <- mod
    boot$data <- mod$data[sample(nrow(mod$data), replace = TRUE), ]
    med_estimates(boot, paths, standardized)$coef$est
  }))
  attr(draws, "type") <- "bootstrap"
  draws
}
.S3method("med_draws", "lm_mediation", med_draws.lm_mediation)
```

If a model provides bootstrap draws,
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) uses
the bootstrap test instead of the Monte-Carlo test by default.
Additional arguments of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md),
here `nboot`, are passed on to the extractors:

``` r

set.seed(1)
rmedsem(fit, indep = "math", med = "read", dep = "science", nboot = 200,
        approach = "zlc", effect.size = NULL)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'stats (lm)' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.050          0.050          0.051
#> z-value                  5.037          5.037          4.895
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.153, 0.348] [0.153, 0.348] [0.156, 0.345]
#> Samples: bootstrap 200
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'math' -> 'science' (X -> Y) with B=0.380 and p<0.001
#>             As the Bootstrap test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
```

Further optional extractors are
[`med_check()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md),
which stops for models that are not supported, and
[`med_prepare()`](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md),
which can modify the model before the estimates are extracted (the
`cSEM` backend uses it to bootstrap the model once).

## A new inference method

A test function receives the effect to test (e.g., the indirect effect a
\* b), the estimates of the path coefficients and, if available, their
draws. It returns a named vector with (at least) the elements `coef`,
`se`, `pval`, `lower` and `upper`. `effect$fun()` evaluates the effect
for a named vector of path coefficients or for a matrix of draws.

As an example, we implement a quasi-Bayesian Monte-Carlo test (as, e.g.,
in the **mediation** package): the path coefficients are drawn from
their approximate sampling distribution, and the effect is summarized
like a posterior distribution. The p-value is twice the smaller of the
proportions of draws above and below zero.

``` r

med_test_qb <- function(effect, est, draws, level, R = 5000, ...) {
  theta <- mvtnorm::rmvnorm(R, mean = est$coef, sigma = est$vcov)
  colnames(theta) <- names(est$coef)
  samples <- effect$fun(theta)
  ci <- quantile(samples, c((1 - level) / 2, 1 - (1 - level) / 2))
  c(coef = mean(samples), se = sd(samples),
    pval = min(1, 2 * min(mean(samples > 0), mean(samples < 0))),
    lower = ci[[1]], upper = ci[[2]])
}
attr(med_test_qb, "interval") <- "percentile"
```

The optional attribute `interval` describes the interval of the test;
the printed output notes which methods have percentile intervals. A
second attribute, `framework` (`"frequentist"` by default, or
`"bayesian"`), marks posterior summaries, for which the type of
mediation is not classified.

The test is passed to
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) as a
named element of the list `inference`, together with built-in methods.
It works for every backend. By default, the last user-defined method is
the primary method: it is used for the Zhao, Lynch & Chen approach, the
effect sizes and the total effect. The argument `primary` selects
another method, e.g. `primary = "delta"`.

``` r

set.seed(1)
out_qb <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                  inference = list("sobel", "delta", qb = med_test_qb))
out_qb
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta             qb
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.046          0.046          0.045
#> z-value                  5.501          5.446               
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.161, 0.340] [0.160, 0.341] [0.161, 0.342]
#> Note: for qb, the CI is a percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'math' -> 'read' (X -> M) with B=0.662 and p<0.001
#>    STEP 2 - 'read' -> 'science' (M -> Y) with B=0.378 and p<0.001
#>    STEP 3 - 'math' -> 'science' (X -> Y) with B=0.380 and p<0.001
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: qb, significant if its 95% CI excludes 0; direct
#> effect significant if p < 0.05
#>    STEP 1 - 'math' -> 'science' (X -> Y) with B=0.380 and p<0.001
#>             As the qb test above and STEP 1 are significant and the indirect
#>             and direct effects point in the same direction, the mediation is
#>             classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.251/0.631) = 0.397
#>          Meaning that about 40% of the effect of 'math'
#>          on 'science' is mediated by 'read'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.251/0.380) = 0.659
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.061
```

The same test with the toy backend:

``` r

set.seed(1)
as.data.frame(rmedsem(fit, indep = "math", med = "read", dep = "science",
                      inference = list("sobel", "delta", qb = med_test_qb)))
#>      package   effect method      coef         se     zval        pval
#> 1 stats (lm) indirect  sobel 0.2506159 0.04975367 5.037134 4.72554e-07
#> 2 stats (lm) indirect  delta 0.2506159 0.04975367 5.037134 4.72554e-07
#> 3 stats (lm) indirect     qb 0.2513029 0.04998022       NA 0.00000e+00
#>       lower     upper
#> 1 0.1531005 0.3481313
#> 2 0.1531005 0.3481313
#> 3 0.1551398 0.3537118
```
