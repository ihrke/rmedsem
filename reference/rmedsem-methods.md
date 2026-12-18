# Methods for rmedsem Objects

Print, summarize and extract the results of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md).

## Usage

``` r
# S3 method for class 'rmedsem'
summary(object, ...)

# S3 method for class 'summary.rmedsem'
print(x, digits = 3, ...)

# S3 method for class 'rmedsem'
coef(object, method = NULL, ...)

# S3 method for class 'rmedsem'
confint(object, parm, level = NULL, method = NULL, ...)

# S3 method for class 'rmedsem'
nobs(object, ...)

# S3 method for class 'rmedsem'
as.data.frame(x, ...)

# S3 method for class 'rmedsem'
print(x, digits = 3, indent = 3, ci_moderation = FALSE, ...)
```

## Arguments

- object:

  an `rmedsem` object

- ...:

  additional arguments (currently unused)

- x:

  an `rmedsem` object; for `print.summary.rmedsem()` a `summary.rmedsem`
  object

- digits:

  an integer, the number of decimal places to print

- method:

  estimation method for the indirect effect, one of `object$est.methods`
  (e.g., `"sobel"`, `"delta"`, `"montc"`, `"boot"` or `"bayes"`); the
  long names `"montecarlo"`, `"bootstrap"` and `"posterior"` are
  accepted, too. See section 'Extracting results' for the default

- parm:

  character vector; a subset of the names of `coef(object)`, e.g.
  `c("indirect", "direct", "total")`

- level:

  the confidence level. The intervals are computed by
  [`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
  (argument `ci.two.tailed`), so `level` can only be used to check that
  the stored intervals have the requested level.

- indent:

  an integer, the number of spaces to indent

- ci_moderation:

  a logical, whether to print confidence intervals for the moderation
  effects (moderated mediation only)

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly.

[`summary()`](https://rdrr.io/r/base/summary.html) returns an object of
class `summary.rmedsem`, a list with elements

- `package`, `vars`, `standardized`, `nobs`, `ci.level`:

  copied from `object`.

- `ci.type`:

  type of the intervals: `"CI"` or, for `blavaan` models fitted with
  `hdi = TRUE`, `"HDI"`.

- `p.threshold`:

  the p-value threshold (`NULL` if the type of mediation was not
  classified, e.g. for `blavaan` models).

- `effects`:

  a data frame with columns `effect` (`"indirect"`, `"direct"`,
  `"total"` and, for moderated mediation, the moderation effects, see
  section 'Extracting results'), `method`, `estimate`, `se`, `zval`,
  `pval`, `lower` and `upper`; `NA` where a quantity is not available.
  For Bayesian models, `se` is the posterior standard deviation, `pval`
  the posterior probability of the opposite sign, and the additional
  columns `pvpos` and `pvneg` are the posterior probabilities of a
  positive and a negative effect.

- `posterior`:

  whether the results are posterior summaries.

- `moderator`:

  the moderator, or `NULL`.

- `mediation`:

  a list with elements `bk` and `zlc` giving the type of mediation
  (`NULL` if the approach was not requested). `bk` is one of `"none"`,
  `"complete"`, `"partial"` or `"indeterminate"`; `zlc` is one of
  `"indirect-only"`, `"direct-only"`, `"no-effect"`, `"complementary"`,
  `"competitive"` or `"indeterminate"`. A type is indeterminate if a
  test needed for the decision is not available (e.g. a missing
  p-value).

- `indeterminate`:

  descriptions of the missing tests for indeterminate types.

- `zlc.method`:

  the estimation method used for the Zhao, Lynch & Chen approach.

- `effect.size`:

  a named numeric vector with the requested effect sizes (`RIT`, `RID`,
  `upsilon` (adjusted) and `upsilon.unadjusted`).

- `effect.size.problems`:

  a named character vector with an entry for each of `RIT` and `RID`
  that should not be interpreted (see
  [effect-sizes](https://ihrke.github.io/rmedsem/reference/effect-sizes.md)),
  describing the reason; empty if there is none.

- `effect.size.notes`:

  a named character vector with an entry for `RIT` if the size of the
  standardized total effect could not be checked; otherwise empty.

- `other.routes`:

  directed paths from X to Y other than X -\> Y and X -\> M -\> Y, which
  the total effect does not contain (at most 100).

- `xm.interaction`:

  names of the interaction terms of X and M on Y, which the effects
  ignore.

[`coef()`](https://rdrr.io/r/stats/coef.html) returns a named numeric
vector with elements `indirect`, `direct` and `total` and, for moderated
mediation, the moderation effects.

[`confint()`](https://rdrr.io/r/stats/confint.html) returns a matrix
with one row per effect and columns giving the lower and upper limits,
labelled by their probabilities (e.g., `"2.5 %"` and `"97.5 %"`) or, for
highest density intervals, `"lower"` and `"upper"`.

[`nobs()`](https://rdrr.io/r/stats/nobs.html) returns an integer.

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns a
data frame with one row per estimation method of the indirect effect
(and, for moderated mediation, one row per moderation effect) and
columns `package`, `effect`, `method` and the estimates stored for that
method (`coef`, `se`, `zval`, `pval`, `lower` and `upper`; `blavaan`
results additionally contain the posterior probabilities `pvpos` and
`pvneg` and the evidence ratios `ERpos` and `ERneg`).

## Printing and summarizing

[`print()`](https://rdrr.io/r/base/print.html) gives a detailed,
step-by-step description of the results: a table of the tests of the
indirect effect (one column per estimation method), the steps and
conclusions of the Baron and Kenny and/or Zhao, Lynch & Chen approaches,
and the effect sizes. For posterior summaries (`blavaan`), the table
reports posterior summaries instead; for moderated mediation, the
moderation effects are printed in addition.

[`summary()`](https://rdrr.io/r/base/summary.html) collects the same
results in compact form: a table of the indirect (for each estimation
method), direct and total effects, the type of mediation, and the effect
sizes.

## Extracting results

[`coef()`](https://rdrr.io/r/stats/coef.html) returns the estimated
indirect, direct and total effects,
[`confint()`](https://rdrr.io/r/stats/confint.html) their confidence
(or, for `blavaan` models, credible) intervals, and
[`nobs()`](https://rdrr.io/r/stats/nobs.html) the number of
observations.
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
the estimates of the indirect effect for all estimation methods. For
moderated mediation, all of them also contain the moderation effects
(`indirect.moderation`, IE(1) - IE(0); `indirect.slope`, if both a and b
are moderated; `direct.moderation`, if the direct path is moderated; and
`total.moderation`), tested with the method in `object$effect.method`.

The indirect effect is estimated with several methods (see
`object$est.methods`), which all give the same point estimate but
different standard errors and intervals. By default,
[`coef()`](https://rdrr.io/r/stats/coef.html) and
[`confint()`](https://rdrr.io/r/stats/confint.html) use the method that
also underlies the Zhao, Lynch & Chen approach (`object$zlc.method`,
argument `primary` of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)): by
default `"montc"` (Monte-Carlo) for `lavaan` and `modsem`, `"boot"`
(bootstrap) for `cSEM`, `plssem` and `lavaan` models fitted with
bootstrap, and `"bayes"` for `blavaan`.

## See also

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md),
[effect-sizes](https://ihrke.github.io/rmedsem/reference/effect-sizes.md),
[`plot.rmedsem()`](https://ihrke.github.io/rmedsem/reference/plot.rmedsem.md)

## Examples

``` r
mod.txt <- "
read ~ math
science ~ read + math
"
mod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
out <- rmedsem(mod, indep = "math", med = "read", dep = "science")

# detailed output
print(out)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.046          0.046          0.045
#> z-value                  5.501          5.446          5.519
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.161, 0.340] [0.160, 0.341] [0.163, 0.343]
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
#>          v(unadj) = 0.063, v(adj) = 0.061
#> 

# compact summary and its elements
s <- summary(out)
s
#> Mediation analysis: 'math' -> 'read' -> 'science'
#> Estimated with 'lavaan' (standardized), N = 200
#> 
#> Effects (95% CI):
#>                        Estimate Std. Err. z-value p-value Lower Upper
#> Indirect (Sobel)          0.251     0.046   5.501  <0.001 0.161 0.340
#> Indirect (Delta)          0.251     0.046   5.446  <0.001 0.160 0.341
#> Indirect (Monte-Carlo)    0.251     0.045   5.519  <0.001 0.163 0.343
#> Direct                    0.380     0.065   5.867  <0.001 0.253 0.507
#> Total                     0.631     0.039  16.323  <0.001 0.553 0.707
#> 
#> Type of mediation (significant: p < 0.05):
#>   Baron & Kenny (Iacobucci et al., 2007): partial mediation
#>   Zhao, Lynch & Chen: complementary (partial) mediation
#>     (indirect effect significant if the 95% CI of Monte-Carlo excludes 0)
#> 
#> Effect sizes:
#>   RIT = 0.397
#>   RID = 0.659
#>   Upsilon = 0.061
#>   Upsilon (unadj.) = 0.063
#> 
s$mediation
#> $bk
#> [1] "partial"
#> 
#> $zlc
#> [1] "complementary"
#> 
s$effects
#>     effect method  estimate         se      zval         pval     lower
#> 1 indirect  sobel 0.2506159 0.04556196  5.500552 3.786031e-08 0.1613161
#> 2 indirect  delta 0.2506159 0.04601847  5.445986 5.151917e-08 0.1604214
#> 3 indirect  montc 0.2506159 0.04540999  5.518961 3.410105e-08 0.1625280
#> 4   direct   <NA> 0.3801172 0.06478771  5.867119 4.434311e-09 0.2531357
#> 5    total   <NA> 0.6307332 0.03864051 16.323108 6.760455e-60 0.5530710
#>       upper
#> 1 0.3399157
#> 2 0.3408105
#> 3 0.3426738
#> 4 0.5070988
#> 5 0.7071550

# extract estimates
coef(out)
#>  indirect    direct     total 
#> 0.2506159 0.3801172 0.6307332 
confint(out)
#>              2.5 %    97.5 %
#> indirect 0.1625280 0.3426738
#> direct   0.2531357 0.5070988
#> total    0.5530710 0.7071550
confint(out, parm = "indirect", method = "sobel")
#>              2.5 %    97.5 %
#> indirect 0.1613161 0.3399157
nobs(out)
#> [1] 200
as.data.frame(out)
#>   package   effect method      coef         se     zval         pval     lower
#> 1  lavaan indirect  sobel 0.2506159 0.04556196 5.500552 3.786031e-08 0.1613161
#> 2  lavaan indirect  delta 0.2506159 0.04601847 5.445986 5.151917e-08 0.1604214
#> 3  lavaan indirect  montc 0.2506159 0.04540999 5.518961 3.410105e-08 0.1625280
#>       upper
#> 1 0.3399157
#> 2 0.3408105
#> 3 0.3426738
```
