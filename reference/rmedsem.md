# Mediation Analysis for Structural Equation Models

Tests the indirect effect of an independent variable X on a dependent
variable Y through a mediator M in a fitted structural equation model
(SEM), and determines the type of mediation with the approaches of Baron
and Kenny (1986), as adapted for SEM by Iacobucci et al. (2007), and of
Zhao, Lynch & Chen (2010).

## Usage

``` r
rmedsem(
  mod,
  indep,
  med,
  dep,
  approach = c("bk", "zlc"),
  p.threshold = 0.05,
  effect.size = c("RIT", "RID", "upsilon"),
  standardized = NULL,
  mcreps = 5000,
  ci.two.tailed = 0.95,
  moderator = NULL,
  inference = NULL,
  primary = NULL,
  hdi = FALSE,
  seed = NULL,
  ...
)
```

## Arguments

- mod:

  a fitted SEM of class `lavaan`, `cSEMResults`, `blavaan`, `modsem` or
  `PlsModel` (plssem), see section 'Supported models'

- indep, med, dep:

  strings, the names of the independent variable (X), the mediator (M)
  and the dependent variable (Y). `indep` can be an interaction term
  such as `"W:X"` (mediated moderation).

- approach:

  approach(es) to determine the type of mediation: `"bk"` (Baron and
  Kenny, as adapted by Iacobucci et al.), `"zlc"` (Zhao, Lynch & Chen),
  or both (default; only `"zlc"` if `inference` does not contain the
  Sobel test). Ignored for Bayesian models.

- p.threshold:

  the significance threshold (default 0.05). A path is significant if
  its p-value is smaller, the indirect effect if its interval at level
  `1 - p.threshold` excludes zero.

- effect.size:

  the effect sizes to compute, one or more of `"RIT"`, `"RID"` and
  `"upsilon"`, see
  [effect-sizes](https://ihrke.github.io/rmedsem/reference/effect-sizes.md)

- standardized:

  a logical, whether to use standardized coefficients. The default
  (`NULL`) is `TRUE` without and `FALSE` with a `moderator`. `cSEM`,
  `plssem` and `blavaan` results are always standardized.

- mcreps:

  the number of Monte-Carlo samples (default 5000)

- ci.two.tailed:

  the level of all confidence (or credible) intervals (default 0.95)

- moderator:

  `NULL` (default) or a string, the name of the moderator W, see section
  'Moderated mediation'

- inference:

  `NULL` (default) or the methods to test the indirect effect: a
  character vector with one or more of `"sobel"`, `"delta"`, `"montc"`,
  `"boot"` and `"bayes"`, or a list that can also contain named
  user-defined test functions, see
  [rmedsem-inference](https://ihrke.github.io/rmedsem/reference/rmedsem-inference.md).
  The default depends on the model, see section 'Supported models'.

- primary:

  `NULL` (default) or the name of the method in `inference` that is used
  for the Zhao, Lynch & Chen approach, the effect sizes, and the total
  and moderation effects (these are tested with the delta method if it
  is `"sobel"`). The default is the last user-defined method, otherwise
  the first of `"bayes"`, `"boot"`, `"montc"`, `"delta"` and `"sobel"`.

- hdi:

  a logical, whether to use highest density instead of equal-tailed
  credible intervals for Bayesian models (requires HDInterval)

- seed:

  `NULL` (default) or an integer, the seed for the simulations done by
  `rmedsem()` (Monte-Carlo samples, bootstrap of `cSEM` models). The
  bootstrap or posterior samples of other packages are drawn when the
  model is fitted and need a seed there.

- ...:

  further arguments passed to the extractor functions, e.g. `nbootstrap`
  for `cSEMResults` (see
  [rmedsem-backends](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md))

## Value

An object of class `rmedsem`. Use the functions in
[rmedsem-methods](https://ihrke.github.io/rmedsem/reference/rmedsem-methods.md),
[effect-sizes](https://ihrke.github.io/rmedsem/reference/effect-sizes.md)
and
[`plot.rmedsem()`](https://ihrke.github.io/rmedsem/reference/plot.rmedsem.md)
to print, summarize, extract and plot the results. The object is a list
with elements

- `package`, `nobs`, `standardized`, `vars`:

  the estimating package, the number of observations, whether the
  coefficients are standardized, and the names `indep`, `med` and `dep`.

- `ci.level`, `ci.type`:

  level and type (`"CI"` or `"HDI"`) of the intervals.

- `est.methods`:

  names of the methods used to test the indirect effect. The result of
  each method is an element with this name: a numeric vector with
  elements `coef`, `se`, `zval`, `pval`, `lower` and `upper` (and
  `pvpos`, `pvneg`, `ERpos` and `ERneg` for `"bayes"`).

- `zlc.method`, `effect.method`:

  the primary method, and the method used for the total and moderation
  effects.

- `intervals`, `significant`:

  for each method, the type of its interval, and whether the indirect
  effect is significant (`NULL` for Bayesian models).

- `direct.effect`, `total.effect`:

  numeric vectors with elements `coef`, `se`, `zval`, `pval`, `lower`
  and `upper` (for Bayesian models without `zval`, and `total.effect`
  has `pvpos` and `pvneg` instead of `pval`).

- `other.routes`:

  directed paths from X to Y other than X -\> Y and X -\> M -\> Y. If
  there are any, `total.effect` contains only the mediator M, and RIT is
  not interpreted. At most 100 are listed.

- `xm.interaction`:

  names of the interaction terms of X and M on Y. The effects ignore
  them, and RIT is not interpreted.

- `med.approach`, `med.data`, `classification`:

  the approaches, the coefficients and p-values of the paths (`moi`: X
  -\> M, `dom`: M -\> Y, `doi`: X -\> Y) with the threshold
  `sig_thresh`, and the type of mediation for each approach
  (`"indeterminate"` if a test is not available).

- `effect.size`:

  list with the effect sizes.

- `moderation`:

  (with a moderator) list with the interaction paths (`coefs`) and the
  moderation of the indirect (`indirect.effect`, `indirect.slope`) and
  total effect (`total.effect`).

- `posterior`, `prior`, `ndraws`:

  whether the model is Bayesian, its priors, and the number of posterior
  draws.

- `mcreps`, `nboot`, `nboot.requested`, `nboot.inadmissible`, `seed`:

  numbers of Monte-Carlo and of usable, requested and inadmissible
  bootstrap samples, and the seed, if used.

## Details

The model must contain the regression paths X -\> M (a), M -\> Y (b) and
X -\> Y (c). The indirect effect is a \* b, the direct effect c and the
total effect a \* b + c. See
[`vignette("rmedsem", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/rmedsem.md)
for an introduction and
[`vignette("technical_details", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/technical_details.md)
for the tests, decision rules and effect sizes.

## Supported models

M and Y must be continuous (observed or latent); X can be continuous or
binary. For an ordered M or Y in lavaan or blavaan, the paths are
effects on its latent response variable, and a warning is given.
Multi-group and multilevel models are not supported. The indirect effect
is tested with the Sobel and delta methods (not for Bayesian models)
and, by default, with

- `lavaan`:

  the Monte-Carlo method or, for models fitted with `se = "bootstrap"`,
  the bootstrap samples of lavaan.

- `modsem`:

  the Monte-Carlo method.

- `cSEMResults`:

  the bootstrap. `rmedsem()` draws `nbootstrap` samples (default 1000);
  samples that are already in the model are not used. Only first-order
  models are supported.

- `PlsModel`:

  the bootstrap samples of the model, which must be fitted with
  `bootstrap = TRUE`. For MC-PLS models with delta-method standard
  errors (e.g. interaction models with ordinal indicators), the
  Monte-Carlo method is used, because these samples do not refer to the
  corrected estimates.

- `blavaan`:

  the standardized posterior draws. The type of mediation is not
  classified.

Further packages can be added, see
[rmedsem-backends](https://ihrke.github.io/rmedsem/reference/rmedsem-backends.md).

## Moderated mediation

With a `moderator` W, the model must contain an interaction of W with X
(X -\> M) and/or with M (M -\> Y). The term can be named `X:W`, `W:X`
(in cSEM: `X.W`, `W.X`), or `XW` or `WX` (e.g. a product-indicator
latent variable). A variable `XW` is recognized by its name only, and a
message says that it is used as the product.

The indirect, direct and total effects are those at W = 0, which is the
mean of latent and of centered observed moderators. This also holds for
standardized effects and effect sizes;
[`lavaan::standardizedSolution()`](https://rdrr.io/pkg/lavaan/man/standardizedSolution.html),
in contrast, gives the effects of X and M at the mean of W if the model
has a term `X:W` or `M:W`. For the effects at another value of W,
subtract this value from W and fit the model again. The moderation
effects are their changes if W increases from 0 to 1. If only a or only
b is moderated, the change of the indirect effect is the index of
moderated mediation (Hayes, 2015); if both are, its slope at W = 0 is
reported in addition (see
[med_effect](https://ihrke.github.io/rmedsem/reference/med_effect.md)
for the formulas).

Standardized moderation effects are changes per standard deviation of W
only if the interaction is a term `X:W` of the model. A product that is
a variable of its own is standardized with its own standard deviation,
and a warning is given. The same applies if `indep` is an interaction
(mediated moderation).

## References

Hayes, A. F. (2015). An index and test of linear moderated mediation.
*Multivariate Behavioral Research*, 50(1), 1–22.
[doi:10.1080/00273171.2014.962683](https://doi.org/10.1080/00273171.2014.962683)

Baron, R. M., & Kenny, D. A. (1986). The moderator-mediator variable
distinction in social psychological research: Conceptual, strategic, and
statistical considerations. *Journal of Personality and Social
Psychology*, 51(6), 1173–1182.
[doi:10.1037/0022-3514.51.6.1173](https://doi.org/10.1037/0022-3514.51.6.1173)

Iacobucci, D., Saldanha, N., & Deng, X. (2007). A meditation on
mediation: Evidence that structural equations models perform better than
regressions. *Journal of Consumer Psychology*, 17(2), 139–153.
[doi:10.1016/S1057-7408(07)70020-7](https://doi.org/10.1016/S1057-7408%2807%2970020-7)

Lachowicz, M. J., Preacher, K. J., & Kelley, K. (2018). A novel measure
of effect size for mediation analysis. *Psychological Methods*, 23(2),
244–261. [doi:10.1037/met0000165](https://doi.org/10.1037/met0000165)

Zhao, X., Lynch, J. G., & Chen, Q. (2010). Reconsidering Baron and
Kenny: Myths and truths about mediation analysis. *Journal of Consumer
Research*, 37(2), 197–206.
[doi:10.1086/651257](https://doi.org/10.1086/651257)

## Examples

``` r
## lavaan: observed variables
mod.txt <- "
read ~ math
science ~ read + math
"
mod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
out <- rmedsem(mod, indep = "math", med = "read", dep = "science")
out
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.046          0.046          0.046
#> z-value                  5.501          5.446          5.397
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.161, 0.340] [0.160, 0.341] [0.162, 0.341]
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

# Zhao, Lynch & Chen approach only, unstandardized coefficients
rmedsem(mod, indep = "math", med = "read", dep = "science",
        approach = "zlc", standardized = FALSE, mcreps = 5000)
#> Significance testing of indirect effect (unstandardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.265          0.265          0.265
#> Std. Err.                0.052          0.052          0.052
#> z-value                  5.073          5.073          5.065
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.163, 0.367] [0.163, 0.367] [0.166, 0.372]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'math' -> 'science' (X -> Y) with B=0.402 and p<0.001
#>             As the Monte-Carlo test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.265/0.667) = 0.397
#>          Meaning that about 40% of the effect of 'math'
#>          on 'science' is mediated by 'read'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.265/0.402) = 0.659
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.061
#> 

# only the delta and Monte-Carlo methods
rmedsem(mod, indep = "math", med = "read", dep = "science",
        approach = "zlc", inference = c("delta", "montc"))
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Delta    Monte-Carlo
#> Indirect effect          0.251          0.251
#> Std. Err.                0.046          0.046
#> z-value                  5.446          5.410
#> p-value                 <0.001         <0.001
#> 95% CI          [0.160, 0.341] [0.159, 0.343]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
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

# \donttest{
## lavaan with bootstrap standard errors
bmod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo, se = "bootstrap",
                    bootstrap = 200, iseed = 1)
#> Warning: lavaan->lav_model_nvcov_bootstrap():  
#>    1 bootstrap runs failed or did not converge.
rmedsem(bmod, indep = "math", med = "read", dep = "science")
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.053          0.050          0.050
#> z-value                  4.754          5.048          4.987
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.147, 0.354] [0.153, 0.348] [0.156, 0.341]
#> Samples: bootstrap 199 (of 200 requested)
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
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
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'math' -> 'science' (X -> Y) with B=0.380 and p<0.001
#>             As the Bootstrap test above and STEP 1 are significant and the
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
#> 

## cSEM
if (requireNamespace("cSEM", quietly = TRUE)) {
  model <- "
    OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst  ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "
  mod <- cSEM::csem(rmedsem::mchoice, model)
  # small number of bootstrap samples to keep the example fast
  rmedsem(mod, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
          nbootstrap = 200)
}
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'cSEM' (N = 1067)
#> Mediation effect: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.316          0.316          0.316
#> Std. Err.                0.031          0.032          0.032
#> z-value                 10.293          9.968          9.882
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.256, 0.376] [0.254, 0.378] [0.261, 0.379]
#> Samples: bootstrap 200
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnLook' -> 'SelfEst' (X -> M) with B=0.578 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.546 and p<0.001
#>    STEP 3 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.088 and p=0.049
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.088 and p=0.049
#>             As the Bootstrap test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.316/0.404) = 0.781
#>          Meaning that about 78% of the effect of 'OwnLook'
#>          on 'MentWell' is mediated by 'SelfEst'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.316/0.088) = 3.570
#>          That is, the mediated effect is about 3.6 times as
#>          large as the direct effect of 'OwnLook' on 'MentWell'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.100, v(adj) = 0.099
#> 

## modsem: mediated moderation and moderated mediation
if (requireNamespace("modsem", quietly = TRUE)) {
  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    smv =~ smv_kind + smv_caring + smv_understanding +
      smv_make_laughh + smv_funny + smv_sociable
    SelfEst ~ OwnLook + smv + smv:OwnLook
    MentWell ~ OwnLook + SelfEst + smv + smv:OwnLook
  "
  # "dblcent" is fast; "lms" needs no product indicators but is slower
  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "dblcent")

  # mediated moderation
  rmedsem(est, indep = "smv:OwnLook", med = "SelfEst", dep = "MentWell",
          standardized = FALSE)

  # moderated mediation
  rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
          moderator = "smv")
}
#> Because of the name(s), 'smvOwnLook' is used as the product 'smv:OwnLook'.
#> Because of the name(s), 'smvOwnLook' is used as the product 'OwnLook:smv'.
#> Significance testing of indirect effect (unstandardized)
#> Model estimated with package 'modsem' (N = 1067)
#> Mediation effect: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> Moderator: 'smv' (indirect, direct and total effects at smv = 0)
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.243          0.243          0.243
#> Std. Err.                0.031          0.031          0.030
#> z-value                  7.845          7.961          7.985
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.182, 0.304] [0.183, 0.303] [0.186, 0.305]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnLook' -> 'SelfEst' (X -> M) with B=0.528 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.461 and p<0.001
#>    STEP 3 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.012 and p=0.782
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.012 and p=0.782
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.243/0.255) = 0.953
#>          Meaning that about 95% of the effect of 'OwnLook'
#>          on 'MentWell' is mediated by 'SelfEst'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.012 is not significant, p = 0.782
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.070, v(adj) = 0.070
#> 
#> 
#> Moderation by 'smv': changes of the effects from smv = 0 to 1
#> 
#> Direct moderation effects
#>    OwnLook -> SelfEst             | smv: B = -0.293, se = 0.081, p < 0.001
#>    OwnLook -> MentWell            | smv: B = -0.004, se = 0.071, p = 0.956
#> 
#> Indirect moderation effect, IE(1) - IE(0)
#>    OwnLook -> SelfEst -> MentWell | smv: B = -0.135, se = 0.040, p < 0.001
#> 
#> Total moderation effect
#>    OwnLook -> MentWell            | smv: B = -0.139, se = 0.074, p = 0.062
#> 

## plssem (PLS-SEM)
if (requireNamespace("plssem", quietly = TRUE)) {
  model <- "
    OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst  ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "
  # small number of bootstrap samples to keep the example fast
  fit <- plssem::pls(model, rmedsem::mchoice, bootstrap = TRUE,
                     boot.R = 200, boot.iseed = 1)
  rmedsem(fit, indep = "OwnLook", med = "SelfEst", dep = "MentWell")
}
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'plssem' (N = 1067)
#> Mediation effect: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.316          0.316          0.316
#> Std. Err.                0.031          0.032          0.032
#> z-value                 10.152          9.915          9.828
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.255, 0.377] [0.253, 0.378] [0.261, 0.388]
#> Samples: bootstrap 200
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnLook' -> 'SelfEst' (X -> M) with B=0.578 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.546 and p<0.001
#>    STEP 3 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.088 and p=0.031
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.088 and p=0.031
#>             As the Bootstrap test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.316/0.404) = 0.781
#>          Meaning that about 78% of the effect of 'OwnLook'
#>          on 'MentWell' is mediated by 'SelfEst'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.316/0.088) = 3.570
#>          That is, the mediated effect is about 3.6 times as
#>          large as the direct effect of 'OwnLook' on 'MentWell'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.100, v(adj) = 0.099
#> 

## blavaan
if (requireNamespace("blavaan", quietly = TRUE)) {
  # blavaan's fitting functions need the package to be attached
  library(blavaan)
  # short single chain to keep the example fast; use more chains and
  # iterations in practice
  bmod <- bsem(mod.txt, data = rmedsem::hsbdemo, n.chains = 1,
               burnin = 500, sample = 500, seed = 1,
               bcontrol = list(refresh = 0))
  rmedsem(bmod, indep = "math", med = "read", dep = "science")

  # highest density intervals instead of equal-tailed intervals
  if (requireNamespace("HDInterval", quietly = TRUE))
    rmedsem(bmod, indep = "math", med = "read", dep = "science", hdi = TRUE)
}
#> Loading required package: Rcpp
#> This is blavaan 0.6-1
#> On multicore systems, we suggest use of future::plan("multicore") or
#>   future::plan("multisession") for faster post-MCMC computations.
#> Computing post-estimation metrics (including lvs if requested)...
#> Warning: The blavaan model has a single chain; convergence cannot be checked with R-hat. Use several chains (n.chains).
#> Warning: The blavaan model has a single chain; convergence cannot be checked with R-hat. Use several chains (n.chains).
#> Posterior summary of indirect effect (standardized)
#> Model estimated with package 'blavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#> Prior of the paths: normal(0,10)
#>                          Bayes
#> Indirect effect          0.248
#> Posterior SD             0.044
#> P(>0)                    1.000
#> P(<0)                    0.000
#> ER+                          ∞
#> ER-                          0
#> 95% HDI         [0.168, 0.332]
#> Samples: posterior 500
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.248/0.627) = 0.396
#>          Meaning that about 40% of the effect of 'math'
#>          on 'science' is mediated by 'read'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.248/0.379) = 0.655
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.062, v(adj) = 0.060
#>          Posterior mean(v) = 0.064, median(v) = 0.062
#>          95% HDI [0.023, 0.104]
#> 
# }
```
