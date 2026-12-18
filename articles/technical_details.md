# Technical details

This vignette describes what
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
computes and how it determines the type of mediation. For a first
analysis, see
[`vignette("rmedsem", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/rmedsem.md).

## Effects and assumptions

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) uses
three regression paths of a fitted structural equation model (SEM) with
an independent variable X, a mediator M and a dependent variable Y:

| Path                    | Coefficient |
|:------------------------|:------------|
| X -\> M                 | a           |
| M -\> Y, adjusted for X | b           |
| X -\> Y, adjusted for M | c           |

The **indirect effect** is a \* b, the **direct effect** is c, and the
**total effect** is a \* b + c.

The model can contain other variables, and one call analyses one
mediator. If there are other directed paths from X to Y, for example
through a second mediator, a \* b + c is not the full total effect.
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) then
gives a warning and does not interpret the ratio of the indirect to the
total effect. Models in which the effect of X on Y passes through a
feedback loop, such as M -\> Y and Y -\> M, are rejected.

The effects can be read as causal only under assumptions that the data
cannot confirm:

- no unmeasured confounding of X and M, of X and Y, and of M and Y,
- no confounder of M and Y that is itself affected by X,
- the correct direction of the paths,
- linear relationships, without an interaction of X and M.

M and Y must be continuous (observed or latent); X can be continuous or
binary. For an ordered categorical M or Y in **lavaan** or **blavaan**,
the paths are effects on the latent response variable, and
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
gives a warning.
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) does
not assess the fit of the model; use the estimation package for this.

## Type of mediation

The type of mediation is determined with two procedures. Both combine
significance tests. In the tables, + means significant and - not
significant at `p.threshold`.

### Baron and Kenny, adapted for SEM

This is the procedure of Baron and Kenny (1986) as adapted for SEM by
Iacobucci et al. (2007). Unlike the original, it does not require a
significant total effect.

|       a        |  b  | Sobel test |  c  | Result                   |
|:--------------:|:---:|:----------:|:---:|:-------------------------|
| at least one - |     |    any     | any | no evidence of mediation |
|       \+       | \+  |     \+     | \-  | complete mediation       |
|       \+       | \+  |     \+     | \+  | partial mediation        |
|       \+       | \+  |     \-     | \+  | partial mediation        |
|       \+       | \+  |     \-     | \-  | partial mediation        |

In the last two rows, the result is partial mediation although the
indirect effect is not significant in the Sobel test. The printed output
points this out.

### Zhao, Lynch & Chen

This approach (Zhao, Lynch & Chen, 2010) uses the primary test of the
indirect effect (see below) and the test of the direct effect.

| Indirect effect |  c  | Signs    | Result                            |
|:---------------:|:---:|:---------|:----------------------------------|
|       \+        | \-  |          | indirect-only (full) mediation    |
|       \+        | \+  | same     | complementary (partial) mediation |
|       \+        | \+  | opposite | competitive (partial) mediation   |
|       \-        | \+  |          | direct-only nonmediation          |
|       \-        | \-  |          | no-effect nonmediation            |

### Interpretation

A nonsignificant effect is not shown to be zero, and significance
depends on the sample size. The two procedures can disagree, because
they use different tests. The estimates and their intervals are more
informative than the type. If a test is not available, for example
because a p-value is missing, the type is `"indeterminate"`.

## Tests of the indirect effect

| Method | Standard error | Interval |
|:---|:---|:---|
| `"sobel"` | $`\sqrt{b^2 s_a^2 + a^2 s_b^2}`$ | normal |
| `"delta"` | $`\sqrt{g' V g}`$ | normal |
| `"montc"` | standard deviation of the Monte-Carlo samples | percentile |
| `"boot"` | standard deviation of the bootstrap samples | percentile |
| `"bayes"` | standard deviation of the posterior draws | equal-tailed or highest density |

Here, $`s_a`$ and $`s_b`$ are the standard errors of a and b, $`V`$ is
the variance-covariance matrix of the paths, and $`g`$ is the gradient
of the effect, which is (b, a) for the indirect effect. The Sobel test
ignores the covariance of a and b, which can be nonzero, for example for
standardized estimates, latent variables or equality constraints. The
delta and Monte-Carlo methods use it.

### Primary test

Several tests can be reported side by side (argument `inference`). One
of them, the primary test, is used for the Zhao, Lynch & Chen approach,
the effect sizes and the total effect. The argument `primary` selects
it, e.g. `primary = "delta"`. The default depends on the model:

| Model | Primary test |
|:---|:---|
| **lavaan**, **modsem** | Monte-Carlo |
| **lavaan**, fitted with `se = "bootstrap"` | bootstrap samples of lavaan |
| **cSEM** | bootstrap ([`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) resamples the model) |
| **plssem** | bootstrap samples of plssem (Monte-Carlo for MC-PLS models with delta-method standard errors) |
| **blavaan** | posterior draws |

Zhao et al. recommend the bootstrap. Where the model has no bootstrap
samples,
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) uses
the Monte-Carlo test, which is faster and still acceptable (Jose, 2013,
p. 122).

### Intervals and p-values

The distribution of a product of two estimates is in general not normal.
The Sobel and delta tests use a normal approximation; the percentile
intervals of the Monte-Carlo and bootstrap tests do not. **lavaan** and
**plssem** keep bootstrap samples with inadmissible solutions, such as
negative variances; the output gives their number for **lavaan**.

For these two tests,
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) also
reports a p-value, computed from estimate / standard error. It is a
normal approximation and can disagree with the interval. **The interval
decides**: the indirect effect counts as significant if the interval at
level `1 - p.threshold` excludes zero. For the Sobel and delta tests,
this is the same as p \< `p.threshold`.

Not all intervals in the output come from the same method:

| Effect | Interval |
|:---|:---|
| Indirect effect | one for each test |
| Direct effect | normal, with the standard error of the model |
| Total effect | primary test (delta method if this is Sobel, which ignores covariances) |
| Moderation of a single path | normal, with the standard error of the model |
| Moderation of the indirect and total effect | as for the total effect |

For Bayesian models, all intervals come from the posterior draws.

## Effect sizes

| Effect size | Definition | Not interpreted if |
|:---|:---|:---|
| [`RIT()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md) | a b / (a b + c) | a b and c have opposite signs, the standardized total effect is small (\|a b + c\| \< 0.2), there are other paths from X to Y, or X and M interact |
| [`RID()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md) | \|a b\| / \|c\| | c is not significant |
| [`Upsilon()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md) | $`a^2 b^2`$ from standardized coefficients | the adjusted version is negative |

- **RIT** is the proportion of the total effect that is mediated. With
  opposite signs it is not a proportion, and for a small total effect it
  is unstable.
- **RID** compares the indirect to the direct effect. It has no upper
  limit and is unstable if the direct effect is close to zero.
- **Upsilon** (Lachowicz, Preacher & Kelley, 2018) is the variance in Y
  explained indirectly by X through M. The adjusted version, which is
  the default, reduces its bias: $`(a^2 - s_a^2)(b^2 - s_b^2)`$, with
  the standard errors of the standardized coefficients. In small samples
  it can be negative, although a variance cannot, or larger than the
  unadjusted version if both paths are close to zero.

## Standardization

By default, the effects are computed from completely standardized
coefficients: X, M and Y have a standard deviation of 1.
`standardized = FALSE` uses the original units. **cSEM**, **plssem** and
**blavaan** results are always standardized. For a binary X coded 0 and
1, unstandardized effects are differences between the two groups.

With a moderator, the default is `standardized = FALSE`. Standardized
moderation effects are changes per standard deviation of W only if the
interaction is a term `X:W` of the model. If the product is a variable
of its own, such as a column `XW` of the data, it is standardized with
its own standard deviation, and
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
gives a warning. The same applies to mediated moderation, where X itself
is an interaction.

Standardized effects are also those at w = 0. For models with a term
`X:W`,
[`lavaan::standardizedSolution()`](https://rdrr.io/pkg/lavaan/man/standardizedSolution.html)
instead gives the path of X at the mean of W, so its values differ from
those of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) if W
is not centered.

If M is moderated (`M:W`), **lavaan** standardizes Y with a
model-implied standard deviation that can differ from the one in the
data. Prefer unstandardized effects for such models.

## Bayesian models

For **blavaan** models, the effects are computed for each posterior
draw, which keeps the posterior dependence of a, b and c. The output
contains the posterior mean and standard deviation, the probabilities of
a positive and a negative effect, P(\>0) and P(\<0), and an equal-tailed
credible interval, or with `hdi = TRUE` a highest density interval.

The evidence ratios are ER+ = P(\>0) / (1 - P(\>0)) and ER- = P(\<0) /
(1 - P(\<0)). They are infinite if all draws have the same sign. This
only means that there was no draw with the opposite sign.

These are not significance tests, and the type of mediation is not
classified. RIT, RID and Upsilon are computed from the posterior means
of the effects and paths. For RID, the direct effect counts as
significant if its credible interval excludes zero.

## Moderated mediation

If a moderator W interacts with X or M, the paths depend on its value w:

``` math
a(w) = a + a_3 w, \quad b(w) = b + b_3 w, \quad c(w) = c + c_3 w.
```

The conditional indirect effect is $`IE(w) = (a + a_3 w)(b + b_3 w)`$.
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
reports

- the indirect, direct and total effects at w = 0,
- the moderation of the indirect effect, which is the change from w = 0
  to 1: $`IE(1) - IE(0) = a b_3 + a_3 b + a_3 b_3`$, and
- if both a and b are moderated, also the slope of IE(w) at w = 0,
  $`a b_3 + a_3 b`$.

If only one of a and b is moderated, the change equals the index of
moderated mediation (Hayes, 2015). An observed moderator should be coded
so that 0 is a meaningful value, for example centered. The article
[Moderated
mediation](https://ihrke.github.io/rmedsem/articles/moderated_mediation.html)
explains these quantities with examples and shows how to obtain the
effects at other values of W.

## Models that are not supported

- Multi-group and multilevel models.
- Models in which a, b or c is fixed or missing.
- Models without standard errors.
- Effects through several mediators in sequence, or the sum of several
  indirect effects. Each mediator can be analysed separately.

## Validation

The results can be compared with effects that are defined in the model
itself. In **lavaan**, this is done with the operator `:=`:

``` r

library(rmedsem)

fit <- lavaan::sem("read ~ a * math
                    science ~ b * read + c * math
                    indirect := a * b
                    total := a * b + c", data = hsbdemo)
out <- rmedsem(fit, indep = "math", med = "read", dep = "science",
               inference = c("sobel", "delta"))
std <- lavaan::standardizedSolution(fit)
std[std$op == ":=", c("lhs", "est.std", "se", "ci.lower", "ci.upper")]
#>        lhs est.std    se ci.lower ci.upper
#> 7 indirect   0.251 0.046    0.160    0.341
#> 8    total   0.631 0.038    0.556    0.705
rbind(indirect = out$delta[c("coef", "se", "lower", "upper")],
      total = out$total.effect[c("coef", "se", "lower", "upper")])
#>               coef         se     lower     upper
#> indirect 0.2506159 0.04601847 0.1604214 0.3408105
#> total    0.6307332 0.03811082 0.5560373 0.7054290
```

The tests of the package contain further comparisons with results that
are computed without `rmedsem` (file `tests/testthat/test-validation.R`
of the source package):

| Result | Compared with |
|:---|:---|
| Indirect, direct and total effects, delta method | defined parameters in **lavaan** |
| Monte-Carlo interval | exact distribution of a \* b, by numerical integration |
| Bootstrap intervals | bootstrap samples of **lavaan**, **cSEM** and **plssem** |
| Posterior summaries | posterior draws of **blavaan**, standardized by hand |
| Moderated mediation | differences between predictions of two [`lm()`](https://rdrr.io/r/stats/lm.html) models |
| Standardized effects at W = 0 | coefficients of two [`lm()`](https://rdrr.io/r/stats/lm.html) models, rescaled by hand |

## References

Baron, R. M., & Kenny, D. A. (1986). The moderator-mediator variable
distinction in social psychological research: Conceptual, strategic, and
statistical considerations. *Journal of Personality and Social
Psychology*, 51(6), 1173-1182.

Hayes, A. F. (2015). An index and test of linear moderated mediation.
*Multivariate Behavioral Research*, 50(1), 1-22.

Iacobucci, D., Saldanha, N., & Deng, X. (2007). A meditation on
mediation: Evidence that structural equations models perform better than
regressions. *Journal of Consumer Psychology*, 17(2), 139-153.

Jose, P. E. (2013). *Doing statistical mediation and moderation*.
Guilford.

Lachowicz, M. J., Preacher, K. J., & Kelley, K. (2018). A novel measure
of effect size for mediation analysis. *Psychological Methods*, 23(2),
244-261.

Zhao, X., Lynch, J. G., & Chen, Q. (2010). Reconsidering Baron and
Kenny: Myths and truths about mediation analysis. *Journal of Consumer
Research*, 37(2), 197-206.
