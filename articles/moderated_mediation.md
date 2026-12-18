# Moderated mediation and mediated moderation using rmedsem

It is often of interest to assess whether a mediation effect is
invariant across contexts, or whether its strength depends on the level
of another variable. In such cases, the indirect effect of an
independent variable on an outcome via a mediator is moderated by a
third variable (the moderator). These types of effects are often
referred to as moderated mediation or mediated moderation effects
(Preacher et al., 2007).

Currently, `rmedsem` implements moderated mediation and mediated
moderation. Both work with every backend whose models contain
interaction terms, e.g. `modsem` and `plssem` models with latent
interactions, or `lavaan` models with an interaction `X:W` of observed
variables or with a product-indicator latent variable named after the
two interacting variables (e.g. `OwnLookOwnPers`). The examples below
use `modsem`; the [last
one](#observed-variables-and-effects-at-other-values-of-the-moderator)
uses observed variables and `lavaan`. Mediated moderation is available
for cases corresponding to “Model 2” from Preacher et al., 2007 shown in
the following graph:

![](moderated_mediation_files/figure-html/unnamed-chunk-2-1.png)

Mathematically, this model can be specified as

``` math
\begin{align*}
M &= i_M + a X + a_2 W + a_3 (X \times W) + \varepsilon_M\\
Y &= i_Y + b M + c X + c_2 W + c_3 (X \times W) + \varepsilon_Y
\end{align*}
```

where $`X`$ is the independent variable, $`Y`$ is the dependent
variable, $`M`$ is the mediator, and $`W`$ is the moderator. The
moderator and the interaction term $`X \times W`$ are included in the
equations for $`M`$ and $`Y`$.

Here, the variables are latent. We therefore specify the model with the
[`modsem`](https://modsem.org) package, which estimates structural
equation models with latent interaction terms. We specify and estimate
the following model (corresponding to the conceptual model above) using
the dataset
[`rmedsem::mchoice`](https://ihrke.github.io/rmedsem/reference/mchoice.md):

``` r

library(modsem)

model <- "
  OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  OwnPers =~ smv_kind + smv_caring + smv_understanding +
    smv_make_laughh + smv_funny + smv_sociable

  MentWell ~ OwnLook + SelfEst + OwnPers + OwnPers:OwnLook
  SelfEst ~ OwnLook + OwnPers + OwnPers:OwnLook
"

est <- modsem(model, data = rmedsem::mchoice, method="lms")
```

## Mediated Moderation

*Mediated moderation* treats the interaction term `X:W` as the
independent variable and asks whether its effect on `Y` is carried
through `M`. In our example, we can test whether the interaction between
`OwnLook` and `OwnPers` on `MentWell` is mediated by `SelfEst`.

``` r

library(rmedsem)
med.mod <- rmedsem(indep="OwnPers:OwnLook", dep="MentWell", med="SelfEst", mod=est,
                   standardized=FALSE, seed=1)
med.mod
#> Significance testing of indirect effect (unstandardized)
#> Model estimated with package 'modsem' (N = 1067)
#> Mediation effect: 'OwnPers:OwnLook' -> 'SelfEst' -> 'MentWell'
#> 
#>                            Sobel            Delta      Monte-Carlo
#> Indirect effect           -0.235           -0.235           -0.235
#> Std. Err.                  0.060            0.060            0.060
#> z-value                   -3.915           -3.918           -3.902
#> p-value                   <0.001           <0.001           <0.001
#> 95% CI          [-0.353, -0.118] [-0.353, -0.118] [-0.356, -0.123]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnPers:OwnLook' -> 'SelfEst' (X -> M) with B=-0.513 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.459 and p<0.001
#>    STEP 3 - 'OwnPers:OwnLook' -> 'MentWell' (X -> Y) with B=-0.024 and p=0.812
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnPers:OwnLook' -> 'MentWell' (X -> Y) with B=-0.024 and p=0.812
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: standardized total -0.088 is too small (< 0.2)
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.024 is not significant, p = 0.812
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.007, v(adj) = 0.006
```

We use unstandardized effects (`standardized=FALSE`) here, because
standardized coefficients of interaction terms depend on how a package
standardizes them. With a `moderator`, as in the next section, this is
the default.

## Moderated Mediation

*Moderated mediation* asks whether the indirect effect of an exposure
`X` on outcome `Y` via mediator `M` varies across levels of a third
variable `W`.  
Using the model from the previous example, we test how the indirect path
from `OwnLook` to `MentWell` through `SelfEst` depends on `OwnPers`.

``` r

mod.med <- rmedsem(indep="OwnLook", dep="MentWell", med="SelfEst", mod=est,
                   moderator="OwnPers", seed=1)
mod.med
#> Significance testing of indirect effect (unstandardized)
#> Model estimated with package 'modsem' (N = 1067)
#> Mediation effect: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> Moderator: 'OwnPers' (indirect, direct and total effects at OwnPers = 0)
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.232          0.232          0.232
#> Std. Err.                0.031          0.031          0.031
#> z-value                  7.563          7.552          7.549
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.172, 0.292] [0.172, 0.292] [0.173, 0.293]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnLook' -> 'SelfEst' (X -> M) with B=0.506 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.459 and p<0.001
#>    STEP 3 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.010 and p=0.810
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.010 and p=0.810
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.232/0.243) = 0.957
#>          Meaning that about 96% of the effect of 'OwnLook'
#>          on 'MentWell' is mediated by 'SelfEst'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.010 is not significant, p = 0.810
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.064, v(adj) = 0.063
#> 
#> 
#> Moderation by 'OwnPers': changes of the effects from OwnPers = 0 to 1
#> 
#> Direct moderation effects
#>    OwnLook -> SelfEst             | OwnPers: B = -0.513, se = 0.122, p < 0.001
#>    OwnLook -> MentWell            | OwnPers: B = -0.024, se = 0.100, p = 0.812
#> 
#> Indirect moderation effect, IE(1) - IE(0)
#>    OwnLook -> SelfEst -> MentWell | OwnPers: B = -0.235, se = 0.061, p < 0.001
#> 
#> Total moderation effect
#>    OwnLook -> MentWell            | OwnPers: B = -0.259, se = 0.108, p = 0.016
```

### What do the moderation effects mean?

With the paths $`a(w) = a + a_3 w`$ from `X` to `M` and $`b`$ from `M`
to `Y`, the indirect effect at the value $`w`$ of the moderator is
$`IE(w) = (a + a_3 w)\, b`$. The output contains

- the indirect, direct and total effects at $`w = 0`$, which is the mean
  of the latent moderator `OwnPers`, and
- the moderation effects, which are the changes of these effects if
  $`w`$ increases from 0 to 1. For the indirect effect this is
  $`IE(1) - IE(0) = a_3 b`$, the index of moderated mediation (Hayes,
  2015).

In our example, the indirect effect is 0.232 at the mean of `OwnPers`
and changes by -0.235 per unit of `OwnPers`.

### Relation to mediated moderation

In this model, where `OwnPers` does not moderate the path from `M` to
`Y`, *moderated mediation* and *mediated moderation* give the same
numbers but answer different questions: whether the indirect effect of
`X` depends on `W`, or whether the effect of the interaction on `Y` is
carried by `M`. The indirect and total moderation effects of the
moderated mediation (-0.235 and -0.259) are the same as the indirect and
total effects of the interaction term in the mediated moderation (-0.235
and -0.259).

### Several moderated paths

Moderated mediations can be more complex than mediated moderations,
because the moderator `W` can affect each path of the model differently.
The following model is a moderated mediation where `OwnPers` not only
affects the path from `OwnLook` to `SelfEst` and `OwnLook` to
`MentWell`, but also the path from `SelfEst` to `MentWell`.

``` r

model2 <- "
  OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  OwnPers =~ smv_kind + smv_caring + smv_understanding +
    smv_make_laughh + smv_funny + smv_sociable

  SelfEst ~ OwnLook + OwnPers + OwnPers:OwnLook
  MentWell ~ OwnLook + SelfEst + OwnPers + OwnPers:OwnLook + OwnPers:SelfEst
"

est2 <- modsem(model2, data = rmedsem::mchoice, method="lms")
```

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) will
automatically detect the paths that are moderated by the `moderator` and
tailor the output accordingly.

``` r

rmedsem(indep="OwnLook", dep="MentWell", med="SelfEst", mod=est2,
        moderator="OwnPers", seed=1)
#> Significance testing of indirect effect (unstandardized)
#> Model estimated with package 'modsem' (N = 1067)
#> Mediation effect: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> Moderator: 'OwnPers' (indirect, direct and total effects at OwnPers = 0)
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.231          0.231          0.231
#> Std. Err.                0.031          0.030          0.030
#> z-value                  7.566          7.609          7.611
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.172, 0.291] [0.172, 0.291] [0.173, 0.292]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnLook' -> 'SelfEst' (X -> M) with B=0.508 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.456 and p<0.001
#>    STEP 3 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.028 and p=0.522
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.028 and p=0.522
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.231/0.260) = 0.891
#>          Meaning that about 89% of the effect of 'OwnLook'
#>          on 'MentWell' is mediated by 'SelfEst'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.028 is not significant, p = 0.522
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.062
#> 
#> 
#> Moderation by 'OwnPers': changes of the effects from OwnPers = 0 to 1
#> 
#> Direct moderation effects
#>    OwnLook -> SelfEst             | OwnPers: B = -0.514, se = 0.121, p < 0.001
#>    SelfEst -> MentWell            | OwnPers: B = 0.261, se = 0.145, p = 0.072
#>    OwnLook -> MentWell            | OwnPers: B = -0.247, se = 0.159, p = 0.120
#> 
#> Indirect moderation effect, IE(1) - IE(0)
#>    OwnLook -> SelfEst -> MentWell | OwnPers: B = -0.236, se = 0.091, p = 0.010
#>    (a and b are moderated, the change depends on OwnPers; slope at 0:)
#>    OwnLook -> SelfEst -> MentWell | OwnPers: B = -0.102, se = 0.093, p = 0.277
#> 
#> Total moderation effect
#>    OwnLook -> MentWell            | OwnPers: B = -0.483, se = 0.180, p = 0.007
```

Now both paths of the indirect effect are moderated, so that
$`IE(w) = (a + a_3 w)(b + b_3 w)`$, where $`b_3`$ is the coefficient of
$`M \times W`$, is not a linear function of $`w`$. The change
$`IE(1) - IE(0)`$ then applies only to the step from 0 to 1. The output
also contains the slope of the indirect effect at $`w = 0`$.

## Observed variables and effects at other values of the moderator

With observed variables, the model can be estimated with `lavaan` and an
interaction term `X:W`. In the `hsbdemo` data, the effect of `math` on
`read` may depend on the score in social studies (`socst`). Center X and
W first, so that 0 is the mean:

``` r

dat <- transform(hsbdemo, math = math - mean(math), socst = socst - mean(socst))
model <- "
  read ~ math + socst + math:socst
  science ~ read + math + socst + math:socst
"
fit <- lavaan::sem(model, data = dat)
out <- rmedsem(fit, indep = "math", med = "read", dep = "science",
               moderator = "socst", seed = 1)
summary(out)
#> Mediation analysis: 'math' -> 'read' -> 'science'
#> Estimated with 'lavaan' (unstandardized), N = 200
#> Moderator: 'socst'; the indirect, direct and total effects are those at socst =
#> 0, the moderation effects their changes from socst = 0 to 1.
#> 
#> Effects (95% CI):
#>                        Estimate Std. Err. z-value p-value   Lower Upper
#> Indirect (Sobel)          0.174     0.042   4.159  <0.001   0.092 0.256
#> Indirect (Delta)          0.174     0.042   4.159  <0.001   0.092 0.256
#> Indirect (Monte-Carlo)    0.174     0.042   4.160  <0.001   0.097 0.259
#> Direct                    0.399     0.074   5.402  <0.001   0.254 0.543
#> Total                     0.573     0.071   8.061  <0.001   0.432 0.711
#> Indirect moderation       0.004     0.002   1.949   0.051 4.1e-04 0.009
#> Direct moderation        -0.007     0.005  -1.256   0.209  -0.017 0.004
#> Total moderation         -0.003     0.006  -0.478   0.633  -0.014 0.008
#> 
#> Type of mediation (significant: p < 0.05):
#>   Baron & Kenny (Iacobucci et al., 2007): partial mediation
#>   Zhao, Lynch & Chen: complementary (partial) mediation
#>     (indirect effect significant if the 95% CI of Monte-Carlo excludes 0)
#> 
#> Effect sizes:
#>   RIT = 0.304
#>   RID = 0.436
#>   Upsilon = 0.026
#>   Upsilon (unadj.) = 0.027
```

The indirect, direct and total effects are those at `socst = 0`, here
the mean. The moderation effects are their changes if `socst` increases
by one point.

For the effects at another value of W, subtract this value from W and
fit the model again. For example, for one standard deviation below and
above the mean:

``` r

at <- c(low = -1, high = 1) * sd(dat$socst)
sapply(at, function(w) {
  fit.w <- lavaan::sem(model, data = transform(dat, socst = socst - w))
  out.w <- rmedsem(fit.w, indep = "math", med = "read", dep = "science",
                   moderator = "socst", seed = 1)
  c(indirect = coef(out.w)[["indirect"]], confint(out.w, parm = "indirect")[1, ])
})
#>                 low      high
#> indirect 0.13003433 0.2176343
#> 2.5 %    0.05564739 0.1216468
#> 97.5 %   0.21921173 0.3233837
```

A difference between these two effects is tested by the moderation
effect, not by comparing which of them is significant.

## References

- Hayes, A. F. (2015). An index and test of linear moderated mediation.
  Multivariate Behavioral Research, 50(1), 1-22.
- Preacher, K. J., Rucker, D. D., & Hayes, A. F. (2007). Addressing
  moderated mediation hypotheses: Theory, methods, and prescriptions.
  Multivariate Behavioral Research, 42(1), 185-227.
