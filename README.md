
<!-- README.md is generated from README.Rmd. Please edit that file 
use devtools::build_readme() to update README.md-->

# rmedsem <a href="https://ihrke.github.io/rmedsem/"><img src="man/figures/logo.png" align="right" height="139" /></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/rmedsem)](https://CRAN.R-project.org/package=rmedsem)
[![R-CMD-check](https://github.com/ihrke/rmedsem/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ihrke/rmedsem/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/ihrke/rmedsem/actions/workflows/pkgdown.yaml/badge.svg)](https://ihrke.github.io/rmedsem/)
<!-- badges: end   -->

rmedsem conducts mediation analyses based on structural equation models
(SEM) with observed variables, latent variables, or both. The package
supports:

- covariance-based SEM estimated with the
  [lavaan](https://lavaan.ugent.be/) package
- PLS-SEM estimated using
  [cSEM](https://cran.r-project.org/package=cSEM) or
  [plssem](https://cran.r-project.org/package=plssem)
- Bayesian SEM estimated using
  [blavaan](https://cran.r-project.org/package=blavaan)

The `rmedsem` package also supports estimating [moderated mediation and
mediated
moderation](https://ihrke.github.io/rmedsem/articles/moderated_mediation.html)
models using the [modsem](https://modsem.org) package.

The mediator and the dependent variable must be continuous (observed or
latent); the independent variable can be continuous or binary. See [this
article](https://ihrke.github.io/rmedsem/articles/mediation_technical.html)
for technical details on the estimation procedure used.

See the examples in the section below and refer to the `rmedsem()`
documentation. Examples covering the different estimation methods
(CB-SEM, PLS-SEM, Bayesian SEM) are detailed in [this
article](https://ihrke.github.io/rmedsem/articles/estimation_methods.html).

## Installation

You can install the released version of rmedsem from
[CRAN](https://CRAN.R-project.org/package=rmedsem) with:

``` r
install.packages("rmedsem")
```

The development version can be installed from
[GitHub](https://github.com/ihrke/rmedsem) with:

``` r
# install.packages("pak")
pak::pak("ihrke/rmedsem")
```

## Getting started

We start with a simple example using the `hsbdemo` dataset included in
`rmedsem`. In this model, we include only observed variables and have a
simple case in which mathematical skills `math` predict performance in
science-related areas `science` directly, and indirectly through the
ability to `read`.

``` mermaid
graph LR
    math --> read
    read --> science
    math --> science
```

We can express this model in `lavaan` syntax as follows:

``` r
mod.txt <- "
  read ~ math
  science ~ read + math
"
```

Once specified, we can use `lavaan` to fit the model using CB-SEM:

``` r
library(lavaan)
mod <- lavaan::sem(mod.txt, data=rmedsem::hsbdemo)
```

We can inspect the estimated coefficients using `lavaan`’s methods
(`summary()` etc). To run the mediation analysis, we use `rmedsem()` and
specify the independent variable (`indep="math"`), the mediator
(`med="read"`) and the dependent variable (`dep="science"`). Printing
the result shows the tests step by step. The `seed` makes the
Monte-Carlo test reproducible:

``` r
library(rmedsem)
out <- rmedsem(mod, indep="math", med="read", dep="science", seed=1)
print(out)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.046          0.046          0.045
#> z-value                  5.501          5.446          5.513
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.161, 0.340] [0.160, 0.341] [0.161, 0.342]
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
#>    RID = (Indirect effect / Direct effect)
#>          (0.251/0.380) = 0.659
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.061
```

The result reports the estimated indirect effect using the Sobel, Delta
and Monte-Carlo methods (see [technical
details](https://ihrke.github.io/rmedsem/articles/mediation_technical.html))
and the steps of two procedures that determine the type of mediation:
the approach of Baron and Kenny, as adapted for SEM by Iacobucci et
al. (2007), and the approach of Zhao, Lynch & Chen (2010). Use the
argument `approach` to choose one of them, and `standardized=FALSE` for
unstandardized effects.

A compact overview of the effects, the type of mediation and the effect
sizes is provided by `summary()`:

``` r
summary(out)
#> Mediation analysis: 'math' -> 'read' -> 'science'
#> Estimated with 'lavaan' (standardized), N = 200
#> 
#> Effects (95% CI):
#>                        Estimate Std. Err. z-value p-value Lower Upper
#> Indirect (Sobel)          0.251     0.046   5.501  <0.001 0.161 0.340
#> Indirect (Delta)          0.251     0.046   5.446  <0.001 0.160 0.341
#> Indirect (Monte-Carlo)    0.251     0.045   5.513  <0.001 0.161 0.342
#> Direct                    0.380     0.065          <0.001 0.253 0.507
#> Total                     0.631     0.039                 0.553 0.707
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
```

The estimates can also be extracted with the usual functions,
e.g. `coef()` for the indirect, direct and total effects and `confint()`
for their intervals (see [this
article](https://ihrke.github.io/rmedsem/articles/working_with_results.html)
for more ways of working with the results, including effect sizes and
plots):

``` r
coef(out)
#>  indirect    direct     total 
#> 0.2506159 0.3801172 0.6307332
confint(out)
#>              2.5 %    97.5 %
#> indirect 0.1610119 0.3418282
#> direct   0.2531357 0.5070988
#> total    0.5529301 0.7065849
```

## Latent variables

We can also apply `rmedsem()` to more complex SEMs that contain both
latent and observed variables:

``` r
model03 <- "
   Attractive =~ face + sexy
   Appearance =~ body + appear + attract
   Muscle =~ muscle + strength + endur
   Weight =~ lweight + calories + cweight
   Appearance ~ Attractive + age
   Muscle ~ Appearance + Attractive + age
   Weight ~ Appearance + Attractive + age
"
mod <- sem(model03, data=rmedsem::workout)
```

<img src="man/figures/README-workout-model-1.png" alt="" width="100%" />
Here, the latent variables `Attractive`, `Appearance`, `Muscle` and
`Weight` describe how people who go to a gym see themselves and why they
work out.

This model contains several mediation pathways, which we can investigate
with `rmedsem()` one by one. We start with the pathway `Attractive` -\>
`Appearance` -\> `Muscle`: is perceived attractiveness associated with
working out to build up muscles, and does this association run through
the concern with one’s appearance?

``` r
rmedsem(mod, indep="Attractive", med="Appearance", dep="Muscle", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 187)
#> Mediation effect: 'Attractive' -> 'Appearance' -> 'Muscle'
#> 
#>                          Sobel           Delta    Monte-Carlo
#> Indirect effect          0.065           0.065          0.065
#> Std. Err.                0.033           0.033          0.034
#> z-value                  1.975           1.954          1.920
#> p-value                  0.048           0.051          0.055
#> 95% CI          [0.000, 0.130] [-0.000, 0.131] [0.005, 0.137]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'Attractive' -> 'Appearance' (X -> M) with B=0.158 and p=0.033
#>    STEP 2 - 'Appearance' -> 'Muscle' (M -> Y) with B=0.414 and p<0.001
#>    STEP 3 - 'Attractive' -> 'Muscle' (X -> Y) with B=-0.014 and p=0.850
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'Attractive' -> 'Muscle' (X -> Y) with B=-0.014 and p=0.850
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: indirect and direct effects have opposite signs
#>    RID = (Indirect effect / Direct effect)
#>          RID is not reported: direct effect 0.014 is not significant, p = 0.850
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.004, v(adj) = 0.003
```

Similarly, we can investigate the pathway `Attractive` -\> `Appearance`
-\> `Weight` (working out to lose weight), here only with the approach
of Zhao, Lynch & Chen:

``` r
rmedsem(mod, indep="Attractive", med="Appearance", dep="Weight",
        approach = "zlc", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 187)
#> Mediation effect: 'Attractive' -> 'Appearance' -> 'Weight'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.098          0.098          0.098
#> Std. Err.                0.047          0.048          0.049
#> z-value                  2.081          2.027          2.007
#> p-value                  0.037          0.043          0.045
#> 95% CI          [0.006, 0.190] [0.003, 0.193] [0.007, 0.196]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'Attractive' -> 'Weight' (X -> Y) with B=-0.125 and p=0.073
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: indirect and direct effects have opposite signs
#>    RID = (Indirect effect / Direct effect)
#>          RID is not reported: direct effect 0.125 is not significant, p = 0.073
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.010, v(adj) = 0.007
```

The same function works for models fitted with [other packages and
estimation
methods](https://ihrke.github.io/rmedsem/articles/estimation_methods.html).

## Choosing and adding tests

The argument `inference` selects the tests of the indirect effect, and
`primary` the test that is used to determine the type of mediation and
for the total effect:

``` r
out <- rmedsem(mod, indep="Attractive", med="Appearance", dep="Muscle",
               inference=c("sobel", "delta"), primary="delta")
summary(out)
#> Mediation analysis: 'Attractive' -> 'Appearance' -> 'Muscle'
#> Estimated with 'lavaan' (standardized), N = 187
#> 
#> Effects (95% CI):
#>                  Estimate Std. Err. z-value p-value  Lower Upper
#> Indirect (Sobel)    0.065     0.033   1.975   0.048  0.000 0.130
#> Indirect (Delta)    0.065     0.033   1.954   0.051 -0.000 0.131
#> Direct             -0.014     0.073           0.850 -0.158 0.130
#> Total               0.052     0.077                 -0.100 0.203
#> 
#> Type of mediation (significant: p < 0.05):
#>   Baron & Kenny (Iacobucci et al., 2007): complete mediation
#>   Zhao, Lynch & Chen: no-effect nonmediation (no evidence of mediation)
#>     (indirect effect significant if the 95% CI of Delta excludes 0)
#> 
#> Effect sizes:
#>   RIT = 1.269
#>       (not interpreted: indirect and direct effects have opposite signs)
#>   RID = 4.714
#>       (not interpreted: direct effect 0.014 is not significant, p = 0.850)
#>   Upsilon = 0.003
#>   Upsilon (unadj.) = 0.004
```

`inference` also accepts user-defined test functions. Models of further
packages can be supported by writing a few extractor methods. Both are
described in the vignette [Adding a backend and an inference
method](https://ihrke.github.io/rmedsem/articles/extending.html).

See the vignette [Methods in
rmedsem](https://ihrke.github.io/rmedsem/articles/methods.html) for the
assumptions, the decision rules and the interpretation of the effect
sizes.
