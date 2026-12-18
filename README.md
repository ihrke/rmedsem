
<!-- README.md is generated from README.Rmd. Please edit that file 
use devtools::build_readme() to update README.md-->

# rmedsem <a href="https://ihrke.github.io/rmedsem/"><img src="man/figures/logo.png" align="right" height="139" /></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/rmedsem)](https://CRAN.R-project.org/package=rmedsem)
[![R-CMD-check](https://github.com/ihrke/rmedsem/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ihrke/rmedsem/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/ihrke/rmedsem/actions/workflows/pkgdown.yaml/badge.svg)](https://ihrke.github.io/rmedsem/)
<!-- badges: end   -->

rmedsem runs a complete mediation analysis of a structural equation
model (SEM) that you have already fitted, with a single function call.

- **Latent variables**, which account for measurement error, as well as
  observed variables
- **One call for many estimators**: covariance-based SEM
  ([lavaan](https://lavaan.ugent.be/)), PLS-SEM
  ([cSEM](https://cran.r-project.org/package=cSEM),
  [plssem](https://cran.r-project.org/package=plssem)), Bayesian SEM
  ([blavaan](https://cran.r-project.org/package=blavaan)) and latent
  interactions ([modsem](https://modsem.org))
- **Tests of the indirect effect**: Sobel, delta, Monte-Carlo, bootstrap
  or posterior, with the type of mediation and effect sizes
- **Moderated mediation** and mediated moderation
- **Extensible** with further tests and estimation packages

## Installation

``` r
install.packages("rmedsem")     # released version, from CRAN
pak::pak("ihrke/rmedsem")       # development version, from GitHub
```

## Example

Is the association between seeing oneself as attractive and mental
well-being mediated by self-esteem? All three are latent variables, each
measured with three survey items (`mchoice` data, included in the
package):

``` mermaid
graph LR
    OwnLook([OwnLook]) --> SelfEst([SelfEst])
    SelfEst --> MentWell([MentWell])
    OwnLook --> MentWell
```

``` r
library(rmedsem)

model <- "
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy

  SelfEst  ~ OwnLook
  MentWell ~ OwnLook + SelfEst
"
fit <- lavaan::sem(model, data = mchoice)

out <- rmedsem(fit, indep = "OwnLook", med = "SelfEst", dep = "MentWell", seed = 1)
summary(out)
#> Mediation analysis: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> Estimated with 'lavaan' (standardized), N = 1067
#> 
#> Effects (95% CI):
#>                        Estimate Std. Err. z-value p-value  Lower Upper
#> Indirect (Sobel)          0.327     0.027  12.132  <0.001  0.274 0.380
#> Indirect (Delta)          0.327     0.029  11.419  <0.001  0.271 0.384
#> Indirect (Monte-Carlo)    0.327     0.028  11.499  <0.001  0.272 0.384
#> Direct                    0.076     0.041           0.065 -0.005 0.157
#> Total                     0.404     0.032                  0.340 0.466
#> 
#> Type of mediation (significant: p < 0.05):
#>   Baron & Kenny (Iacobucci et al., 2007): complete mediation
#>   Zhao, Lynch & Chen: indirect-only (full) mediation
#>     (indirect effect significant if the 95% CI of Monte-Carlo excludes 0)
#> 
#> Effect sizes:
#>   RIT = 0.811
#>   RID = 4.289
#>       (not interpreted: direct effect 0.076 is not significant, p = 0.065)
#>   Upsilon = 0.106
#>   Upsilon (unadj.) = 0.107
```

The indirect effect through self-esteem makes up about 81% of the total
effect (RIT). `print(out)` shows the tests step by step, and `plot(out)`
the estimates with their intervals:

<img src="man/figures/README-example-plot-1.png" alt="Coefficient plot of the indirect, direct and total effects with 95% intervals" width="80%" />

### Same call, other estimators

Fit the same model with another package, and the call of `rmedsem()`
stays the same:

``` r
fit <- cSEM::csem(mchoice, model)                         # PLS-SEM
fit <- plssem::pls(model, mchoice, bootstrap = TRUE)      # PLS-SEM
fit <- modsem::modsem(model, mchoice, method = "lms")     # SEM with latent interactions

library(blavaan)
fit <- bsem(model, data = mchoice)                        # Bayesian SEM

rmedsem(fit, indep = "OwnLook", med = "SelfEst", dep = "MentWell")
```

## Where to go next

- [Get started](https://ihrke.github.io/rmedsem/articles/rmedsem.html):
  a first analysis step by step, and the main options
- [Estimation
  methods](https://ihrke.github.io/rmedsem/articles/estimation_methods.html):
  examples for each estimation package
- [Moderated
  mediation](https://ihrke.github.io/rmedsem/articles/moderated_mediation.html):
  models with interactions
- [Working with the
  results](https://ihrke.github.io/rmedsem/articles/working_with_results.html):
  tables, effect sizes and plots
- [Methods in
  rmedsem](https://ihrke.github.io/rmedsem/articles/methods.html):
  assumptions, tests and decision rules
- [Extending
  rmedsem](https://ihrke.github.io/rmedsem/articles/extending.html): add
  a test or an estimation package
