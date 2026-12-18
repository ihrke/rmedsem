
<!-- README.md is generated from README.Rmd. Please edit that file 
use devtools::build_readme() to update README.md-->

# rmedsem <a href="https://ihrke.github.io/rmedsem/"><img src="man/figures/logo.png" align="right" height="139" /></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/rmedsem)](https://CRAN.R-project.org/package=rmedsem)
[![R-CMD-check](https://github.com/ihrke/rmedsem/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ihrke/rmedsem/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/ihrke/rmedsem/actions/workflows/pkgdown.yaml/badge.svg)](https://ihrke.github.io/rmedsem/)
<!-- badges: end   -->

rmedsem runs a mediation analysis of a structural equation model (SEM).
Features:

- **Latent variables** as well as observed variables
- **Multiple estimators/packages**: covariance-based SEM
  ([lavaan](https://lavaan.ugent.be/)), PLS-SEM
  ([cSEM](https://cran.r-project.org/package=cSEM),
  [plssem](https://cran.r-project.org/package=plssem)), Bayesian SEM
  ([blavaan](https://cran.r-project.org/package=blavaan)) and latent
  interactions ([modsem](https://modsem.org))
- **Multiple tests of the indirect effect**: Sobel, delta, Monte-Carlo,
  bootstrap or posterior, with the type of mediation and effect sizes
- **Moderated mediation** and mediated moderation
- **Extensible** with further tests and estimation packages

## Installation

The released version from CRAN:

``` r
install.packages("rmedsem")
```

Or the development version from GitHub:

``` r
pak::pak("ihrke/rmedsem")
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
#> Direct                    0.076     0.041   1.845   0.065 -0.005 0.157
#> Total                     0.404     0.032  12.756  <0.001  0.340 0.466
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

The standardized indirect effect through self-esteem is 0.327, 95% CI
\[0.272, 0.384\]. The direct effect is small and not significant (0.076,
95% CI \[-0.005, 0.157\]), so the ratio of the two (RID) is not
interpreted. The indirect effect makes up about 81% of the total effect
(RIT). As in any mediation analysis of survey data, the direction of the
effects is an assumption of the model.

`print(out)` shows the tests step by step, and `plot(out)` the estimates
with their intervals:

<img src="man/figures/README-example-plot-1.png" alt="Coefficient plot of the indirect, direct and total effects with 95% intervals" width="80%" />

### Other estimation packages

Fit the same model with one of the other packages; the usage of
`rmedsem()` stays the same:

``` r
fit_csem   <- cSEM::csem(mchoice, model)                       # PLS-SEM
fit_plssem <- plssem::pls(model, mchoice, bootstrap = TRUE)    # PLS-SEM
fit_modsem <- modsem::modsem(model, mchoice, method = "lms")   # SEM with latent interactions

library(blavaan)
fit_blavaan <- bsem(model, data = mchoice)                     # Bayesian SEM

rmedsem(fit_csem, indep = "OwnLook", med = "SelfEst", dep = "MentWell")
```

## Where to go next

- [Get started](https://ihrke.github.io/rmedsem/articles/rmedsem.html)
- [Estimation
  methods](https://ihrke.github.io/rmedsem/articles/estimation_methods.html):
  examples for each estimation package
- [Moderated
  mediation](https://ihrke.github.io/rmedsem/articles/moderated_mediation.html):
  models with interactions
- [Working with the
  results](https://ihrke.github.io/rmedsem/articles/working_with_results.html):
  tables, effect sizes and plots
- [Technical
  details](https://ihrke.github.io/rmedsem/articles/technical_details.html):
  assumptions, tests and decision rules
- [Extending
  rmedsem](https://ihrke.github.io/rmedsem/articles/extending.html): add
  a test or an estimation package
