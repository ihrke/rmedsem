# Examples using the supported estimation methods

``` r

library(rmedsem)
```

The currently supported estimation methods are:

- covariance-based SEM estimated with the
  [lavaan](https://lavaan.ugent.be/) package
- PLS-SEM estimated using [cSEM](https://m-e-rademaker.github.io/cSEM/)
  or [plssem](https://kss2k.github.io/plssem/)
- Bayesian SEM estimated using
  [blavaan](https://ecmerkle.github.io/blavaan/index.html)

Models with latent interactions estimated with
[modsem](https://modsem.org) are described in [this
article](https://ihrke.github.io/rmedsem/articles/moderated_mediation.md).

The argument `seed` of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
makes its own simulations reproducible (the Monte-Carlo test, and the
bootstrap for cSEM models). Packages that draw bootstrap or posterior
samples when the model is fitted need their own seed.

## Lavaan

### Example 1 (lavaan)

``` r

library(lavaan)
library(rmedsem)

mod.txt <- "
read ~ math
science ~ read + math
"
mod <- lavaan::sem(mod.txt, data=rmedsem::hsbdemo)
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
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.251/0.380) = 0.659
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.061
```

### Example 2 (lavaan)

``` r

model02 <- "
  # measurement model
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3 + y4
    dem65 =~ y5 + y6 + y7 + y8
  # regressions
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
"
mod <- sem(model02, data=lavaan::PoliticalDemocracy)
out <- rmedsem(mod, indep="ind60", med="dem60", dep="dem65", seed=1)
print(out)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 75)
#> Mediation effect: 'ind60' -> 'dem60' -> 'dem65'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.409          0.409          0.409
#> Std. Err.                0.096          0.095          0.095
#> z-value                  4.282          4.325          4.297
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.222, 0.596] [0.224, 0.595] [0.224, 0.594]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'ind60' -> 'dem60' (X -> M) with B=0.448 and p<0.001
#>    STEP 2 - 'dem60' -> 'dem65' (M -> Y) with B=0.913 and p<0.001
#>    STEP 3 - 'ind60' -> 'dem65' (X -> Y) with B=0.146 and p=0.038
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'ind60' -> 'dem65' (X -> Y) with B=0.146 and p=0.038
#>             As the Monte-Carlo test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.409/0.555) = 0.738
#>          Meaning that about 74% of the effect of 'ind60'
#>          on 'dem65' is mediated by 'dem60'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.409/0.146) = 2.811
#>          That is, the mediated effect is about 2.8 times as
#>          large as the direct effect of 'ind60' on 'dem65'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.167, v(adj) = 0.158
```

### Example 3 (lavaan)

This model has latent and observed variables and several pathways. The
latent variables describe how people who go to a gym see themselves and
why they work out: to build up muscles (`Muscle`) or to lose weight
(`Weight`).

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

`lavaan` warns that an estimated variance is negative. It is the
residual variance of `sexy`, one of only two indicators of `Attractive`:

``` r

pe <- parameterEstimates(mod)
pe[pe$lhs == "sexy" & pe$op == "~~", c("est", "se", "ci.lower", "ci.upper")]
#>       est    se ci.lower ci.upper
#> 21 -0.051 0.482   -0.995    0.893
```

The interval includes positive values, so this can be due to sampling
error, but the results for this model should be interpreted with
caution. Each pathway is analysed with its own call:

``` r

rmedsem(mod, indep="Attractive", med="Appearance", dep="Muscle", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 187)
#> Mediation effect: 'Attractive' -> 'Appearance' -> 'Muscle'
#> 
#>                            Sobel             Delta    Monte-Carlo
#> Indirect effect            0.065             0.065          0.065
#> Std. Err.                  0.033             0.033          0.034
#> z-value                    1.975             1.954          1.920
#> p-value                    0.048             0.051          0.055
#> 95% CI          [4.9e-04, 0.130] [-1.9e-04, 0.131] [0.005, 0.137]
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
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.014 is not significant, p = 0.850
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.004, v(adj) = 0.003
```

``` r

rmedsem(mod, indep="Attractive", med="Appearance", dep="Weight", seed=1)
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
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'Attractive' -> 'Appearance' (X -> M) with B=0.158 and p=0.033
#>    STEP 2 - 'Appearance' -> 'Weight' (M -> Y) with B=0.619 and p<0.001
#>    STEP 3 - 'Attractive' -> 'Weight' (X -> Y) with B=-0.125 and p=0.073
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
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
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.125 is not significant, p = 0.073
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.010, v(adj) = 0.007
```

``` r

rmedsem(mod, indep="age", med="Appearance", dep="Muscle", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 187)
#> Mediation effect: 'age' -> 'Appearance' -> 'Muscle'
#> 
#>                            Sobel            Delta      Monte-Carlo
#> Indirect effect           -0.160           -0.160           -0.160
#> Std. Err.                  0.040            0.040            0.040
#> z-value                   -4.039           -3.956           -3.963
#> p-value                   <0.001           <0.001           <0.001
#> 95% CI          [-0.238, -0.082] [-0.240, -0.081] [-0.244, -0.088]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'age' -> 'Appearance' (X -> M) with B=-0.387 and p<0.001
#>    STEP 2 - 'Appearance' -> 'Muscle' (M -> Y) with B=0.414 and p<0.001
#>    STEP 3 - 'age' -> 'Muscle' (X -> Y) with B=-0.147 and p=0.065
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'age' -> 'Muscle' (X -> Y) with B=-0.147 and p=0.065
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (-0.160/-0.307) = 0.521
#>          Meaning that about 52% of the effect of 'age'
#>          on 'Muscle' is mediated by 'Appearance'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.147 is not significant, p = 0.065
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.026, v(adj) = 0.024
```

``` r

rmedsem(mod, indep="age", med="Appearance", dep="Weight", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 187)
#> Mediation effect: 'age' -> 'Appearance' -> 'Weight'
#> 
#>                            Sobel            Delta      Monte-Carlo
#> Indirect effect           -0.240           -0.240           -0.240
#> Std. Err.                  0.045            0.050            0.049
#> z-value                   -5.287           -4.836           -4.844
#> p-value                   <0.001           <0.001           <0.001
#> 95% CI          [-0.329, -0.151] [-0.337, -0.143] [-0.341, -0.150]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'age' -> 'Appearance' (X -> M) with B=-0.387 and p<0.001
#>    STEP 2 - 'Appearance' -> 'Weight' (M -> Y) with B=0.619 and p<0.001
#>    STEP 3 - 'age' -> 'Weight' (X -> Y) with B=0.341 and p<0.001
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'age' -> 'Weight' (X -> Y) with B=0.341 and p<0.001
#>             As the Monte-Carlo test above and STEP 1 are significant and the
#>             indirect and direct effects point in opposite directions, the
#>             mediation is classified as competitive (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: indirect and direct effects have opposite signs
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.240/0.341) = 0.704
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'age' on 'Weight'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.057, v(adj) = 0.055
```

### Bootstrap (lavaan)

For models fitted with `se = "bootstrap"`, the bootstrap samples of
`lavaan` are used instead of the Monte-Carlo test:

``` r

mod <- sem(mod.txt, data=rmedsem::hsbdemo, se="bootstrap", bootstrap=500, iseed=1)
rmedsem(mod, indep="math", med="read", dep="science")
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.053          0.050          0.050
#> z-value                  4.757          5.038          5.021
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.147, 0.354] [0.153, 0.348] [0.148, 0.341]
#> Samples: bootstrap 499 (of 500 requested)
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
```

## cSEM

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
draws the bootstrap samples for models estimated with `cSEM`, so the
model does not have to be fitted with `.resample_method = "bootstrap"`.
The number of samples is set with `nbootstrap` (default 1000).

### Example 1 (cSEM)

``` r

library(cSEM)
library(rmedsem)

mod.txt <- "
# need to use single-item measurement models for PLS-SEM
Read =~ read
Math =~ math
Science =~ science

# the actual path model
Read ~ Math
Science ~ Read + Math
"
mod <- cSEM::csem(.model=mod.txt, .data=rmedsem::hsbdemo)
rmedsem(mod, indep="Math", med="Read", dep="Science", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'cSEM' (N = 200)
#> Mediation effect: 'Math' -> 'Read' -> 'Science'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.251          0.251          0.251
#> Std. Err.                0.054          0.053          0.053
#> z-value                  4.643          4.773          4.740
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.145, 0.356] [0.148, 0.354] [0.153, 0.361]
#> Samples: bootstrap 1000
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'Math' -> 'Read' (X -> M) with B=0.662 and p<0.001
#>    STEP 2 - 'Read' -> 'Science' (M -> Y) with B=0.378 and p<0.001
#>    STEP 3 - 'Math' -> 'Science' (X -> Y) with B=0.380 and p<0.001
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'Math' -> 'Science' (X -> Y) with B=0.380 and p<0.001
#>             As the Bootstrap test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.251/0.631) = 0.397
#>          Meaning that about 40% of the effect of 'Math'
#>          on 'Science' is mediated by 'Read'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.251/0.380) = 0.659
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'Math' on 'Science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.063, v(adj) = 0.060
```

### Example 2 (cSEM)

By default, `cSEM` corrects the estimates for attenuation (consistent
PLS). In small samples, this often gives inadmissible solutions for some
of the bootstrap samples, e.g. loadings larger than 1. `cSEM` drops
these samples, and
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
gives a warning if fewer than 90% of the samples are left:

``` r

model02 <- "
  # measurement model
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3 + y4
    dem65 =~ y5 + y6 + y7 + y8
  # regressions
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
"
mod <- cSEM::csem(.model=model02, .data=lavaan::PoliticalDemocracy)
rmedsem(mod, indep="ind60", med="dem60", dep="dem65", seed=1)
#> Warning: Only 253 of 1000 bootstrap samples (25%) could be used; the others
#> failed or were inadmissible. Bootstrap results may be unreliable.
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'cSEM' (N = 75)
#> Mediation effect: 'ind60' -> 'dem60' -> 'dem65'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.399          0.399          0.399
#> Std. Err.                0.092          0.089          0.089
#> z-value                  4.341          4.458          4.463
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.219, 0.579] [0.223, 0.574] [0.278, 0.607]
#> Samples: bootstrap 253 (of 1000 requested)
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'ind60' -> 'dem60' (X -> M) with B=0.439 and p<0.001
#>    STEP 2 - 'dem60' -> 'dem65' (M -> Y) with B=0.909 and p<0.001
#>    STEP 3 - 'ind60' -> 'dem65' (X -> Y) with B=0.159 and p=0.016
#>             As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,
#>             the mediation is classified as partial.
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'ind60' -> 'dem65' (X -> Y) with B=0.159 and p=0.016
#>             As the Bootstrap test above and STEP 1 are significant and the
#>             indirect and direct effects point in the same direction, the
#>             mediation is classified as complementary (partial) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.399/0.557) = 0.715
#>          Meaning that about 72% of the effect of 'ind60'
#>          on 'dem65' is mediated by 'dem60'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.399/0.159) = 2.514
#>          That is, the mediated effect is about 2.5 times as
#>          large as the direct effect of 'ind60' on 'dem65'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.159, v(adj) = 0.151
```

The remaining samples are a selection, and the bootstrap standard errors
and intervals should not be trusted if many samples are missing. The
problem does not occur for standard PLS estimates
(`.disattenuate = FALSE`), which are however attenuated by measurement
error.

### Example 3 (cSEM)

Here, we use standard PLS estimates:

``` r

model03 <- "
   Attractive =~ face + sexy
   Appearance =~ body + appear + attract
   Muscle =~ muscle + strength + endur
   Weight =~ lweight + calories + cweight
   Age =~ age ## need single-indicator LV for cSEM
   Appearance ~ Attractive + Age
   Muscle ~ Appearance + Attractive + Age
   Weight ~ Appearance + Attractive + Age
"
mod <- cSEM::csem(.model=model03, .data=na.omit(rmedsem::workout),
                  .disattenuate = FALSE)
rmedsem(mod, indep="Attractive", med="Appearance", dep="Muscle", seed=1)
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'cSEM' (N = 187)
#> Mediation effect: 'Attractive' -> 'Appearance' -> 'Muscle'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.083          0.083          0.083
#> Std. Err.                0.029          0.029          0.030
#> z-value                  2.847          2.853          2.773
#> p-value                  0.004          0.004          0.006
#> 95% CI          [0.026, 0.139] [0.026, 0.139] [0.031, 0.149]
#> Samples: bootstrap 1000
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'Attractive' -> 'Appearance' (X -> M) with B=0.200 and p=0.002
#>    STEP 2 - 'Appearance' -> 'Muscle' (M -> Y) with B=0.414 and p<0.001
#>    STEP 3 - 'Attractive' -> 'Muscle' (X -> Y) with B=0.001 and p=0.983
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'Attractive' -> 'Muscle' (X -> Y) with B=0.001 and p=0.983
#>             As the Bootstrap test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: total effect 0.084 is too small (< 0.2)
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.001 is not significant, p = 0.983
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.007, v(adj) = 0.006
```

## plssem

Models estimated with [plssem](https://kss2k.github.io/plssem/) (PLS-SEM
and consistent PLSc-SEM, also with interaction terms and ordinal
indicators) must be fitted with `bootstrap = TRUE`. The indirect effect
is tested with the Sobel, Delta and bootstrap methods, where the
bootstrap test uses the bootstrap samples of plssem. The number of
bootstrap samples is set with `boot.R`, and `boot.iseed` makes the
results reproducible.

### Example 1 (plssem)

``` r

library(plssem)

model.pls <- "
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  SelfEst  ~ OwnLook
  MentWell ~ OwnLook + SelfEst
"
fit <- pls(model.pls, data = rmedsem::mchoice, bootstrap = TRUE,
           boot.R = 500, boot.iseed = 2025)
rmedsem(fit, indep = "OwnLook", med = "SelfEst", dep = "MentWell")
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'plssem' (N = 1067)
#> Mediation effect: 'OwnLook' -> 'SelfEst' -> 'MentWell'
#> 
#>                          Sobel          Delta      Bootstrap
#> Indirect effect          0.316          0.316          0.316
#> Std. Err.                0.031          0.031          0.031
#> z-value                 10.280         10.316         10.272
#> p-value                 <0.001         <0.001         <0.001
#> 95% CI          [0.255, 0.376] [0.256, 0.376] [0.260, 0.376]
#> Samples: bootstrap 500
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnLook' -> 'SelfEst' (X -> M) with B=0.578 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.546 and p<0.001
#>    STEP 3 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.088 and p=0.054
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnLook' -> 'MentWell' (X -> Y) with B=0.088 and p=0.054
#>             As the Bootstrap test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.316/0.404) = 0.781
#>          Meaning that about 78% of the effect of 'OwnLook'
#>          on 'MentWell' is mediated by 'SelfEst'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.088 is not significant, p = 0.054
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.100, v(adj) = 0.099
```

### Example 2 (plssem, mediated moderation)

The interaction term of a latent interaction model can be used as the
independent variable:

``` r

model.int <- "
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  OwnPers  =~ smv_kind + smv_caring + smv_understanding +
              smv_make_laughh + smv_funny + smv_sociable
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  SelfEst  ~ OwnLook + OwnPers + OwnPers:OwnLook
  MentWell ~ OwnLook + SelfEst + OwnPers + OwnPers:OwnLook
"
fit.int <- pls(model.int, data = rmedsem::mchoice, bootstrap = TRUE,
               boot.R = 500, boot.iseed = 2025)
rmedsem(fit.int, indep = "OwnPers:OwnLook", med = "SelfEst", dep = "MentWell")
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'plssem' (N = 1067)
#> Mediation effect: 'OwnPers:OwnLook' -> 'SelfEst' -> 'MentWell'
#> 
#>                            Sobel            Delta        Bootstrap
#> Indirect effect           -0.052           -0.052           -0.052
#> Std. Err.                  0.015            0.015            0.015
#> z-value                   -3.526           -3.424           -3.373
#> p-value                   <0.001           <0.001           <0.001
#> 95% CI          [-0.080, -0.023] [-0.081, -0.022] [-0.087, -0.025]
#> Samples: bootstrap 500
#> Note: for Bootstrap, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'OwnPers:OwnLook' -> 'SelfEst' (X -> M) with B=-0.104 and p<0.001
#>    STEP 2 - 'SelfEst' -> 'MentWell' (M -> Y) with B=0.496 and p<0.001
#>    STEP 3 - 'OwnPers:OwnLook' -> 'MentWell' (X -> Y) with B=-0.016 and p=0.620
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Bootstrap, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'OwnPers:OwnLook' -> 'MentWell' (X -> Y) with B=-0.016 and p=0.620
#>             As the Bootstrap test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: total effect -0.068 is too small (< 0.2)
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.016 is not significant, p = 0.620
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.003, v(adj) = 0.002
```

## blavaan

### Example 1 (blavaan)

``` r

library(blavaan)
library(rmedsem)

mod.txt <- "
read ~ math
science ~ read + math
"
mod <- bsem(mod.txt, data=rmedsem::hsbdemo, 
            n.chains=3, burnin=500, sample=500, 
            seed=1,
            bcontrol = list(cores = 3, refresh = 0))
#> Computing post-estimation metrics (including lvs if requested)...
out <- rmedsem(mod, indep="math", med="read", dep="science")
print(out)
#> Posterior summary of indirect effect (standardized)
#> Model estimated with package 'blavaan' (N = 200)
#> Mediation effect: 'math' -> 'read' -> 'science'
#> 
#> Prior of the paths: normal(0,10)
#>                          Bayes
#> Indirect effect          0.249
#> Posterior SD             0.044
#> P(>0)                    1.000
#> P(<0)                    0.000
#> ER+                          ∞
#> ER-                          0
#> 95% CI          [0.168, 0.336]
#> Samples: posterior 1500
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.249/0.628) = 0.397
#>          Meaning that about 40% of the effect of 'math'
#>          on 'science' is mediated by 'read'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.249/0.379) = 0.657
#>          That is, the mediated effect is about 0.7 times as
#>          large as the direct effect of 'math' on 'science'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.062, v(adj) = 0.060
#>          Posterior mean(v) = 0.064, median(v) = 0.061
#>          95% CI [0.028, 0.113]
```

By default, the credible intervals are equal-tailed intervals. Highest
density intervals (HDI) can be requested with `hdi = TRUE` (requires the
[HDInterval](https://cran.r-project.org/package=HDInterval) package):

``` r

out.hdi <- rmedsem(mod, indep="math", med="read", dep="science", hdi=TRUE)
summary(out.hdi)
#> Mediation analysis: 'math' -> 'read' -> 'science'
#> Estimated with 'blavaan' (standardized), N = 200
#> 
#> Effects (95% HDI):
#>                  Estimate Post. SD P(>0) P(<0) Lower Upper
#> Indirect (Bayes)    0.249    0.044 1.000 0.000 0.167 0.334
#> Direct              0.379    0.062 1.000 0.000 0.256 0.501
#> Total               0.628    0.039 1.000 0.000 0.552 0.699
#> Posterior means, standard deviations and probabilities of a positive (P(>0))
#> and negative (P(<0)) effect.
#> 
#> 
#> Effect sizes:
#>   RIT = 0.397
#>   RID = 0.657
#>   Upsilon = 0.060
#>   Upsilon (unadj.) = 0.062
```

### Example 2 (blavaan)

``` r

model02 <- "
 # measurement model
   ind60 =~ x1 + x2 + x3
   dem60 =~ y1 + y2 + y3 + y4
   dem65 =~ y5 + y6 + y7 + y8
 # regressions
   dem60 ~ ind60
   dem65 ~ ind60 + dem60
"
mod <- bsem(model02, data=lavaan::PoliticalDemocracy, std.lv=TRUE,
            meanstructure=TRUE, n.chains=3, save.lvs=TRUE,
            burnin=1000, sample=1000, seed=1,
            bcontrol = list(cores = 3, refresh = 0))
#> Computing post-estimation metrics (including lvs if requested)...
rmedsem(mod, indep="ind60", med="dem60", dep="dem65")
#> Posterior summary of indirect effect (standardized)
#> Model estimated with package 'blavaan' (N = 75)
#> Mediation effect: 'ind60' -> 'dem60' -> 'dem65'
#> 
#> Prior of the paths: normal(0,10)
#>                          Bayes
#> Indirect effect          0.389
#> Posterior SD             0.096
#> P(>0)                    1.000
#> P(<0)                    0.000
#> ER+                       2999
#> ER-                   0.000333
#> 95% CI          [0.196, 0.571]
#> Samples: posterior 3000
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          (0.389/0.540) = 0.721
#>          Meaning that about 72% of the effect of 'ind60'
#>          on 'dem65' is mediated by 'dem60'
#>    RID = (|Indirect effect| / |Direct effect|)
#>          (0.389/0.151) = 2.580
#>          That is, the mediated effect is about 2.6 times as
#>          large as the direct effect of 'ind60' on 'dem65'
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.152, v(adj) = 0.143
#>          Posterior mean(v) = 0.161, median(v) = 0.151
#>          95% CI [0.038, 0.326]
```
