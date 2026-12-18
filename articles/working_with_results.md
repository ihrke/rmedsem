# Working with the results

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
returns an object of class `rmedsem`. Besides printing it, there are
several functions to summarize the results, extract estimates for
further processing, and visualize them. We use the simple mediation
model from the [Get
started](https://ihrke.github.io/rmedsem/articles/rmedsem.md) vignette
as an example:

``` r

library(rmedsem)

mod.txt <- "
  read ~ math
  science ~ read + math
"
mod <- lavaan::sem(mod.txt, data = hsbdemo)
out <- rmedsem(mod, indep = "math", med = "read", dep = "science", seed = 1)
```

## Detailed output and compact summary

Printing the object gives a detailed, step-by-step description of the
tests of the indirect effect and of the Baron & Kenny and Zhao, Lynch &
Chen approaches:

``` r

out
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

[`summary()`](https://rdrr.io/r/base/summary.html) condenses the same
results into a table of the indirect (for each estimation method),
direct and total effects, the resulting type of mediation and the effect
sizes:

``` r

s <- summary(out)
s
#> Mediation analysis: 'math' -> 'read' -> 'science'
#> Estimated with 'lavaan' (standardized), N = 200
#> 
#> Effects (95% CI):
#>                        Estimate Std. Err. z-value p-value Lower Upper
#> Indirect (Sobel)          0.251     0.046   5.501  <0.001 0.161 0.340
#> Indirect (Delta)          0.251     0.046   5.446  <0.001 0.160 0.341
#> Indirect (Monte-Carlo)    0.251     0.045   5.513  <0.001 0.161 0.342
#> Direct                    0.380     0.065   5.867  <0.001 0.253 0.507
#> Total                     0.631     0.039  16.235  <0.001 0.553 0.707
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

The summary is itself an object whose elements can be used in further
analyses, e.g., the type of mediation or the table of effects:

``` r

s$mediation
#> $bk
#> [1] "partial"
#> 
#> $zlc
#> [1] "complementary"
s$effects
#>     effect method  estimate         se      zval         pval     lower
#> 1 indirect  sobel 0.2506159 0.04556196  5.500552 3.786031e-08 0.1613161
#> 2 indirect  delta 0.2506159 0.04601847  5.445986 5.151917e-08 0.1604214
#> 3 indirect  montc 0.2506159 0.04545689  5.513266 3.522346e-08 0.1610119
#> 4   direct   <NA> 0.3801172 0.06478771  5.867119 4.434311e-09 0.2531357
#> 5    total   <NA> 0.6307332 0.03885086 16.234728 2.865147e-59 0.5529301
#>       upper
#> 1 0.3399157
#> 2 0.3408105
#> 3 0.3418282
#> 4 0.5070988
#> 5 0.7065849
```

## Extracting estimates

The standard extractor functions
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`confint()`](https://rdrr.io/r/stats/confint.html) and
[`nobs()`](https://rdrr.io/r/stats/nobs.html) work for `rmedsem`
objects:

``` r

coef(out)
#>  indirect    direct     total 
#> 0.2506159 0.3801172 0.6307332
confint(out)
#>              2.5 %    97.5 %
#> indirect 0.1610119 0.3418282
#> direct   0.2531357 0.5070988
#> total    0.5529301 0.7065849
nobs(out)
#> [1] 200
```

The indirect effect is estimated with several methods (here Sobel, Delta
and Monte-Carlo). They share the same point estimate but differ in their
standard errors and intervals. By default,
[`coef()`](https://rdrr.io/r/stats/coef.html) and
[`confint()`](https://rdrr.io/r/stats/confint.html) use the method that
also underlies the Zhao, Lynch & Chen approach (Monte-Carlo for `lavaan`
and `modsem`, bootstrap for `cSEM`, `plssem` and `lavaan` models fitted
with bootstrap, and the posterior for `blavaan`; it can be changed with
the argument `primary` of
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)).
Use the `method` argument to choose a different one:

``` r

confint(out, parm = "indirect", method = "sobel")
#>              2.5 %    97.5 %
#> indirect 0.1613161 0.3399157
```

The level of all intervals is set when calling
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) with
the `ci.two.tailed` argument:

``` r

out90 <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 ci.two.tailed = 0.90, seed = 1)
confint(out90)
#>                5 %      95 %
#> indirect 0.1770563 0.3267681
#> direct   0.2735509 0.4866835
#> total    0.5657566 0.6941243
```

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
the estimates of the indirect effect for all methods as a data frame:

``` r

as.data.frame(out)
#>   package   effect method      coef         se     zval         pval     lower
#> 1  lavaan indirect  sobel 0.2506159 0.04556196 5.500552 3.786031e-08 0.1613161
#> 2  lavaan indirect  delta 0.2506159 0.04601847 5.445986 5.151917e-08 0.1604214
#> 3  lavaan indirect  montc 0.2506159 0.04545689 5.513266 3.522346e-08 0.1610119
#>       upper
#> 1 0.3399157
#> 2 0.3408105
#> 3 0.3418282
```

For moderated mediation,
[`summary()`](https://rdrr.io/r/base/summary.html),
[`coef()`](https://rdrr.io/r/stats/coef.html),
[`confint()`](https://rdrr.io/r/stats/confint.html) and
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) also
contain the moderation effects.

## Effect sizes

The effect sizes are available through dedicated functions:

``` r

RIT(out)      # ratio of indirect to total effect
#> [1] 0.3973407
RID(out)      # ratio of indirect to direct effect
#> [1] 0.6593122
Upsilon(out)  # variance in 'science' explained indirectly by 'math' via 'read'
#> [1] 0.06073778
Upsilon(out, adjusted = FALSE)
#> [1] 0.06280834
```

## Plots

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) shows a
coefficient plot of the indirect (for each method), direct and total
effects, or a bar chart of the indirect, direct and total effects:

``` r

plot(out)
```

![](working_with_results_files/figure-html/unnamed-chunk-10-1.png)

``` r

plot(out, type = "effect")
```

![](working_with_results_files/figure-html/unnamed-chunk-11-1.png)

## Bayesian models: equal-tailed intervals or HDI

For models estimated with `blavaan`, the intervals are credible
intervals computed from the posterior samples. By default, these are
equal-tailed intervals (the 2.5% and 97.5% quantiles for
`ci.two.tailed = 0.95`). Set `hdi = TRUE` to obtain highest density
intervals (HDI) instead, which requires the
[HDInterval](https://cran.r-project.org/package=HDInterval) package:

``` r

library(blavaan)
bmod <- bsem(mod.txt, data = hsbdemo, n.chains = 3, burnin = 500, sample = 500,
             seed = 1, bcontrol = list(cores = 3, refresh = 0))
```

``` r

out.ci  <- rmedsem(bmod, indep = "math", med = "read", dep = "science")
out.hdi <- rmedsem(bmod, indep = "math", med = "read", dep = "science",
                   hdi = TRUE)

confint(out.ci)
#>              2.5 %    97.5 %
#> indirect 0.1681940 0.3355641
#> direct   0.2515016 0.4980399
#> total    0.5430250 0.6951172
confint(out.hdi)
#>              lower     upper
#> indirect 0.1674076 0.3335504
#> direct   0.2564541 0.5011765
#> total    0.5520472 0.6994794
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
