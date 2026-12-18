# Get started with rmedsem

This vignette goes through a first mediation analysis step by step. It
uses a small model with observed variables. Models with latent variables
work in the same way.

## Fit the model

We use the `hsbdemo` data, which are included in `rmedsem`. Mathematical
skills (`math`) predict the performance in science (`science`) directly,
and indirectly through the ability to read (`read`):

- X, the independent variable: `math`
- M, the mediator: `read`
- Y, the dependent variable: `science`

The model is first fitted with an estimation package, here **lavaan**.
It must contain the paths X -\> M, M -\> Y and X -\> Y:

``` r

library(rmedsem)

model <- "
  read ~ math
  science ~ read + math
"
fit <- lavaan::sem(model, data = hsbdemo)
```

X can be continuous or binary. M and Y must be continuous (observed or
latent). Check the fit of the model with the functions of the estimation
package before you interpret the mediation analysis. This is not
possible for the model above: it has zero degrees of freedom and
therefore fits any data perfectly. Models with latent variables or
further restrictions can be tested.

## Run the mediation analysis

[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
takes the fitted model and the names of the three variables. The `seed`
makes the Monte-Carlo test reproducible:

``` r

out <- rmedsem(fit, indep = "math", med = "read", dep = "science", seed = 1)
summary(out)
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

The summary has three parts:

- **Effects.** The indirect effect is the product of the paths X -\> M
  and M -\> Y. It is tested with three methods, which have the same
  estimate but different standard errors and intervals. The total effect
  is the sum of the indirect and the direct effect.
- **Type of mediation** according to two procedures: Baron and Kenny, as
  adapted for SEM by Iacobucci et al. (2007), and Zhao, Lynch and Chen
  (2010). The types summarize significance tests and do not prove a
  causal process.
- **Effect sizes.** RIT is the ratio of the indirect to the total
  effect, RID the ratio of the indirect to the direct effect, and
  Upsilon the variance in Y that is explained indirectly by X through M.

Printing the object shows how the procedures come to their result:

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

## Extract the estimates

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

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
[`RIT()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md),
[`RID()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md),
[`Upsilon()`](https://ihrke.github.io/rmedsem/reference/effect-sizes.md)
and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) give
further access to the results.

## Main options

| Argument | Use |
|:---|:---|
| `standardized = FALSE` | effects in the original units of the variables |
| `approach = "zlc"` or `"bk"` | only one of the two procedures |
| `ci.two.tailed = 0.9` | another level of the intervals |
| `inference` | the tests of the indirect effect |
| `primary` | the test that is used for the Zhao, Lynch & Chen approach and for the total effect |
| `moderator` | moderated mediation |

For example, the delta method instead of the Monte-Carlo test:

``` r

out <- rmedsem(fit, indep = "math", med = "read", dep = "science",
               inference = c("sobel", "delta"), primary = "delta")
confint(out)
#>              2.5 %    97.5 %
#> indirect 0.1604214 0.3408105
#> direct   0.2531357 0.5070988
#> total    0.5560373 0.7054290
```

`inference` also accepts your own test functions, see
[`vignette("extending", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/extending.md).

## Several mediators or outcomes

One call analyses one mediator and one outcome. For a model with several
pathways, call
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) once
for each. If there are other paths from X to Y in the model, for example
through a second mediator,
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md)
warns that the reported total effect contains only the selected one.

## Next steps

- [`vignette("technical_details", package = "rmedsem")`](https://ihrke.github.io/rmedsem/articles/technical_details.md)
  describes the assumptions, tests, decision rules and effect sizes.
- The [website](https://ihrke.github.io/rmedsem/) has examples for the
  other estimation packages (**cSEM**, **plssem**, **blavaan**,
  **modsem**) and for moderated mediation.
