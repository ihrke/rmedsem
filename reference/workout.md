# Fitness Center Survey Data from Trondheim

Data from a survey among the members of a fitness center in Trondheim,
Norway. Participants rated how important different reasons for working
out are to them and how well two physical features describe them. All
items except `age` are measured on a scale from 1 to 6. The data contain
missing values; 187 of the 246 rows are complete.

## Usage

``` r
workout
```

## Format

### `workout`

A data frame with 246 rows and 12 columns:

- age:

  Age in years

- lweight:

  How important is the following to you to work out: to lose weight,
  \[1\] not important at all - \[6\] very important

- calories:

  How important is the following to you to work out: to burn calories,
  \[1\] not important at all - \[6\] very important

- cweight:

  How important is the following to you to work out: to control my
  weight, \[1\] not important at all - \[6\] very important

- body:

  How important is the following to you to work out: to have a good
  body, \[1\] not important at all - \[6\] very important

- appear:

  How important is the following to you to work out: to improve my
  appearance, \[1\] not important at all - \[6\] very important

- attract:

  How important is the following to you to work out: to look more
  attractive, \[1\] not important at all - \[6\] very important

- muscle:

  How important is the following to you to work out: to develop my
  muscles, \[1\] not important at all - \[6\] very important

- strength:

  How important is the following to you to work out: to get stronger,
  \[1\] not important at all - \[6\] very important

- endur:

  How important is the following to you to work out: to increase my
  endurance, \[1\] not important at all - \[6\] very important

- face:

  How well does the following describe you as a person: attractive face,
  \[1\] very badly - \[6\] very well

- sexy:

  How well does the following describe you as a person: sexy, \[1\] very
  badly - \[6\] very well

## Source

Survey among the members of a fitness center in Trondheim, Norway.

## Examples

``` r
str(workout)
#> tibble [246 × 12] (S3: tbl_df/tbl/data.frame)
#>  $ age     : num [1:246] 43 36 20 44 29 30 20 43 21 46 ...
#>  $ lweight : num [1:246] 3 3 1 4 5 1 5 4 6 NA ...
#>  $ calories: num [1:246] 4 3 1 4 5 1 5 4 6 NA ...
#>  $ cweight : num [1:246] 4 5 1 4 5 1 5 5 6 NA ...
#>  $ body    : num [1:246] 3 4 4 4 5 5 5 2 6 NA ...
#>  $ appear  : num [1:246] 2 1 4 2 5 5 5 2 6 NA ...
#>  $ attract : num [1:246] 2 1 4 1 5 5 5 1 6 NA ...
#>  $ muscle  : num [1:246] 3 1 6 1 3 5 5 1 6 NA ...
#>  $ strength: num [1:246] 2 5 6 4 4 5 5 4 6 NA ...
#>  $ endur   : num [1:246] 4 5 1 5 4 1 5 5 6 NA ...
#>  $ face    : num [1:246] 3 3 NA 3 3 NA 4 1 3 NA ...
#>  $ sexy    : num [1:246] 2 3 NA 3 2 NA NA 1 1 NA ...

mod.txt <- "
  Attractive =~ face + sexy
  Appearance =~ body + appear + attract
  Muscle     =~ muscle + strength + endur
  Appearance ~ Attractive + age
  Muscle     ~ Appearance + Attractive + age
"
mod <- lavaan::sem(mod.txt, data = workout)
rmedsem(mod, indep = "Attractive", med = "Appearance", dep = "Muscle")
#> Significance testing of indirect effect (standardized)
#> Model estimated with package 'lavaan' (N = 189)
#> Mediation effect: 'Attractive' -> 'Appearance' -> 'Muscle'
#> 
#>                          Sobel          Delta    Monte-Carlo
#> Indirect effect          0.077          0.077          0.077
#> Std. Err.                0.034          0.035          0.036
#> z-value                  2.245          2.222          2.170
#> p-value                  0.025          0.026          0.030
#> 95% CI          [0.010, 0.145] [0.009, 0.146] [0.016, 0.157]
#> Samples: Monte-Carlo 5000
#> Note: for Monte-Carlo, the p-value is a normal approximation and the CI a
#> percentile interval.
#> 
#> Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)
#> (significant: p < 0.05)
#>    STEP 1 - 'Attractive' -> 'Appearance' (X -> M) with B=0.190 and p=0.012
#>    STEP 2 - 'Appearance' -> 'Muscle' (M -> Y) with B=0.409 and p<0.001
#>    STEP 3 - 'Attractive' -> 'Muscle' (X -> Y) with B=0.002 and p=0.985
#>             As STEP 1, STEP 2 and the Sobel test above are significant and STEP
#>             3 is not, the mediation is classified as complete (a nonsignificant
#>             direct effect does not show that it is zero).
#> 
#> Zhao, Lynch & Chen's approach to testing mediation
#> Test of the indirect effect: Monte-Carlo, significant if its 95% CI excludes 0;
#> direct effect significant if p < 0.05
#>    STEP 1 - 'Attractive' -> 'Muscle' (X -> Y) with B=0.002 and p=0.985
#>             As the Monte-Carlo test above is significant and STEP 1 is not, the
#>             mediation is classified as indirect-only (full) mediation.
#> 
#> Effect sizes
#>    RIT = (Indirect effect / Total effect)
#>          RIT is not reported: total effect 0.079 is too small (< 0.2)
#>    RID = (|Indirect effect| / |Direct effect|)
#>          RID is not reported: direct effect 0.002 is not significant, p = 0.985
#>    Upsilon (v) = Variance in Y explained indirectly by X through M
#>          v(unadj) = 0.006, v(adj) = 0.005
#> 
```
