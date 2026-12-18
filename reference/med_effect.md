# Effects of a Mediation Model

These functions are the developer interface of the package. They are
used by
[`rmedsem()`](https://ihrke.github.io/rmedsem/reference/rmedsem.md) and
are not needed to run an analysis.

## Usage

``` r
med_effect(name, fun, gradient = NULL)

med_effects()

effect_gradient(effect, theta)
```

## Arguments

- name:

  a string, the name of the effect

- fun:

  a function of one argument, a list (or data frame) of path
  coefficients with elements named by their role (see Details); returns
  the effect (a numeric vector with one element per row of a data frame)

- gradient:

  `NULL` or a function of the same argument returning the named vector
  of partial derivatives of `fun` (elements for roles not given are
  zero). If `NULL`, the gradient is computed numerically.

- effect:

  a `med_effect` object

- theta:

  a named numeric vector of path coefficients

## Value

`med_effect()` returns an object of class `med_effect`, a list with
elements `name`, `fun` and `gradient`. Its element `fun` accepts a named
numeric vector of path coefficients (returning a single value) or a
matrix with named columns, one row per draw (returning one value per
draw). `med_effects()` returns a named list of the built-in effects.

`effect_gradient()` returns the gradient of `effect` at `theta`, a
numeric vector named like `theta`.

## Details

An effect is a function of the path coefficients, together with its
gradient. Effects are passed to the test functions (see
[rmedsem-inference](https://ihrke.github.io/rmedsem/reference/rmedsem-inference.md)).

The path coefficients are named by their role in the model: `a` (X -\>
M), `b` (M -\> Y) and `c` (X -\> Y), and for moderated mediation with
moderator W, `a3` (X:W -\> M), `b3` (M:W -\> Y) and `c3` (X:W -\> Y).
The built-in effects are

- `indirect`:

  a \* b

- `direct`:

  c

- `total`:

  a \* b + c

- `index`:

  a \* b3 + a3 \* b + a3 \* b3, the change of the indirect effect if W
  increases from 0 to 1: with the conditional indirect effect IE(w) =
  (a + a3 w)(b + b3 w), this is IE(1) - IE(0). If only one of the paths
  a and b is moderated, it is the index of moderated mediation (Hayes,
  2015), the same for every change of W by one unit. If both are
  moderated, IE(w) is quadratic in w and the change depends on the value
  of W.

- `index.slope`:

  a \* b3 + a3 \* b, the slope of IE(w) at w = 0 (the same as `index` if
  only one of a and b is moderated)

- `total.moderation`:

  the index plus c3, the corresponding change of the total effect

## Examples

``` r
ind <- med_effects()$indirect
theta <- c(a = 0.5, b = 0.4, c = 0.2)
ind$fun(theta)
#> [1] 0.2
effect_gradient(ind, theta)
#>   a   b   c 
#> 0.4 0.5 0.0 

# a user-defined effect, e.g. the proportion mediated
pm <- med_effect("prop.mediated", function(p) p$a * p$b / (p$a * p$b + p$c))
pm$fun(theta)
#> [1] 0.5
effect_gradient(pm, theta)
#>      a      b      c 
#>  0.500  0.625 -1.250 
```
