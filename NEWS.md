# rmedsem 1.2.0

The package was restructured so that all computations are generic, following
the comments of the editor of the Journal of Statistical Software.

## Breaking changes

* `rmedsem()` is no longer an S3 generic. It is a single function that runs
  the same steps for all models; the methods `rmedsem.lavaan()`,
  `rmedsem.blavaan()`, `rmedsem.cSEMResults()`, `rmedsem.modsem()`,
  `rmedsem.PlsModel()` and `rmedsem.default()` were removed. Calls with
  named arguments work as before.
* The order of the arguments of `rmedsem()` after `effect.size` is now the
  same for all models: `standardized`, `mcreps`, `ci.two.tailed`,
  `moderator`, `inference`, `primary`, `hdi`, `seed`. Calls that pass these
  arguments by position must be changed for `modsem` (`moderator` was
  first), `cSEM` (`nbootstrap`, `ci.two.tailed`, `seed`), `blavaan`
  (`ci.two.tailed`, `hdi`) and `plssem` (`mcreps`, `ci.two.tailed`); calls
  for `lavaan` models are not affected.
* All results have the single class `"rmedsem"`. The classes
  `rmedsem_lavaan`, `rmedsem_cSEM`, `rmedsem_blavaan`, `rmedsem_modsem` and
  `rmedsem_plssem` and the methods `print.rmedsem_blavaan()` and
  `print.rmedsem_modsem()` were removed; `print.rmedsem()` prints posterior
  summaries and moderation effects where present.
* The total effect is tested with the same method as the indirect effect for
  the Zhao, Lynch & Chen approach (`zlc.method`) for all backends, and its
  estimate is the point estimate a * b + c. For `lavaan` and `modsem`, the
  estimate was the mean of the Monte-Carlo samples before.
* The z-value of the Monte-Carlo test is based on the point estimate of the
  indirect effect (before: the mean of the Monte-Carlo samples), as for the
  bootstrap test. The Monte-Carlo samples are drawn from the joint
  distribution of all paths, so Monte-Carlo results differ from rmedsem 1.1.1
  within Monte-Carlo error for a given seed.
* cSEM: the bootstrap test of the indirect effect is computed from the
  bootstrap samples of the paths instead of being read from cSEM's table of
  indirect effects. The estimates, standard errors and intervals are
  unchanged.
* modsem: the index of moderated mediation and the total moderation effect
  have percentile intervals from the Monte-Carlo samples (before:
  normal-theory intervals). Moderation paths that are not in the model have
  a p-value of `NA` (before: 0).
* `summary()` returns `p.threshold = NULL` if the type of mediation was not
  classified (e.g., for `blavaan`).
* The Zhao, Lynch & Chen approach decides whether the indirect effect is
  significant by whether the interval of its test at level `1 - p.threshold`
  excludes zero. For the Monte-Carlo and bootstrap tests this is the
  percentile interval; before, it was the p-value, which for these methods is
  a normal approximation and could contradict the printed interval when the
  distribution of a * b is skewed. Results with the Sobel and delta tests are
  unchanged. The decisions are stored in the new element `significant`.
* If the model has other directed paths from X to Y than X -> Y and
  X -> M -> Y (e.g. through a second mediator), `rmedsem()` warns that the
  reported total effect is a * b + c for the selected mediator only. These
  paths are stored in the new element `other.routes`; RIT is then not
  interpreted, `summary()` labels the total effect, and the effect plot is
  not available.
* RIT is the signed ratio indirect / (indirect + direct) (before: the ratio
  of the absolute values). It is not interpreted (printed output, `summary()`,
  warning of `RIT()`) if the indirect and direct effects have opposite signs
  (competitive mediation), where it is not a proportion of the total effect.
  The rule that RIT is not interpreted for a total effect below 0.2 uses the
  standardized total effect also for unstandardized results, so that it does
  not depend on the units of X and Y. RIT and RID are `NA` (not `Inf` or
  `NaN`) if their denominator is zero.
* `plot(type = "effect")` is a bar chart of the indirect, direct and total
  effects with their signs, in colour-blind safe colours (before: a pie
  chart of the absolute indirect and direct effects, which could contradict
  its caption for effects with opposite signs). It no longer requires the
  effect sizes RIT and RID; the caption reports RIT only where it can be
  interpreted.
* Bayesian models are recognized by their posterior draws, not by the name
  of the inference method: the frequentist tests (`"sobel"`, `"delta"`,
  `"montc"`, `"boot"`) give an error for them (before, they were computed
  from posterior summaries and used for the Baron & Kenny and Zhao, Lynch &
  Chen classifications), and no classification is done also with
  user-defined methods. The new element `posterior` of the result is `TRUE`
  for Bayesian models. RID is interpreted for Bayesian models if the
  credible interval of the direct effect excludes zero (before: if the
  posterior probability of the opposite sign was below `p.threshold`).
* Moderated mediation: the default of `standardized` is now `NULL`, which is
  `TRUE` without and `FALSE` with a `moderator`; `standardized = TRUE` with a
  moderator gives a warning, because standardized moderation effects depend
  on how the interaction terms are standardized. The documentation and
  printed output state that the moderation of the indirect effect is
  IE(1) - IE(0), the change if W increases from 0 to 1, and that the other
  effects are those at W = 0. If both a and b are moderated, the slope of the
  indirect effect at W = 0 is reported in addition (new element
  `moderation$indirect.slope` and effect `index.slope` of `med_effects()`).
* The type of mediation is `"indeterminate"` if a test needed for the
  decision is not available (e.g. a missing p-value), with the missing test
  in the output. Before, a missing p-value counted as not significant.
* The printed conclusions are worded as classifications ("classified as
  partial mediation", "no evidence of mediation") instead of "there is no
  mediation" or "the mediation is complete", and the Baron and Kenny
  approach is described as adapted for SEM by Iacobucci et al. (2007).
* `print()` shows the sample size, the interval level (e.g. "95% CI"), the
  numbers of Monte-Carlo, bootstrap and posterior samples, the threshold,
  and for moderated mediation the moderator value (0) of the reported
  effects. `digits` applies to all sections, and p-values have the same
  format everywhere (never `p = 0.000`).
* `summary()`, `coef()`, `confint()` and `as.data.frame()` contain the
  moderation effects (`indirect.moderation`, `indirect.slope`,
  `direct.moderation`, `total.moderation`); `as.data.frame()` has a new
  column `effect`. For Bayesian models, `summary()` prints posterior SDs and
  P(>0) and P(<0) instead of "Std. Err.", "z-value" and "p-value".
* The coefficient plot has one row per estimate (before, the estimates of
  many methods could overlap), shows the interval level and whether the
  effects are standardized, and uses colour-blind safe colours.
* All Monte-Carlo results of one analysis (indirect, total and moderation
  effects) are computed from the same Monte-Carlo draws.
  `med_test_montecarlo()` has a new argument `theta` for draws made
  beforehand.
* The primary method, used for the Zhao, Lynch & Chen approach, the effect
  sizes and the total and moderation effects, no longer depends on the
  order of `inference`: by default, it is the last user-defined method,
  otherwise the first of `"bayes"`, `"boot"`, `"montc"`, `"delta"` and
  `"sobel"`. The new argument `primary` selects it. The total and moderation
  effects are never tested with the Sobel test, which ignores the
  covariances of the paths; if `"sobel"` is the primary method, they are
  tested with the delta method (new element `effect.method`).
* Test functions can have the attributes `framework` (`"frequentist"` or
  `"bayesian"`; no classification for a Bayesian primary method) and
  `interval` (stored in the new element `intervals`; the printed note on
  percentile intervals uses it).
* The results of `med_estimates()` are checked: finite estimates,
  non-negative standard errors, p-values in [0, 1], rows in the order of
  the requested paths, and a symmetric variance-covariance matrix whose
  diagonal is the squared standard errors (before, the diagonal was
  overwritten). Upsilon gives an error if the model does not provide
  standardized estimates.

## Bug fixes

* blavaan: the printed prior is the prior of each mediation path from the
  parameter table (new element `prior$paths`); before, blavaan's default
  prior of regression coefficients was printed also when a path had its own
  prior.
* Convergence is checked in the same way for all backends: blavaan warns
  for a single chain, R-hat values that are missing or above 1.05, and
  effective sample sizes below 100 (before, a missing R-hat gave an error
  and the effective sample size was not checked); cSEM and plssem warn for
  non-converged or inadmissible solutions, modsem for non-converged models.
* Arguments in `...` that no extractor of the model's class uses (e.g.
  `nbootstrap` for a lavaan model) give a warning instead of being silently
  ignored, as does `hdi = TRUE` for models without posterior draws. `digits`
  and `indent` of the print methods are bounded, and `med_estimates()` has
  a default method with a clear error.
* blavaan: the standardized posterior is computed once per analysis
  (`med_prepare()`), which halves the run time.
* Failed or inadmissible bootstrap samples are reported: the result stores
  the number of requested samples (`nboot.requested`) and of usable samples
  (`nboot`), and a warning is given if fewer than 90% are usable. cSEM drops
  inadmissible bootstrap samples; with its default disattenuation (PLSc),
  this can be more than half of them (e.g. 72% for the `PoliticalDemocracy`
  model), which went unnoticed before.
* lavaan and blavaan: if the mediator or the dependent variable is ordered
  (categorical), a warning says that the paths are effects on its latent
  response variable. The supported variable types are documented in
  `?rmedsem` (section 'Variable types') and the README.
* cSEM: moderated mediation works with interaction terms in cSEM's notation
  (`X.W`); before, the moderator was reported as having no interaction term.
* Paths of the mediation model that are fixed to a value give a clear error
  for all backends (lavaan, blavaan and modsem report fixed paths in the new
  optional column `free` of `med_structure()`; for other backends a
  standard error of zero is taken as a fixed path). Before, modsem and
  moderation paths in lavaan gave obscure errors.
* lavaan models fitted with `se = "none"` give the error that rmedsem()
  needs standard errors.
* Interaction terms are looked up among the predictors of their outcome
  only. The names `X:W` and `W:X` are preferred over the concatenated
  names `XW` and `WX` (product-indicator models of modsem); before, the
  concatenated names were preferred, so that a variable called e.g. `XW`
  could be taken for the interaction. If both orders are in the model, the
  term is ambiguous and an error is given.
* lavaan with `se = "bootstrap"`: the variance-covariance matrix of the
  standardized paths combined the bootstrap standard errors (diagonal) with
  covariances from the delta-method transformation of the unstandardized
  bootstrap covariances. It is now computed from the standardized bootstrap
  samples, like lavaan's standard errors; this changes the delta and
  Monte-Carlo results for such fits slightly.
* lavaan: in models with equality constraints (the same label on several
  paths), the variance-covariance matrix of the paths was looked up by
  label, so that the same parameter was used twice and the standard errors
  of the delta method (and the Monte-Carlo draws) were wrong. The paths are
  now looked up by their position among the free parameters.
* modsem: multi-group and multilevel models are rejected; before, the
  results of the first group were reported. Generally, a path that appears
  more than once in a model's parameter table gives an error.
* modsem: the variance-covariance matrix of standardized paths is now the
  joint one. Before, the covariance matrix of the unstandardized estimates
  was rescaled to the standardized standard errors, which kept the
  correlations of the unstandardized estimates; this changed the standard
  errors of the delta and Monte-Carlo tests (for an LMS model of
  the `mchoice` data with an interaction, the correlation of the standardized a and b paths is 0.16,
  not 0.003). Product-indicator models (e.g. `method = "dblcent"`) now use
  the standardized estimates and variance-covariance matrix of the
  underlying lavaan model, LMS and QML models those of
  `modsem::standardize_model()`. Missing entries of the variance-covariance
  matrix give an error instead of being set to zero, and equality-
  constrained paths are handled as for lavaan (for standardized LMS and QML
  estimates they give an error).
* User-defined inference methods cannot use the names of elements of the
  result (e.g. `med.data`, `prior`, `ci.level`) or of built-in methods; before,
  such names could overwrite parts of the result.
* `effect_gradient()` (and so the Sobel and delta tests) gives an error for
  gradients without names, with unknown names or with non-finite values;
  before, an unnamed gradient gave a standard error of 0.
* The exported test functions check `level`, `est` and `draws`. `mcreps`
  must be at least 2.
* lavaan: a fixed path X -> M, M -> Y or X -> Y gives a clear error instead
  of "subscript out of bounds".

## New features

* New argument `seed` of `rmedsem()` for its own simulations (Monte-Carlo
  samples and the bootstrap of cSEM models). The state of R's random number
  generator is restored afterwards, and the seed is stored in the result.
* Access to internal structures of cSEM and plssem objects is checked, so
  that a change in these packages gives a clear error.
* Backends are defined by extractor generics (`?"rmedsem-backends"`):
  `med_structure()` and `med_estimates()` (required), and `med_draws()`,
  `med_check()`, `med_prepare()` and `med_nobs()` (optional). A new
  estimation package is supported by writing methods for its model class.
* The tests are exported functions with a common signature
  (`?"rmedsem-inference"`): `med_test_sobel()`, `med_test_delta()`,
  `med_test_montecarlo()`, `med_test_bootstrap()` and `med_test_posterior()`.
  Effects are functions of the path coefficients (`med_effect()`,
  `med_effects()`).
* New argument `inference` of `rmedsem()` to choose the tests of the
  indirect effect, including user-defined test functions (e.g.,
  `inference = list("sobel", "delta", qb = my_test)`).
* lavaan: models fitted with `se = "bootstrap"` are tested with the
  nonparametric bootstrap of lavaan (standardized or unstandardized).
* Moderated mediation (`moderator`) works for all backends whose models
  contain the interaction terms, e.g. `plssem` models and `lavaan` models
  with product-indicator latent variables.
* The type of mediation is computed once and stored in
  `res$classification`.
* New vignettes "Get started with rmedsem", "Methods in rmedsem" (assumptions,
  tests, decision rules, effect sizes) and "Adding a backend and an inference
  method".

## Bug fixes

* modsem: unstandardized estimates of models estimated with the
  product-indicator approach (`modsem_pi`) did not work.

# rmedsem 1.1.1

* New backend for PLS-SEM and PLSc-SEM models estimated with [plssem](https://kss2k.github.io/plssem/)  

# rmedsem 1.1.0

## Breaking changes

* `summary()` returns a `summary.rmedsem` object 
* `as.data.frame()` returns a plain data frame 
* `rmedsem()` stops with an error for models that previously ran but gave
  wrong or empty results
* `ci.two.tailed` now determines all intervals
* blavaan: the direct effect's `pval` is now the posterior probability of the
  opposite sign
* `mcreps` defaults to 5000 and is no longer raised to the sample size
* RID is not reported if the direct effect is not
  significant; `RIT()` warns if the total effect is too small

## New features

* `summary()` method
* New methods `coef()`, `confint()` and `nobs()` for `rmedsem` objects.
* `rmedsem.blavaan()` gains `ci.two.tailed` and `hdi` (highest-density intervals)
* Printing is now an extensible S3 method system
* Result objects gain the elements `zlc.method`
* All exported functions check their arguments and stop with informative
  messages
* lavaan: a warning is given if the model did not converge.
* cSEM: new `seed` argument; results are reproducible with `set.seed()`

## Bug fixes

* lavaan and modsem models with labelled regression paths (e.g.,
  `read ~ a*math`) now work 
* blavaan: the rows of the printed table were shifted relative to their
  labels 
* modsem: the moderation effects are printed in causal direction
* cSEM: the bootstrap interval of the indirect effect was taken from the incorrect row
* `digits` and `indent` are passed correctly to the effect-size output.
* `plot_coef()` no longer emits a `position_dodge()` warning
* Very small p-values are no longer printed as `0`
* `plot_effect()` title and caption are wrapped to fit small figures
* `summary()` and `plot_effect()` flag RIT and RID values that should not be
  interpreted
* Clearer printed output
* Dependencies on dplyr and purrr removed

## Documentation

* Help pages were merged into a compact set: `?rmedsem`, `?rmedsem-methods`, `?effect-sizes` and `?plot.rmedsem` 
* Examples for all backends
* Corrected and completed the documentation of the datasets (incl. sources
  and response scales)
* New article "Working with the results"
* Added CRAN badge to README

# rmedsem 1.0.0

* Initial CRAN release.
* Support for mediation analysis with lavaan (CB-SEM), cSEM (PLS-SEM),
  blavaan (Bayesian SEM), and modsem (moderated mediation).
* Implements Baron and Kenny (1986) and Zhao, Lynch & Chen (2010) approaches.
* Reports indirect effects via Sobel, Delta, and Monte-Carlo methods.
* Effect size measures: RIT and RID.
* Summary and plot methods for results.
* Fix standard error calculation for standardized coefficients in
  rmedsem.lavaan and rmedsem.modsem (contributed by Kjell Slupphaug).
* New `ci.two.tailed` parameter for configurable confidence interval width.
