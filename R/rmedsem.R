# Suppress R CMD check NOTEs for NSE variables used in ggplot2
utils::globalVariables(c(
  "package", "method", "effect", "coef", "lower", "upper",
  "eff", "value", "label"
))

#' Mediation Analysis for Structural Equation Models
#'
#' Tests the indirect effect of an independent variable X on a dependent
#' variable Y through a mediator M in a fitted structural equation model
#' (SEM), and determines the type of mediation using the approach of Baron
#' and Kenny (1986), as adapted for SEM by Iacobucci et al. (2007), and/or
#' the approach of Zhao, Lynch & Chen (2010). Models estimated with
#' \pkg{lavaan} (covariance-based SEM), \pkg{cSEM} and \pkg{plssem}
#' (PLS-SEM), \pkg{blavaan} (Bayesian SEM) and \pkg{modsem} (models with
#' latent interactions) are supported; further packages can be added (see
#' [rmedsem-backends]). The model must contain the regression paths X -> M,
#' M -> Y and X -> Y.
#'
#' `rmedsem()` runs the same steps for all models:
#' 1. The model is checked and the paths X -> M (a), M -> Y (b) and X -> Y
#'    (c) and, for moderated mediation, their interactions with the
#'    moderator are looked up ([med_check()], [med_structure()]).
#' 1. The estimates of the paths, their variance-covariance matrix and, if
#'    available, their bootstrap or posterior draws are extracted
#'    ([med_estimates()], [med_draws()]).
#' 1. The indirect effect a * b is tested with each method in `inference`
#'    (see [rmedsem-inference]). The primary method (argument `primary`)
#'    is used for the Zhao, Lynch & Chen approach and the effect sizes,
#'    and to test the total and moderation effects. The direct effect is
#'    tested with its standard error from the model.
#' 1. The type of mediation is classified and the effect sizes are
#'    computed.
#'
#' @param mod a fitted SEM: an object of class `lavaan`, `cSEMResults`,
#'   `blavaan`, `modsem` or `PlsModel` (\pkg{plssem}), or of another class
#'   with methods for the extractor functions (see [rmedsem-backends]).
#'   `PlsModel` objects must be fitted with `bootstrap = TRUE`.
#' @param indep a string, the name of the independent variable (X). This
#'   can be an interaction term such as `"W:X"` (mediated moderation).
#' @param med a string, the name of the mediator (M)
#' @param dep a string, the name of the dependent variable (Y)
#' @param approach approach(es) to determine the type of mediation: `"bk"`
#'   (Baron and Kenny, as adapted for SEM by Iacobucci et al., 2007: the
#'   total effect of X on Y is not required to be significant, and the
#'   indirect effect is tested with the Sobel test), `"zlc"` (Zhao, Lynch &
#'   Chen), or both (default). Ignored for posterior summaries (`blavaan`).
#'   If a test needed for the decision is not available (e.g. a missing
#'   p-value), the type is `"indeterminate"`. The types describe the result
#'   of the procedures: a nonsignificant effect is no evidence that the
#'   effect is zero.
#' @param p.threshold a number between 0 and 1, the significance threshold
#'   (default 0.05). A path is significant if its p-value is smaller than the
#'   threshold (a p-value equal to the threshold counts as not significant).
#'   The indirect effect is significant if the interval of the test at level
#'   `1 - p.threshold` excludes zero: for the Sobel and delta methods this is
#'   the same as p < `p.threshold`, for the Monte-Carlo and bootstrap methods
#'   it uses the percentile interval (their p-values are normal
#'   approximations).
#' @param effect.size character vector with the effect sizes to compute; one
#'   or more of `"RIT"` (ratio of indirect to total effect), `"RID"` (ratio
#'   of indirect to direct effect) and `"upsilon"` (Lachowicz et al., 2018);
#'   see [effect-sizes].
#' @param standardized a logical, whether to use standardized coefficients.
#'   The default (`NULL`) is `TRUE` without and `FALSE` with a `moderator`
#'   (with a warning for `standardized = TRUE` and a moderator, see
#'   `moderator`). `cSEM`, `plssem` and `blavaan` results are always
#'   standardized.
#' @param mcreps the number of Monte-Carlo samples, a positive integer
#'   (default 5000)
#' @param ci.two.tailed a number between 0 and 1, the level of all confidence
#'   (or, for posterior summaries, credible) intervals (default 0.95)
#' @param moderator `NULL` (default) or a string, the name of the moderator W
#'   for moderated mediation. The model must contain an interaction of the
#'   moderator with `indep` (X -> M) and/or `med` (M -> Y), named `X:W`,
#'   `W:X` (in \pkg{cSEM}: `X.W` or `W.X`), or `XW` or `WX` (e.g. a
#'   product-indicator latent variable in \pkg{lavaan}). With the paths a + a3 W (X -> M) and b + b3 W (M -> Y),
#'   the conditional indirect effect is IE(w) = (a + a3 w)(b + b3 w). The
#'   moderation of the indirect effect is reported as IE(1) - IE(0), the
#'   change if W increases from 0 to 1; if only a or only b is moderated, this
#'   is the index of moderated mediation (Hayes, 2015). If both are
#'   moderated, IE(w) is quadratic in w, and the slope of IE(w) at w = 0
#'   (a b3 + a3 b) is reported in addition. All effects without the
#'   moderator (indirect, direct and total) are the effects at W = 0, which
#'   is the mean of W for latent moderators and for centered observed
#'   moderators. The default is `standardized = FALSE` with a moderator.
#'   Standardized moderation effects are changes per standard deviation of W
#'   only if the interaction is a term `X:W` of the model. A product that is a
#'   variable of its own (e.g. a column `XW` of the data, or the
#'   product-indicator methods of \pkg{modsem}) is standardized with its own
#'   standard deviation, and `rmedsem()` gives a warning.
#' @param inference `NULL` (default) or the methods to test the indirect
#'   effect: a character vector of built-in methods (`"sobel"`, `"delta"`,
#'   `"montc"`, `"boot"`, `"bayes"`; see [rmedsem-inference]) or a list of
#'   built-in methods and named user-defined test functions, e.g.
#'   `list("sobel", "delta", qb = my_test)`. The default is
#'   `c("sobel", "delta", "boot")` if the model provides bootstrap draws,
#'   `"bayes"` if it provides posterior draws, and
#'   `c("sobel", "delta", "montc")` otherwise. For models with posterior
#'   draws (Bayesian models), the frequentist methods cannot be used, and
#'   the type of mediation is not classified.
#' @param primary `NULL` (default) or the name of one of the methods in
#'   `inference`: the primary method. It decides whether the indirect effect
#'   is significant in the Zhao, Lynch & Chen approach, and it is used for
#'   the effect sizes and to test the direct (Bayesian models), total and
#'   moderation effects. If it is `"sobel"`, these effects are tested with
#'   the delta method, because the Sobel test ignores the covariances of the
#'   paths. The default does not depend on the order of `inference`: the
#'   last user-defined method, otherwise the first of `"bayes"`, `"boot"`,
#'   `"montc"`, `"delta"` and `"sobel"`. If the primary method is a Bayesian
#'   method (a user-defined method with attribute
#'   `framework = "bayesian"`), the type of mediation is not classified.
#' @param hdi a logical. If `FALSE` (default), posterior summaries use
#'   equal-tailed credible intervals; if `TRUE`, highest density intervals
#'   (requires the \pkg{HDInterval} package). Applies to the indirect, direct
#'   and total effects and to Upsilon.
#' @param seed `NULL` (default) or a non-negative integer, the seed for the
#'   simulations done by `rmedsem()`: the Monte-Carlo samples, the bootstrap
#'   of `cSEMResults` models and random numbers used by user-defined test
#'   functions. The state of R's random number generator is restored
#'   afterwards. If `NULL`, results can be reproduced with [set.seed()].
#'   The bootstrap or posterior samples of `lavaan`, `plssem` and `blavaan`
#'   models are drawn when the model is fitted and need a seed there.
#' @param ... further arguments passed to the extractor functions, e.g.
#'   `nbootstrap` for `cSEMResults` (see [rmedsem-backends])
#'
#' @return An object of class `rmedsem`, a list with elements
#' \describe{
#'   \item{`package`}{name of the estimating package.}
#'   \item{`standardized`}{whether the coefficients are standardized.}
#'   \item{`nobs`}{number of observations.}
#'   \item{`ci.level`, `ci.type`}{level and type (`"CI"` or `"HDI"`) of the
#'     intervals.}
#'   \item{`vars`}{list with elements `indep`, `med` and `dep`.}
#'   \item{`est.methods`}{names of the methods used to test the indirect
#'     effect.}
#'   \item{one element per entry in `est.methods`}{the test of the indirect
#'     effect: a named numeric vector with elements `coef`, `se`, `zval`,
#'     `pval`, `lower` and `upper` (and `pvpos`, `pvneg`, `ERpos` and `ERneg`
#'     for `"bayes"`).}
#'   \item{`zlc.method`}{the primary method (argument `primary`), used for
#'     the Zhao, Lynch & Chen approach and the effect sizes.}
#'   \item{`effect.method`}{the method used to test the total and
#'     moderation effects: `zlc.method`, or `"delta"` if that is
#'     `"sobel"`.}
#'   \item{`intervals`}{named character vector, the type of interval of
#'     each method in `est.methods` (attribute `interval` of the test
#'     function; `NA` if not given).}
#'   \item{`other.routes`}{character vector of directed paths from X to Y
#'     other than X -> Y and X -> M -> Y (e.g. through a second mediator).
#'     If there are any, `total.effect` is a * b + c for the mediator M
#'     only, not the total effect of X on Y, and RIT is not interpreted.}
#'   \item{`posterior`}{logical, whether the model provides posterior draws
#'     (Bayesian model).}
#'   \item{`significant`}{named logical vector, one element per entry in
#'     `est.methods`: whether the interval of the method at level
#'     `1 - p.threshold` excludes zero (see `p.threshold`); `NULL` for
#'     posterior summaries.}
#'   \item{`direct.effect`}{named numeric vector with elements `coef`, `se`,
#'     `pval`, `lower` and `upper`: the estimate of c with its
#'     normal-theory interval, or its posterior summary.}
#'   \item{`total.effect`}{named numeric vector with elements `coef`, `se`,
#'     `lower` and `upper`.}
#'   \item{`med.approach`}{the approaches used to classify the mediation.}
#'   \item{`med.data`}{list with elements `sig_thresh` (the p-value
#'     threshold), `coefs` and `pvals`; the latter two are lists with elements
#'     `moi` (X -> M), `dom` (M -> Y) and `doi` (X -> Y).}
#'   \item{`classification`}{list with elements `bk` and `zlc`, the type of
#'     mediation according to each approach (`NULL` if not requested).}
#'   \item{`effect.size`}{list with (a subset of) elements `RIT`, `RID` and
#'     `upsilon`.}
#'   \item{`moderation`}{(moderated mediation only) list with elements
#'     `moderator`, `coefs` (the interaction paths), `indirect.effect`
#'     (the change of the indirect effect if W increases from 0 to 1,
#'     IE(1) - IE(0)), `indirect.slope` (only if both a and b are moderated:
#'     the slope of the indirect effect at W = 0) and `total.effect` (the
#'     change of the total effect from W = 0 to 1); see [med_effect].}
#'   \item{`prior`}{(Bayesian models only) a list with elements `beta`,
#'     the default prior of regression coefficients, and `paths`, the prior
#'     of each mediation path (from the parameter table).}
#'   \item{`nboot`, `mcreps`}{number of (usable) bootstrap and
#'     Monte-Carlo samples, if used.}
#'   \item{`ndraws`}{number of posterior draws (Bayesian models).}
#'   \item{`seed`}{the argument `seed`, if given.}
#'   \item{`nboot.requested`}{number of requested bootstrap samples,
#'     including failed or inadmissible ones; if fewer than 90% of them are
#'     usable, a warning is given.}
#' }
#' See `vignette("technical_details", package = "rmedsem")` for the statistical methods,
#' [rmedsem-methods] for functions to print, summarize and extract
#' results, [effect-sizes] for effect sizes and [plot.rmedsem()] for plots.
#'
#' @section Variable types:
#' The mediator M and the dependent variable Y must be continuous (observed
#' variables or latent variables); the independent variable X can be
#' continuous or binary. For a binary X, the unstandardized effects
#' (`standardized = FALSE`) are the differences between the two groups;
#' standardized effects are per standard deviation of X. If M or Y is an
#' ordered (categorical) observed variable in \pkg{lavaan} or
#' \pkg{blavaan}, the paths are effects on its latent response variable,
#' not on the observed scale, and a warning is given.
#'
#' @section Backends:
#' \describe{
#'   \item{`lavaan`}{The indirect effect is tested with the Sobel, Delta and
#'     Monte-Carlo methods or, for models fitted with `se = "bootstrap"`,
#'     with the Sobel, Delta and bootstrap methods, using the bootstrap
#'     samples of \pkg{lavaan}.}
#'   \item{`cSEMResults`}{The model is re-estimated with `nbootstrap`
#'     bootstrap samples (default 1000) and seed `seed`. The indirect effect
#'     is tested with the Sobel, Delta and bootstrap methods. Only
#'     single-group, first-order models are supported.}
#'   \item{`blavaan`}{Estimates are based on the standardized posterior
#'     draws. The output reports posterior means, standard deviations,
#'     posterior probabilities of a positive and negative indirect effect,
#'     evidence ratios and credible intervals; the Baron and Kenny and Zhao,
#'     Lynch & Chen approaches are not applied.}
#'   \item{`modsem`}{As for `lavaan` without bootstrap.}
#'   \item{`PlsModel`}{Models estimated with [plssem::pls()] (PLS-SEM and
#'     consistent PLSc-SEM, including models with interaction terms and ordinal
#'     indicators). The model must be estimated with `bootstrap = TRUE`; the
#'     number of bootstrap samples is set in [plssem::pls()] (`boot.R`), and
#'     results are reproducible with its `boot.iseed` argument. The indirect
#'     effect is tested with the Sobel, Delta and bootstrap methods. For MC-PLS
#'     models (e.g., interaction models with ordinal indicators) estimated with
#'     delta-method standard errors (the default `mc.delta.se = TRUE` in
#'     [plssem::pls()]), the bootstrap samples of \pkg{plssem} do not refer to
#'     the Monte-Carlo corrected estimates, and the Monte-Carlo test is used
#'     instead of the bootstrap test. For ordinal indicators, all effects
#'     refer to the standardized latent variables.}
#' }
#' Multi-group and multilevel models are not supported. Moderated mediation
#' (`moderator`) and mediated moderation (an interaction term as `indep`)
#' work with all backends whose models contain interaction terms.
#'
#' @references
#' Hayes, A. F. (2015). An index and test of linear moderated mediation.
#' *Multivariate Behavioral Research*, 50(1), 1--22.
#' \doi{10.1080/00273171.2014.962683}
#'
#' Baron, R. M., & Kenny, D. A. (1986). The moderator-mediator variable
#' distinction in social psychological research: Conceptual, strategic, and
#' statistical considerations. *Journal of Personality and Social
#' Psychology*, 51(6), 1173--1182. \doi{10.1037/0022-3514.51.6.1173}
#'
#' Iacobucci, D., Saldanha, N., & Deng, X. (2007). A meditation on mediation:
#' Evidence that structural equations models perform better than regressions.
#' *Journal of Consumer Psychology*, 17(2), 139--153.
#' \doi{10.1016/S1057-7408(07)70020-7}
#'
#' Lachowicz, M. J., Preacher, K. J., & Kelley, K. (2018). A novel measure of
#' effect size for mediation analysis. *Psychological Methods*, 23(2),
#' 244--261. \doi{10.1037/met0000165}
#'
#' Zhao, X., Lynch, J. G., & Chen, Q. (2010). Reconsidering Baron and Kenny:
#' Myths and truths about mediation analysis. *Journal of Consumer Research*,
#' 37(2), 197--206. \doi{10.1086/651257}
#'
#' @examples
#' ## lavaan: observed variables
#' mod.txt <- "
#' read ~ math
#' science ~ read + math
#' "
#' mod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
#' out <- rmedsem(mod, indep = "math", med = "read", dep = "science")
#' out
#'
#' # Zhao, Lynch & Chen approach only, unstandardized coefficients
#' rmedsem(mod, indep = "math", med = "read", dep = "science",
#'         approach = "zlc", standardized = FALSE, mcreps = 5000)
#'
#' # only the delta and Monte-Carlo methods
#' rmedsem(mod, indep = "math", med = "read", dep = "science",
#'         approach = "zlc", inference = c("delta", "montc"))
#'
#' \donttest{
#' ## lavaan with bootstrap standard errors
#' bmod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo, se = "bootstrap",
#'                     bootstrap = 200, iseed = 1)
#' rmedsem(bmod, indep = "math", med = "read", dep = "science")
#'
#' ## cSEM
#' if (requireNamespace("cSEM", quietly = TRUE)) {
#'   model <- "
#'     OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
#'     SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
#'     MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
#'     SelfEst  ~ OwnLook
#'     MentWell ~ OwnLook + SelfEst
#'   "
#'   mod <- cSEM::csem(rmedsem::mchoice, model)
#'   # small number of bootstrap samples to keep the example fast
#'   rmedsem(mod, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
#'           nbootstrap = 200)
#' }
#'
#' ## modsem: mediated moderation and moderated mediation
#' if (requireNamespace("modsem", quietly = TRUE)) {
#'   m <- "
#'     OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
#'     SelfEst =~ ses_satis + ses_qualities + ses_able_todo
#'     MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
#'     smv =~ smv_kind + smv_caring + smv_understanding +
#'       smv_make_laughh + smv_funny + smv_sociable
#'     SelfEst ~ OwnLook + smv + smv:OwnLook
#'     MentWell ~ OwnLook + SelfEst + smv + smv:OwnLook
#'   "
#'   # "dblcent" is fast; "lms" needs no product indicators but is slower
#'   est <- modsem::modsem(m, data = rmedsem::mchoice, method = "dblcent")
#'
#'   # mediated moderation
#'   rmedsem(est, indep = "smv:OwnLook", med = "SelfEst", dep = "MentWell")
#'
#'   # moderated mediation
#'   rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
#'           moderator = "smv")
#' }
#'
#' ## plssem (PLS-SEM)
#' if (requireNamespace("plssem", quietly = TRUE)) {
#'   model <- "
#'     OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
#'     SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
#'     MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
#'     SelfEst  ~ OwnLook
#'     MentWell ~ OwnLook + SelfEst
#'   "
#'   # small number of bootstrap samples to keep the example fast
#'   fit <- plssem::pls(model, rmedsem::mchoice, bootstrap = TRUE,
#'                      boot.R = 200, boot.iseed = 1)
#'   rmedsem(fit, indep = "OwnLook", med = "SelfEst", dep = "MentWell")
#' }
#'
#' ## blavaan
#' if (requireNamespace("blavaan", quietly = TRUE)) {
#'   # blavaan's fitting functions need the package to be attached
#'   library(blavaan)
#'   # short single chain to keep the example fast; use more chains and
#'   # iterations in practice
#'   bmod <- bsem(mod.txt, data = rmedsem::hsbdemo, n.chains = 1,
#'                burnin = 500, sample = 500, seed = 1,
#'                bcontrol = list(refresh = 0))
#'   rmedsem(bmod, indep = "math", med = "read", dep = "science")
#'
#'   # highest density intervals instead of equal-tailed intervals
#'   if (requireNamespace("HDInterval", quietly = TRUE))
#'     rmedsem(bmod, indep = "math", med = "read", dep = "science", hdi = TRUE)
#' }
#' }
#'
#' @export
rmedsem <- function(mod, indep, med, dep,
                    approach = c("bk", "zlc"),
                    p.threshold = 0.05,
                    effect.size = c("RIT", "RID", "upsilon"),
                    standardized = NULL, mcreps = 5000, ci.two.tailed = 0.95,
                    moderator = NULL, inference = NULL, primary = NULL, hdi = FALSE,
                    seed = NULL, ...){
  default.approach <- missing(approach)
  validate_rmedsem_args(indep, med, dep, approach, p.threshold, effect.size)
  if (is.null(standardized))
    standardized <- is.null(moderator)
  check_flag(standardized, "standardized")
  check_ci_level(ci.two.tailed)
  mcreps <- resolve_mcreps(mcreps)
  check_flag(hdi, "hdi")
  unused <- check_dots(mod, ...)
  if (length(unused) > 0) {
    # unused arguments are dropped: passed on, they could partially match an
    # argument of an extractor (e.g. nboot and nbootstrap)
    dots <- list(...)
    return(do.call(rmedsem, c(
      list(mod=mod, indep=indep, med=med, dep=dep),
      if (!default.approach) list(approach=approach),
      list(p.threshold=p.threshold, effect.size=effect.size, standardized=standardized,
           mcreps=mcreps, ci.two.tailed=ci.two.tailed, moderator=moderator,
           inference=inference, primary=primary, hdi=hdi, seed=seed),
      dots[!names(dots) %in% unused]), quote=TRUE))
  }
  if (!is.null(seed)) {
    check_count(seed, "seed", min=0, max=.Machine$integer.max)
    restore <- save_rng()
    on.exit(restore(), add=TRUE)
    set.seed(seed)
  }
  if (!is.null(moderator)) {
    check_string(moderator, "moderator")
    if (moderator %in% c(indep, med, dep))
      stop("'moderator' must be different from 'indep', 'med' and 'dep'.", call.=FALSE)
  }
  # names of the values would change the names of the results
  level <- unname(ci.two.tailed)
  p.threshold <- unname(p.threshold)

  # model structure and paths
  med_check(mod, ...)
  struct <- med_structure(mod, ...)
  indep <- get_correct_intterm(indep, struct$paths)
  med <- get_correct_intterm(med, struct$paths)
  dep <- get_correct_intterm(dep, struct$paths)
  check_mediation_model(vars=struct$vars, paths=struct$paths,
                        indep=indep, med=med, dep=dep)
  paths <- mediation_paths(struct, indep, med, dep, moderator)
  ordered <- intersect(c(med, dep), struct$ordered)
  if (length(ordered) > 0)
    warning(sprintf(paste0("The variable(s) %s are ordered (categorical). The paths are ",
                           "effects on their latent response variables, not on the ",
                           "observed scale."),
                    paste(sprintf("'%s'", ordered), collapse=", ")), call.=FALSE)
  # paths fixed at zero do not contribute to any effect
  active <- struct$paths
  if (!is.null(active$zero))
    active <- active[!(active$zero %in% TRUE), ]
  # X can also affect Y through a factor that Y or M is an indicator of
  directed <- rbind(active[, c("lhs", "rhs")], struct$indicators[, c("lhs", "rhs")])
  check_feedback(directed, indep, dep)
  if (has_xm_interaction(active, indep, med, dep))
    warning(sprintf(paste0("The model has an interaction of '%s' and '%s' on '%s'. The ",
                           "effects then depend on the values of '%s' and '%s'; the ",
                           "reported effects ignore the interaction."),
                    indep, med, dep, indep, med), call.=FALSE)
  check_ignored_interactions(active, struct$vars, paths, indep, med, dep, moderator)
  if (!is.null(moderator))
    check_moderator_main(active, paths, moderator)
  routes <- other_routes(directed, indep, med, dep)
  if (length(routes) > 0)
    warning(sprintf(paste0("The model has other directed paths from '%s' to '%s' (%s). ",
                           "The reported total effect is a * b + c for the mediator '%s' ",
                           "only, not the total effect of '%s' on '%s', and RIT is not ",
                           "interpreted."),
                    indep, dep, format_routes(routes), med, indep, dep),
            call.=FALSE)

  # estimates and draws
  mod <- if (is.null(seed)) med_prepare(mod, ...) else med_prepare(mod, seed=seed, ...)
  est <- path_estimates(mod, paths, standardized, ...)
  if (est$standardized)
    check_product_scale(paths)
  draws <- path_draws(mod, paths, est$standardized, ...)
  if (identical(attr(draws, "type"), "bootstrap") &&
      nrow(draws) < 0.9 * attr(draws, "requested"))
    warning(sprintf(paste0("Only %d of %d bootstrap samples (%.0f%%) could be used; the ",
                           "others failed or were inadmissible. Bootstrap results may be ",
                           "unreliable."),
                    nrow(draws), attr(draws, "requested"),
                    100 * nrow(draws) / attr(draws, "requested")), call.=FALSE)

  # inference methods
  methods <- resolve_inference(inference, draws, mcreps, hdi)
  # Bayesian analysis: decided by the draws of the model, not the method names
  bayes <- identical(attr(draws, "type"), "posterior")
  if (hdi && !bayes)
    warning("'hdi' is only used for models with posterior draws (Bayesian models) ",
            "and is ignored.", call.=FALSE)
  frequentist <- intersect(names(methods), c("sobel", "delta", "montc", "boot"))
  if (bayes && length(frequentist) > 0)
    stop(sprintf(paste0("The model has posterior draws (Bayesian model): the frequentist ",
                        "test(s) %s cannot be used. Use inference = 'bayes' (default)."),
                 paste(sprintf("'%s'", frequentist), collapse=", ")), call.=FALSE)
  if ("bayes" %in% names(methods) && length(methods) > 1)
    stop("The posterior summary ('bayes') cannot be combined with other methods.",
         call.=FALSE)
  zlc.method <- resolve_primary(primary, methods)
  # no classification for posterior summaries (Bayesian models or methods)
  if (bayes || identical(attr(methods[[zlc.method]], "framework"), "bayesian"))
    approach <- character(0)
  if (default.approach && !"sobel" %in% names(methods))
    approach <- setdiff(approach, "bk")
  if ("bk" %in% approach && !"sobel" %in% names(methods))
    stop("The Baron and Kenny approach ('bk') requires the Sobel test ('sobel') ",
         "in 'inference'.", call.=FALSE)
  test <- function(method, effect)
    run_test(methods[[method]], method, effect, est, draws, level)
  # the total and moderation effects are tested with the primary method; the
  # Sobel test ignores the covariances of the paths, which matter for these
  # effects: the delta method is used instead
  effect.method <- if (zlc.method == "sobel") "delta" else zlc.method
  etest <- function(effect)
    if (effect.method == zlc.method) test(zlc.method, effect)
    else run_test(med_test_delta, "delta", effect, est, draws, level)

  # effects
  effects <- med_effects()
  # the indirect effect is significant if the interval at level
  # 1 - p.threshold excludes zero
  indirect <- significant <- list()
  for (m in names(methods)) {
    r <- test_decision(methods[[m]], m, effects$indirect, est, draws, level, p.threshold)
    indirect[[m]] <- r$test
    significant[[m]] <- r$significant
  }
  significant <- if (!bayes) unlist(significant)
  # posterior summaries keep the probabilities of a positive and negative effect
  keep <- function(r, cols) r[intersect(c(cols, "pvpos", "pvneg"), names(r))]
  if (bayes) {
    direct <- keep(etest(effects$direct), c("coef", "se", "pval", "lower", "upper"))
  } else {
    direct <- wald_test(est$coef[["c"]], est$se[["c"]], level)
    direct <- c(direct[c("coef", "se")], pval=est$pvalue[["c"]], direct[c("lower", "upper")])
  }
  total <- if (bayes) keep(etest(effects$total), c("coef", "se", "lower", "upper"))
           else etest(effects$total)[c("coef", "se", "pval", "lower", "upper")]

  res <- list(package=struct$package, standardized=est$standardized,
              nobs=med_nobs(mod), ci.level=level,
              ci.type=if (bayes && hdi) "HDI" else "CI",
              posterior=bayes,
              vars=list(med=med, indep=indep, dep=dep),
              est.methods=names(methods), zlc.method=zlc.method,
              effect.method=effect.method,
              intervals=vapply(methods, \(f) {
                i <- attr(f, "interval")
                if (is.null(i)) NA_character_ else i
              }, character(1)),
              significant=significant,
              other.routes=routes,
              direct.effect=direct, total.effect=total)
  res <- c(res, indirect)
  res$med.approach <- approach
  res$med.data <- list(sig_thresh=p.threshold,
                       coefs=as.list(stats::setNames(est$coef[c("a", "b", "c")],
                                                     c("moi", "dom", "doi"))),
                       pvals=as.list(stats::setNames(est$pvalue[c("a", "b", "c")],
                                                     c("moi", "dom", "doi"))))
  res$classification <- classify(res)

  if (!is.null(moderator))
    res$moderation <- moderation_effects(est, etest, bayes, res$vars,
                                         moderator, level)

  # effect sizes, Upsilon from standardized estimates
  ups <- NULL
  if ("upsilon" %in% effect.size) {
    ab <- paths[paths$role %in% c("a", "b"), ]
    if (bayes)
      ups <- if (est$standardized) draws else path_draws(mod, ab, TRUE, ...)
    else
      ups <- if (est$standardized) est else path_estimates(mod, ab, TRUE, ...)
    if (!bayes && !isTRUE(ups$standardized))
      stop("Upsilon requires standardized estimates, which this model does not provide; ",
           "remove \"upsilon\" from 'effect.size'.", call.=FALSE)
  }
  # RIT is only interpreted if the standardized total effect is large enough
  tot.std <- NULL
  if ("RIT" %in% effect.size)
    tot.std <- if (est$standardized) indirect[[zlc.method]][["coef"]] + direct[["coef"]]
               else standardized_total(mod, paths, ...)
  res$effect.size <- effect_sizes(effect.size, indirect[[zlc.method]][["coef"]],
                                  direct[["coef"]], ups, level, hdi, tot.std)

  res$prior <- est$prior
  if ("boot" %in% names(methods)) {
    res$nboot <- nrow(draws)
    res$nboot.requested <- attr(draws, "requested")
    res$nboot.inadmissible <- attr(draws, "inadmissible")
  }
  if ("montc" %in% names(methods))
    res$mcreps <- mcreps
  if (bayes)
    res$ndraws <- nrow(draws)
  res$seed <- seed
  class(res) <- "rmedsem"
  res
}


#' Regression paths of the mediation model
#'
#' @param struct the result of `med_structure()`
#' @param indep,med,dep names of X, M and Y (interaction terms resolved)
#' @param moderator `NULL` or the name of the moderator W
#' @return a data frame with columns `role` (`a`, `b`, `c` and, with a
#'   moderator, `a3`, `b3`, `c3`), `lhs`, `rhs` and `exists` (whether the
#'   model contains the path). Only the moderation paths can be missing.
#' @noRd
mediation_paths <- function(struct, indep, med, dep, moderator){
  paths <- data.frame(role=c("a", "b", "c"), lhs=c(med, dep, dep),
                      rhs=c(indep, med, indep))
  if (!is.null(moderator)) {
    if (!moderator %in% struct$vars)
      stop(sprintf("Moderator '%s' not found in the model.", moderator), call.=FALSE)
    # each interaction term is looked up among the predictors of its outcome
    term <- function(x, lhs)
      get_correct_intterm(mod_c(x, moderator), struct$paths, error=FALSE,
                          return_err=mod_c(x, moderator), lhs=lhs)
    paths <- rbind(paths, data.frame(role=c("a3", "b3", "c3"), lhs=c(med, dep, dep),
                                     rhs=c(term(indep, med), term(med, dep), term(indep, dep))))
  }
  key <- function(l, r) paste(l, r, sep="\r")
  paths$exists <- key(paths$lhs, paths$rhs) %in% key(struct$paths$lhs, struct$paths$rhs)
  if (!is.null(struct$paths$free)) {
    free <- struct$paths$free[match(key(paths$lhs, paths$rhs),
                                    key(struct$paths$lhs, struct$paths$rhs))]
    check_free_paths(paths[paths$exists & !free %in% TRUE, ])
  }
  if (!is.null(moderator) && !any(paths$exists[paths$role %in% c("a3", "b3")]))
    stop(sprintf(paste0("The model contains no interaction term of moderator '%s' ",
                        "with '%s' on '%s' (e.g., '%s ~ %s:%s') or with '%s' on '%s': ",
                        "the indirect effect is not moderated."),
                 moderator, indep, med, med, moderator, indep, med, dep), call.=FALSE)
  paths
}


#' Warn about standardized coefficients of product variables
#'
#' With an interaction term `X:W`, the packages standardize the coefficient
#' with SD(X) * SD(W), which the moderation effects require. A product that is
#' a variable of its own (`XW`, also in the product-indicator models of
#' modsem) is standardized with its own standard deviation, which is in
#' general different.
#' @param paths the result of `mediation_paths()`
#' @return `NULL` (invisibly)
#' @noRd
check_product_scale <- function(paths){
  terms <- unique(paths$rhs[paths$role %in% c("a3", "b3", "c3") & paths$exists])
  product <- terms[!grepl(":", terms, fixed=TRUE)]
  if (length(product) > 0)
    warning(sprintf(paste0("Standardized moderation effects are not the effects of a change ",
                           "of the moderator by one standard deviation here: the interaction ",
                           "term(s) %s are variables of their own and standardized with the ",
                           "standard deviation of the product. Use unstandardized effects ",
                           "(standardized = FALSE) or, if the package supports it, an ",
                           "interaction term X:W in the model."),
                    paste(sprintf("'%s'", product), collapse=", ")), call.=FALSE)
  invisible(NULL)
}


#' Estimates of the mediation paths
#'
#' Calls `med_estimates()` for the paths in the model and names the
#' estimates by their role; paths not in the model are fixed at zero.
#' @param mod the fitted model
#' @param paths the result of `mediation_paths()`
#' @param standardized logical
#' @param ... passed to `med_estimates()`
#' @return a list with elements `coef`, `se`, `pvalue` (named vectors),
#'   `vcov` (named matrix), `standardized` and `prior`. The variances in
#'   `vcov` are the squared standard errors.
#' @noRd
path_estimates <- function(mod, paths, standardized, ...){
  ex <- paths[paths$exists, ]
  e <- med_estimates(mod, ex[, c("lhs", "rhs")], standardized=standardized, ...)
  n.ex <- nrow(ex)
  if (!is.list(e) || !is.data.frame(e$coef) || nrow(e$coef) != n.ex ||
      !all(c("est", "se", "pvalue") %in% names(e$coef)) ||
      !identical(dim(as.matrix(e$vcov)), c(n.ex, n.ex)))
    stop("med_estimates() must return a list with elements 'coef' (a data frame ",
         "with columns 'est', 'se' and 'pvalue', one row per path) and 'vcov' ",
         "(a matrix with one row and column per path); see ?`rmedsem-backends`.",
         call.=FALSE)
  check_estimates(e, ex)
  # backends that do not report fixed paths in med_structure(): a fixed path
  # has a standard error of zero
  check_free_paths(ex[e$coef$se == 0, ])
  coef <- se <- stats::setNames(numeric(nrow(paths)), paths$role)
  pvalue <- stats::setNames(rep(NA_real_, nrow(paths)), paths$role)
  coef[ex$role] <- e$coef$est
  se[ex$role] <- e$coef$se
  pvalue[ex$role] <- e$coef$pvalue
  V <- matrix(0, nrow(paths), nrow(paths), dimnames=list(paths$role, paths$role))
  V[ex$role, ex$role] <- as.matrix(e$vcov)
  list(coef=coef, se=se, pvalue=pvalue, vcov=V,
       standardized=if (is.null(e$standardized)) standardized else isTRUE(e$standardized),
       prior=e$prior)
}


#' Stop for fixed paths
#' @param fixed rows of the result of `mediation_paths()` that are fixed
#' @return `NULL` (invisibly)
#' @noRd
check_free_paths <- function(fixed){
  if (nrow(fixed) > 0)
    stop(sprintf(paste0("The path(s) %s are fixed in the model or have a standard error of ",
                        "zero. rmedsem() requires the paths of the mediation model to be ",
                        "freely estimated. If they are, the standard errors may be too ",
                        "small to be computed: rescale variables with very different scales."),
                 paste(sprintf("'%s ~ %s'", fixed$lhs, fixed$rhs), collapse=", ")),
         call.=FALSE)
  invisible(NULL)
}


#' Check the result of med_estimates()
#'
#' Stops if the estimates are not finite, the standard errors negative, the
#' p-values below 0 or above 1, the rows do not match `paths`, or the
#' variance-covariance matrix is not symmetric or its diagonal does not
#' match the squared standard errors.
#' @param e the result of `med_estimates()`
#' @param paths the requested paths (columns `lhs` and `rhs`)
#' @return `TRUE` (invisibly)
#' @noRd
check_estimates <- function(e, paths){
  bad <- function(what)
    stop(sprintf("med_estimates() returned %s; see ?`rmedsem-backends`.", what), call.=FALSE)
  co <- e$coef
  if (all(c("lhs", "rhs") %in% names(co)) &&
      !(identical(as.character(co$lhs), as.character(paths$lhs)) &&
        identical(as.character(co$rhs), as.character(paths$rhs))))
    bad("rows that do not match the requested paths (columns 'lhs' and 'rhs')")
  if (!is.numeric(co$est) || any(!is.finite(co$est)))
    bad("estimates that are missing or not finite")
  if (!is.numeric(co$se) || any(!is.finite(co$se)) || any(co$se < 0))
    bad("standard errors that are missing, not finite or negative (were standard errors computed?)")
  if (!(is.numeric(co$pvalue) || all(is.na(co$pvalue))) ||
      any(!is.na(co$pvalue) & (co$pvalue < 0 | co$pvalue > 1)))
    bad("p-values outside [0, 1]")
  V <- as.matrix(e$vcov)
  if (!is.numeric(V) || any(!is.finite(V)))
    bad("a variance-covariance matrix with missing or non-finite entries")
  scale <- max(abs(V), .Machine$double.eps)
  if (any(abs(V - t(V)) > 1e-8 * scale))
    bad("a variance-covariance matrix that is not symmetric")
  if (any(abs(sqrt(pmax(diag(V), 0)) - co$se) > 1e-6 * pmax(co$se, sqrt(scale))))
    bad("standard errors that differ from the square roots of the diagonal of 'vcov'")
  # singular matrices are fine (equality constraints)
  pos <- co$se > 0
  if (any(pos) && min(eigen(stats::cov2cor(V[pos, pos, drop=FALSE]), symmetric=TRUE,
                            only.values=TRUE)$values) < -1e-6)
    bad("a variance-covariance matrix that is not positive semidefinite")
  if (!is.null(e$standardized) &&
      !(is.logical(e$standardized) && length(e$standardized) == 1 && !is.na(e$standardized)))
    bad("an element 'standardized' that is not TRUE or FALSE")
  invisible(TRUE)
}


#' Draws of the mediation paths
#'
#' Calls `med_draws()` for the paths in the model and names the columns by
#' their role; paths not in the model are fixed at zero.
#' @param mod the fitted model
#' @param paths the result of `mediation_paths()`
#' @param standardized logical
#' @param ... passed to `med_draws()`
#' @return `NULL` or a matrix with one column per row of `paths` and
#'   attribute `type`
#' @noRd
path_draws <- function(mod, paths, standardized, ...){
  ex <- paths[paths$exists, ]
  d <- med_draws(mod, ex[, c("lhs", "rhs")], standardized=standardized, ...)
  if (is.null(d))
    return(NULL)
  type <- attr(d, "type")
  if (!is.matrix(d) || ncol(d) != nrow(ex) ||
      !(identical(type, "bootstrap") || identical(type, "posterior")))
    stop("med_draws() must return NULL or a matrix with one column per path and ",
         "attribute 'type' (\"bootstrap\" or \"posterior\"); see ?`rmedsem-backends`.",
         call.=FALSE)
  if (!is.numeric(d) || any(!is.finite(d)) || nrow(d) < 2)
    stop(sprintf("The model has no usable %s draws (at least 2 rows of finite numbers).",
                 type), call.=FALSE)
  draws <- matrix(0, nrow(d), nrow(paths), dimnames=list(NULL, paths$role))
  draws[, ex$role] <- d
  attr(draws, "type") <- type
  requested <- attr(d, "requested")
  attr(draws, "requested") <- if (is.numeric(requested) && length(requested) == 1)
                                max(requested, nrow(d)) else nrow(d)
  attr(draws, "inadmissible") <- attr(d, "inadmissible")
  draws
}


#' Moderation effects of a moderated mediation model
#'
#' @param est the result of `path_estimates()`
#' @param etest a function `etest(effect)` that tests an effect with the
#'   method for the total and moderation effects
#' @param bayes logical, whether the model is Bayesian
#' @param vars list with elements `indep`, `med` and `dep`
#' @param moderator name of the moderator
#' @param level interval level
#' @return a list, see section 'Value' of `rmedsem()`
#' @noRd
moderation_effects <- function(est, etest, bayes, vars, moderator, level){
  # lhs/rhs follow the lavaan convention (lhs ~ rhs, i.e., rhs -> lhs)
  path_entry <- function(role, lhs, rhs) {
    if (bayes) {
      r <- etest(med_effect(role, \(p) p[[role]]))
    } else {
      r <- wald_test(est$coef[[role]], est$se[[role]], level)
      r[["pval"]] <- est$pvalue[[role]]
    }
    c(list(lhs=lhs, rhs=rhs), effect_entry(r))
  }
  # posterior summaries keep the probabilities of a positive and negative effect
  effect_entry <- function(r) {
    e <- as.list(r[intersect(c("coef", "se", "pval", "lower", "upper",
                               if (bayes) c("pvpos", "pvneg")), names(r))])
    # a path that is not in the model has no test
    if (bayes && isTRUE(r[["se"]] == 0))
      e[intersect(c("pval", "pvpos", "pvneg"), names(e))] <- NA_real_
    e
  }
  effects <- med_effects()
  both <- all(est$se[c("a3", "b3")] > 0)
  list(has.moderator=TRUE,
       moderator=moderator,
       coefs=list(moi=path_entry("a3", vars$med, vars$indep),
                  dom=path_entry("b3", vars$dep, vars$med),
                  doi=path_entry("c3", vars$dep, vars$indep)),
       total.effect=c(list(lhs=vars$dep, rhs=vars$indep),
                      effect_entry(etest(effects$total.moderation))),
       indirect.effect=c(list(lhs=vars$dep, rhs=vars$indep, med=vars$med),
                         effect_entry(etest(effects$index))),
       indirect.slope=if (both)
         c(list(lhs=vars$dep, rhs=vars$indep, med=vars$med),
           effect_entry(etest(effects$index.slope))))
}


#' Standardized total effect a * b + c
#'
#' @param mod the fitted model
#' @param paths the result of `mediation_paths()`
#' @param ... passed to `path_estimates()`
#' @return the standardized total effect, or `NA` if the backend does not
#'   provide standardized estimates
#' @noRd
standardized_total <- function(mod, paths, ...){
  abc <- paths[paths$role %in% c("a", "b", "c"), ]
  s <- tryCatch(path_estimates(mod, abc, TRUE, ...), error=function(e) NULL)
  if (is.null(s) || !isTRUE(s$standardized))
    return(NA_real_)
  s$coef[["a"]] * s$coef[["b"]] + s$coef[["c"]]
}


#' Effect sizes of the mediation effect
#'
#' @param which the requested effect sizes, a subset of
#'   `c("RIT", "RID", "upsilon")`
#' @param ind,dir estimates of the indirect and direct effect
#' @param ups for Upsilon: `NULL`, the standardized estimates (result of
#'   `path_estimates()`) or, for Bayesian models, a matrix of standardized
#'   posterior draws with columns `a` and `b`
#' @param level interval level (posterior draws only)
#' @param hdi logical, highest density interval (posterior draws only)
#' @param tot.std the standardized total effect (`NA` if not available), used
#'   to decide whether RIT is interpreted
#' @return a list with (a subset of) elements `RIT`, `RID` and `upsilon`.
#'   RIT is the signed ratio ind / (ind + dir), RID the ratio |ind| / |dir|;
#'   both are `NA` if the denominator is zero.
#' @noRd
effect_sizes <- function(which, ind, dir, ups, level, hdi, tot.std = NULL){
  es <- list()
  ratio <- function(x, y) if (isTRUE(y != 0)) x/y else NA_real_
  if ("RIT" %in% which)
    es$RIT <- list(es=ratio(ind, ind + dir), ind_eff=ind, tot_eff=ind + dir,
                   tot_eff_std=if (is.null(tot.std)) NA_real_ else tot.std)
  if ("RID" %in% which)
    es$RID <- list(es=ratio(abs(ind), abs(dir)), ind_eff=abs(ind), dir_eff=abs(dir))
  if ("upsilon" %in% which) {
    if (is.matrix(ups)) {
      a <- ups[, "a"]
      b <- ups[, "b"]
      samples <- a^2 * b^2
      ci <- credible_interval(samples, level, hdi)
      es$upsilon <- list(unadjusted=mean(a)^2 * mean(b)^2,
                         adjusted=(mean(a)^2 - stats::var(a)) * (mean(b)^2 - stats::var(b)),
                         samples=samples,
                         posterior_mean=mean(samples),
                         posterior_median=stats::median(samples),
                         lower=ci[1], upper=ci[2],
                         beta_MX=mean(a), beta_YMX=mean(b),
                         se_MX=stats::sd(a), se_YMX=stats::sd(b))
    } else {
      a <- ups$coef[["a"]]
      b <- ups$coef[["b"]]
      se_a <- ups$se[["a"]]
      se_b <- ups$se[["b"]]
      es$upsilon <- list(unadjusted=a^2 * b^2,
                         adjusted=(a^2 - se_a^2) * (b^2 - se_b^2),
                         beta_MX=a, beta_YMX=b, se_MX=se_a, se_YMX=se_b)
    }
  }
  es
}
