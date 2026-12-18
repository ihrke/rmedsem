#' Effect Sizes for Mediation Analysis
#'
#' Extract the effect sizes computed by [rmedsem()] (argument `effect.size`).
#'
#' \describe{
#'   \item{`RIT()`}{Ratio of the indirect to the total effect,
#'     indirect / total, i.e., the proportion of the total effect that is
#'     mediated. It is a proportion only if the indirect and direct effects
#'     have the same sign; with opposite signs (competitive mediation), it can
#'     be negative or larger than 1. Following Kenny (see
#'     \url{https://davidakenny.net/cm/mediate.htm}), it should only be
#'     interpreted if the standardized total effect is not too small
#'     (|total| >= 0.2).}
#'   \item{`RID()`}{Ratio of the indirect to the direct effect,
#'     |indirect| / |direct|.}
#'   \item{`Upsilon()`}{The Upsilon effect size (Lachowicz, Preacher & Kelley,
#'     2018), an R-squared-type measure of the variance in Y explained
#'     indirectly by X through M, computed from standardized coefficients.}
#' }
#' `RIT()` and `RID()` give a warning (and `print()` does not report them and
#' `summary()` marks them as not interpreted) if they should not be interpreted: RIT if the
#' indirect and direct effects have opposite signs, if the standardized total
#' effect is small (|total| < 0.2; also for unstandardized results), or if the
#' model has other paths from X to Y or an interaction of X and M; RID if the direct effect is not
#' significant (p-value not below `p.threshold`), as the ratio is then
#' unstable. `RIT()` also gives a warning if the model has no standardized
#' estimates to check the size of the total effect. Both are `NA` if their denominator is zero.
#'
#' @param res an `rmedsem` object
#' @param adjusted logical; if `TRUE` (default), return the bias-adjusted
#'   estimator of Upsilon; if `FALSE`, the unadjusted estimator
#' @param ... additional arguments (currently unused)
#'
#' @return A numeric scalar.
#'
#' @references
#' Lachowicz, M. J., Preacher, K. J., & Kelley, K. (2018). A novel measure of
#' effect size for mediation analysis. *Psychological Methods*, 23(2),
#' 244--261. \doi{10.1037/met0000165}
#'
#' @examples
#' mod.txt <- "
#' read ~ math
#' science ~ read + math
#' "
#' mod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
#' out <- rmedsem(mod, indep = "math", med = "read", dep = "science")
#' RIT(out)
#' RID(out)
#' Upsilon(out)
#' Upsilon(out, adjusted = FALSE)
#'
#' @name effect-sizes
NULL

#' @rdname effect-sizes
#' @export
RIT <- function (res, ...)
  UseMethod("RIT")

#' @rdname effect-sizes
#' @export
RID <- function (res, ...)
  UseMethod("RID")


#' @rdname effect-sizes
#' @export
RIT.default <- function(res, ...) {
  stop(sprintf("RIT() requires an 'rmedsem' object, as returned by rmedsem(), not an object of class '%s'.",
               paste(class(res), collapse="', '")), call.=FALSE)
}

#' @rdname effect-sizes
#' @export
RIT.rmedsem <- function(res, ...) {
  if(is.null(res$effect.size$RIT))
    stop("RIT was not computed. Re-run rmedsem() with effect.size including 'RIT'.")
  problem <- effect_size_problem(res, "RIT")
  if (!is.null(problem))
    warning(sprintf("RIT should not be interpreted: %s.", problem), call.=FALSE)
  else if (rit_unchecked(res))
    warning(rit_unchecked_note, call.=FALSE)
  return(res$effect.size$RIT$es)
}

#' @rdname effect-sizes
#' @export
RID.default <- function(res, ...) {
  stop(sprintf("RID() requires an 'rmedsem' object, as returned by rmedsem(), not an object of class '%s'.",
               paste(class(res), collapse="', '")), call.=FALSE)
}

#' @rdname effect-sizes
#' @export
RID.rmedsem <- function(res, ...) {
  if(is.null(res$effect.size$RID))
    stop("RID was not computed. Re-run rmedsem() with effect.size including 'RID'.")
  problem <- effect_size_problem(res, "RID")
  if (!is.null(problem))
    warning(sprintf("RID should not be interpreted: %s.", problem), call.=FALSE)
  return(res$effect.size$RID$es)
}

#' @rdname effect-sizes
#' @export
Upsilon <- function (res, ...)
  UseMethod("Upsilon")

#' @rdname effect-sizes
#' @export
Upsilon.default <- function(res, ...) {
  stop(sprintf("Upsilon() requires an 'rmedsem' object, as returned by rmedsem(), not an object of class '%s'.",
               paste(class(res), collapse="', '")), call.=FALSE)
}

#' @rdname effect-sizes
#' @export
Upsilon.rmedsem <- function(res, adjusted=TRUE, ...) {
  check_flag(adjusted, "adjusted")
  if(is.null(res$effect.size$upsilon))
    stop("Upsilon was not computed. Re-run rmedsem() with effect.size including 'upsilon'.")
  if(adjusted) return(res$effect.size$upsilon$adjusted)
  return(res$effect.size$upsilon$unadjusted)
}

#' Methods for rmedsem Objects
#'
#' Print, summarize and extract the results of [rmedsem()].
#'
#' @section Printing and summarizing:
#' `print()` gives a detailed, step-by-step description of the results: a
#' table of the tests of the indirect effect (one column per estimation
#' method), the steps and conclusions of the Baron and Kenny and/or Zhao,
#' Lynch & Chen approaches, and the effect sizes. For posterior summaries
#' (`blavaan`), the table reports posterior summaries instead; for moderated
#' mediation, the moderation effects are printed in addition.
#'
#' `summary()` collects the same results in compact form: a table of the
#' indirect (for each estimation method), direct and total effects, the type
#' of mediation, and the effect sizes.
#'
#' @section Extracting results:
#' `coef()` returns the estimated indirect, direct and total effects,
#' `confint()` their confidence (or, for `blavaan` models, credible)
#' intervals, and `nobs()` the number of observations. `as.data.frame()`
#' returns the estimates of the indirect effect for all estimation methods.
#' For moderated mediation, all of them also contain the moderation effects
#' (`indirect.moderation`, IE(1) - IE(0); `indirect.slope`, if both a and b
#' are moderated; `direct.moderation`, if the direct path is moderated; and
#' `total.moderation`), tested with the method in `object$effect.method`.
#'
#' The indirect effect is estimated with several methods (see
#' `object$est.methods`), which all give the same point estimate but
#' different standard errors and intervals. By default, `coef()` and
#' `confint()` use the method that also underlies the Zhao, Lynch & Chen
#' approach (`object$zlc.method`, argument `primary` of [rmedsem()]): by
#' default `"montc"` (Monte-Carlo) for
#' `lavaan` and `modsem`, `"boot"` (bootstrap) for `cSEM`, `plssem` and
#' `lavaan` models fitted with bootstrap, and `"bayes"` for `blavaan`.
#'
#' @param x an `rmedsem` object; for `print.summary.rmedsem()` a
#'   `summary.rmedsem` object
#' @param object an `rmedsem` object
#' @param digits an integer, the number of decimal places to print
#' @param indent an integer, the number of spaces to indent
#' @param ci_moderation a logical, whether to print confidence intervals for
#'   the moderation effects (moderated mediation only)
#' @param method estimation method for the indirect effect, one of
#'   `object$est.methods` (e.g., `"sobel"`, `"delta"`, `"montc"`, `"boot"` or
#'   `"bayes"`); the long names `"montecarlo"`, `"bootstrap"` and
#'   `"posterior"` are accepted, too. See section 'Extracting results' for
#'   the default
#' @param parm character vector; a subset of the names of `coef(object)`,
#'   e.g. `c("indirect", "direct", "total")`
#' @param level the confidence level. The intervals are computed by
#'   [rmedsem()] (argument `ci.two.tailed`), so `level` can only be used to
#'   check that the stored intervals have the requested level.
#' @param ... additional arguments (currently unused)
#'
#' @return
#' `print()` returns `x` invisibly.
#'
#' `summary()` returns an object of class `summary.rmedsem`, a list with
#' elements
#' \describe{
#'   \item{`package`, `vars`, `standardized`, `nobs`, `ci.level`}{copied
#'     from `object`.}
#'   \item{`ci.type`}{type of the intervals: `"CI"` or, for `blavaan` models
#'     fitted with `hdi = TRUE`, `"HDI"`.}
#'   \item{`p.threshold`}{the p-value threshold (`NULL` if the type of
#'     mediation was not classified, e.g. for `blavaan` models).}
#'   \item{`effects`}{a data frame with columns `effect` (`"indirect"`,
#'     `"direct"`, `"total"` and, for moderated mediation, the moderation
#'     effects, see section 'Extracting results'), `method`, `estimate`,
#'     `se`, `zval`, `pval`, `lower` and `upper`; `NA` where a quantity is
#'     not available. For Bayesian models, `se` is the posterior standard
#'     deviation, `pval` the posterior probability of the opposite sign,
#'     and the additional columns `pvpos` and `pvneg` are the posterior
#'     probabilities of a positive and a negative effect.}
#'   \item{`posterior`}{whether the results are posterior summaries.}
#'   \item{`moderator`}{the moderator, or `NULL`.}
#'   \item{`mediation`}{a list with elements `bk` and `zlc` giving the type
#'     of mediation (`NULL` if the approach was not requested). `bk` is one
#'     of `"none"`, `"complete"`, `"partial"` or `"indeterminate"`; `zlc` is
#'     one of `"indirect-only"`, `"direct-only"`, `"no-effect"`,
#'     `"complementary"`, `"competitive"` or `"indeterminate"`. A type is
#'     indeterminate if a test needed for the decision is not available
#'     (e.g. a missing p-value).}
#'   \item{`indeterminate`}{descriptions of the missing tests for
#'     indeterminate types.}
#'   \item{`zlc.method`}{the estimation method used for the Zhao, Lynch &
#'     Chen approach.}
#'   \item{`effect.size`}{a named numeric vector with the requested effect
#'     sizes (`RIT`, `RID`, `upsilon` (adjusted) and `upsilon.unadjusted`).}
#'   \item{`effect.size.problems`}{a named character vector with an entry for
#'     each of `RIT` and `RID` that should not be interpreted (see
#'     [effect-sizes]), describing the reason; empty if there is none.}
#'   \item{`effect.size.notes`}{a named character vector with an entry for `RIT`
#'     if the size of the standardized total effect could not be checked;
#'     otherwise empty.}
#'   \item{`other.routes`}{directed paths from X to Y other than X -> Y and
#'     X -> M -> Y, which the total effect does not contain (at most 100).}
#'   \item{`xm.interaction`}{names of the interaction terms of X and M on Y,
#'     which the effects ignore.}
#' }
#'
#' `coef()` returns a named numeric vector with elements `indirect`,
#' `direct` and `total` and, for moderated mediation, the moderation
#' effects.
#'
#' `confint()` returns a matrix with one row per effect and columns giving
#' the lower and upper limits, labelled by their probabilities (e.g.,
#' `"2.5 %"` and `"97.5 %"`) or, for highest density intervals, `"lower"`
#' and `"upper"`.
#'
#' `nobs()` returns an integer.
#'
#' `as.data.frame()` returns a data frame with one row per estimation method
#' of the indirect effect (and, for moderated mediation, one row per
#' moderation effect) and columns `package`, `effect`, `method` and the estimates
#' stored for that method (`coef`, `se`, `zval`, `pval`, `lower` and `upper`;
#' `blavaan` results additionally contain the posterior probabilities `pvpos`
#' and `pvneg` and the evidence ratios `ERpos` and `ERneg`).
#'
#' @seealso [rmedsem()], [effect-sizes], [plot.rmedsem()]
#'
#' @examples
#' mod.txt <- "
#' read ~ math
#' science ~ read + math
#' "
#' mod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
#' out <- rmedsem(mod, indep = "math", med = "read", dep = "science")
#'
#' # detailed output
#' print(out)
#'
#' # compact summary and its elements
#' s <- summary(out)
#' s
#' s$mediation
#' s$effects
#'
#' # extract estimates
#' coef(out)
#' confint(out)
#' confint(out, parm = "indirect", method = "sobel")
#' nobs(out)
#' as.data.frame(out)
#'
#' @name rmedsem-methods
NULL

#' @rdname rmedsem-methods
#' @export
summary.rmedsem <- function(object, ...) {
  cl <- classification(object)
  bk <- if (!is.null(cl$bk)) sub("^partial_.*", "partial", cl$bk)
  zlc <- cl$zlc
  indeterminate <- c(bk=if (identical(bk, "indeterminate")) indeterminate_text(object, "bk"),
                     zlc=if (identical(zlc, "indeterminate")) indeterminate_text(object, "zlc"))
  es <- object$effect.size
  effect.size <- c(RIT=es$RIT$es, RID=es$RID$es,
                   upsilon=es$upsilon$adjusted,
                   upsilon.unadjusted=es$upsilon$unadjusted)
  problems <- unlist(lapply(intersect(c("RIT", "RID"), names(es)), \(w) {
    p <- effect_size_problem(object, w)
    if (!is.null(p)) stats::setNames(p, w)
  }))

  structure(list(
    package      = object$package,
    vars         = object$vars,
    standardized = object$standardized,
    nobs         = object$nobs,
    ci.level     = object$ci.level,
    ci.type      = ci_type(object),
    posterior    = is_bayes(object),
    moderator    = if (isTRUE(object$moderation$has.moderator)) object$moderation$moderator,
    p.threshold  = if (length(object$med.approach) > 0) object$med.data$sig_thresh,
    effects      = effects_table(object),
    mediation    = list(bk=bk, zlc=zlc),
    indeterminate = indeterminate,
    zlc.method   = if (!is.null(zlc)) zlc_method(object),
    effect.size  = effect.size,
    effect.size.problems = if (is.null(problems)) character(0) else problems,
    effect.size.notes = c(RIT=if (rit_unchecked(object)) rit_unchecked_note),
    other.routes = object$other.routes,
    xm.interaction = object$xm.interaction
  ), class = "summary.rmedsem")
}

#' @rdname rmedsem-methods
#' @export
print.summary.rmedsem <- function(x, digits = 3, ...) {
  check_count(digits, "digits", max=15)
  cat(with(x$vars, sprintf("Mediation analysis: '%s' -> '%s' -> '%s'\n", indep, med, dep)))
  cat(sprintf("Estimated with '%s' (%s)%s\n", x$package,
              ifelse(x$standardized, "standardized", "unstandardized"),
              if (is.null(x$nobs)) "" else sprintf(", N = %d", as.integer(x$nobs))))
  if (!is.null(x$moderator))
    cat_wrapped(sprintf(paste("Moderator: '%s'; the indirect, direct and total effects are",
                              "those at %s = 0, the moderation effects their changes from",
                              "%s = 0 to 1."), x$moderator, x$moderator, x$moderator), 0)
  cat("\n")

  eff <- x$effects
  labels <- c(indirect="Indirect", direct="Direct", total="Total",
              indirect.moderation="Indirect moderation",
              indirect.slope=sprintf("Indirect slope (%s = 0)", x$moderator),
              direct.moderation="Direct moderation", total.moderation="Total moderation")
  labs <- ifelse(eff$effect %in% names(labels), labels[eff$effect], eff$effect)
  labs <- ifelse(eff$effect == "indirect" & !is.na(eff$method),
                 sprintf("%s (%s)", labs, method_label(eff$method)), labs)
  fmt <- function(v) format_estimate(v, digits)
  fmt_fixed <- function(v) format_fixed(v, digits)
  fmt_p <- function(v) ifelse(is.na(v), "", format_p(v, digits))
  bayes <- isTRUE(x$posterior) || "bayes" %in% eff$method
  tab <- if (bayes)
    data.frame(Estimate=fmt(eff$estimate), `Post. SD`=fmt(eff$se),
               `P(>0)`=fmt_fixed(eff$pvpos), `P(<0)`=fmt_fixed(eff$pvneg),
               Lower=fmt(eff$lower), Upper=fmt(eff$upper),
               row.names=labs, check.names=FALSE)
  else
    data.frame(Estimate=fmt(eff$estimate), `Std. Err.`=fmt(eff$se),
               `z-value`=fmt_fixed(eff$zval), `p-value`=fmt_p(eff$pval),
               Lower=fmt(eff$lower), Upper=fmt(eff$upper),
               row.names=labs, check.names=FALSE)
  cat(sprintf("Effects (%s):\n",
              if (bayes && ci_type(x) == "CI")
                sprintf("%s credible interval", format_percent(if (is.null(x$ci.level)) 0.95
                                                                else x$ci.level))
              else ci_label(x)))
  print(tab)
  if (length(x$other.routes) > 0)
    cat(strwrap(sprintf(paste("Note: 'Total' is a * b + c for '%s' only; the model has other",
                              "paths from '%s' to '%s' (%s)."),
                        x$vars$med, x$vars$indep, x$vars$dep,
                        format_routes(x$other.routes)), width=80), sep="\n")
  if (length(x$xm.interaction) > 0)
    cat_wrapped(xm_note(x), 0)
  if (bayes)
    cat("Posterior means, standard deviations and probabilities of a positive (P(>0))",
        "and negative (P(<0)) effect.\n", sep="\n")

  if (!is.null(x$mediation$bk) || !is.null(x$mediation$zlc)) {
    cat(sprintf("\nType of mediation (significant: p < %s):\n", format(x$p.threshold)))
    if (!is.null(x$mediation$bk))
      cat(sprintf("  Baron & Kenny (Iacobucci et al., 2007): %s\n",
                  switch(x$mediation$bk, none="no evidence of mediation",
                         complete="complete mediation", partial="partial mediation",
                         indeterminate="indeterminate")))
    if (!is.null(x$mediation$zlc))
      cat(sprintf("  Zhao, Lynch & Chen: %s\n    (indirect effect significant if the %s CI of %s excludes 0)\n",
                  switch(x$mediation$zlc,
                         "indirect-only"="indirect-only (full) mediation",
                         "direct-only"="direct-only nonmediation (no evidence of mediation)",
                         "no-effect"="no-effect nonmediation (no evidence of mediation)",
                         complementary="complementary (partial) mediation",
                         competitive="competitive (partial) mediation",
                         indeterminate="indeterminate"),
                  format_percent(1 - x$p.threshold), method_label(x$zlc.method)))
    for (txt in x$indeterminate)
      cat_wrapped(txt, 4)
  }

  if (length(x$effect.size) > 0) {
    es <- x$effect.size
    names(es) <- sub("^upsilon$", "Upsilon", names(es))
    names(es) <- sub("^upsilon.unadjusted$", "Upsilon (unadj.)", names(es))
    cat("\nEffect sizes:\n")
    problems <- x$effect.size.problems
    for (i in seq_along(es)) {
      cat(sprintf("  %s = %s\n", names(es)[i], fmt(es[[i]])))
      if (names(x$effect.size)[i] %in% names(problems))
        cat_wrapped(sprintf("(not interpreted: %s)", problems[[names(x$effect.size)[i]]]), 6)
      if (names(x$effect.size)[i] %in% names(x$effect.size.notes))
        cat_wrapped(x$effect.size.notes[[names(x$effect.size)[i]]], 6)
    }
  }
  cat("\n")
  invisible(x)
}

#' Moderation effects of an rmedsem object
#' @param res an `rmedsem` object
#' @return a named list (possibly empty) with elements
#'   `indirect.moderation` (IE(1) - IE(0)), `indirect.slope` (if both a and b
#'   are moderated), `direct.moderation` (if X:W -> Y is in the model) and
#'   `total.moderation`; each a list with `coef`, `se`, `pval`, `lower` and
#'   `upper`
#' @noRd
moderation_list <- function(res){
  m <- res$moderation
  if (!isTRUE(m$has.moderator))
    return(list())
  dir <- m$coefs$doi
  Filter(Negate(is.null), list(
    indirect.moderation=m$indirect.effect,
    indirect.slope=m$indirect.slope,
    direct.moderation=if (!is.null(dir) && !(dir$coef == 0 && dir$se == 0)) dir,
    total.moderation=m$total.effect))
}


#' Table of Indirect, Direct, Total and Moderation Effects
#' @param res an `rmedsem` object
#' @return a data frame, see `summary.rmedsem()`
#' @noRd
effects_table <- function(res){
  get_num <- function(v, n) if (n %in% names(v)) unname(v[[n]]) else NA_real_
  bayes <- is_bayes(res)
  row <- function(effect, method, v) {
    r <- data.frame(effect=effect, method=method,
                    estimate=get_num(v, "coef"), se=get_num(v, "se"),
                    zval=get_num(v, "zval"), pval=get_num(v, "pval"),
                    lower=get_num(v, "lower"), upper=get_num(v, "upper"))
    if (bayes) {
      r$pvpos <- get_num(v, "pvpos")
      r$pvneg <- get_num(v, "pvneg")
    }
    r
  }
  mods <- moderation_list(res)
  mod.method <- if (is.null(res$effect.method)) zlc_method(res) else res$effect.method
  do.call(rbind, c(
    lapply(res$est.methods, \(m) row("indirect", m, res[[m]])),
    list(row("direct", NA_character_, res$direct.effect),
         row("total", NA_character_, res$total.effect)),
    # the moderated direct path is a path estimate, not tested with a method
    lapply(names(mods), \(n) row(n, if (n == "direct.moderation") NA_character_ else mod.method,
                                 unlist(mods[[n]][intersect(c("coef", "se", "zval", "pval", "lower",
                                                              "upper", "pvpos", "pvneg"),
                                                            names(mods[[n]]))])))))
}

#' Resolve the Estimation Method for Accessor Functions
#' @param res an `rmedsem` object
#' @param method `NULL` or one of `res$est.methods`
#' @return a single method name; defaults to `zlc_method()`
#' @noRd
resolve_method <- function(res, method){
  if (is.null(method))
    return(zlc_method(res))
  check_string(method, "method")
  if (!method %in% res$est.methods && method %in% names(builtin_methods))
    method <- builtin_methods[[method]]
  if (!method %in% res$est.methods)
    stop(sprintf("'method' must be one of %s for this model.",
                 paste(sprintf("'%s'", res$est.methods), collapse=", ")), call.=FALSE)
  method
}

#' @rdname rmedsem-methods
#' @importFrom stats coef confint nobs
#' @export
coef.rmedsem <- function(object, method=NULL, ...){
  method <- resolve_method(object, method)
  mods <- moderation_list(object)
  c(indirect=unname(object[[method]][["coef"]]),
    direct=unname(object$direct.effect[["coef"]]),
    total=unname(object$total.effect[["coef"]]),
    vapply(mods, \(e) e$coef, numeric(1)))
}

#' @rdname rmedsem-methods
#' @export
confint.rmedsem <- function(object, parm, level=NULL, method=NULL, ...){
  method <- resolve_method(object, method)
  stored <- if (is.null(object$ci.level)) 0.95 else object$ci.level
  if (!is.null(level)) {
    check_ci_level(level, "level")
    if (abs(level - stored) > sqrt(.Machine$double.eps))
      stop(sprintf(paste0("The intervals were computed with ci.two.tailed = %s. ",
                          "Re-run rmedsem() with ci.two.tailed = %s."),
                   format(stored), format(level)), call.=FALSE)
  }
  mods <- moderation_list(object)
  ci <- rbind(indirect=unname(object[[method]][c("lower", "upper")]),
              direct=unname(object$direct.effect[c("lower", "upper")]),
              total=unname(object$total.effect[c("lower", "upper")]),
              do.call(rbind, lapply(mods, \(e) c(e$lower, e$upper))))
  if (ci_type(object) == "HDI") {
    colnames(ci) <- c("lower", "upper")
  } else {
    probs <- c((1-stored)/2, 1-(1-stored)/2)
    colnames(ci) <- paste(format(100*probs, trim=TRUE, scientific=FALSE, digits=7), "%")
  }
  if (!missing(parm)) {
    if (!is.character(parm) || !all(parm %in% rownames(ci)))
      stop(sprintf("'parm' must be a subset of %s.",
                   paste(sprintf("'%s'", rownames(ci)), collapse=", ")), call.=FALSE)
    ci <- ci[parm, , drop=FALSE]
  }
  ci
}

#' @rdname rmedsem-methods
#' @export
nobs.rmedsem <- function(object, ...){
  if (is.null(object$nobs))
    stop("The number of observations is not stored in this 'rmedsem' object.", call.=FALSE)
  as.integer(object$nobs)
}

#' Plot rmedsem Results
#'
#' Visualize the results of [rmedsem()].
#'
#' \describe{
#'   \item{`plot_coef()`}{A coefficient plot of the indirect effect (for each
#'     estimation method), the direct effect and the total effect, with their
#'     confidence (or credible) intervals. The subtitle gives the interval
#'     level and whether the effects are standardized.}
#'   \item{`plot_effect()`}{A bar chart of the indirect, direct and total
#'     effects (with their signs), with a caption describing the proportion
#'     of the total effect that is mediated (RIT) where it can be interpreted.
#'     Not available if the model has other paths from X to Y or an
#'     interaction of X and M.}
#' }
#' `plot()` calls `plot_coef()` (`type = "coef"`) or `plot_effect()`
#' (`type = "effect"`).
#'
#' @param x,res an `rmedsem` object
#' @param type character; `"coef"` (default) for a coefficient plot or
#'   `"effect"` for an effect size plot
#' @param description logical, whether to add a caption describing the
#'   proportion of the total effect that is mediated (default `TRUE`)
#' @param ... additional arguments passed to `plot_coef()` or `plot_effect()`
#' @return a `ggplot` object
#'
#' @seealso [rmedsem()], [rmedsem-methods]
#'
#' @examples
#' mod.txt <- "
#' read ~ math
#' science ~ read + math
#' "
#' mod <- lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
#' out <- rmedsem(mod, indep = "math", med = "read", dep = "science")
#' plot(out)
#' plot(out, type = "effect")
#' plot_effect(out, description = FALSE)
#'
#' @export
plot.rmedsem <- function(x, type = c("coef", "effect"), ...) {
  type <- match.arg(type)
  if (type == "coef") {
    plot_coef(x, ...)
  } else {
    plot_effect(x, ...)
  }
}

#' @rdname rmedsem-methods
#' @export
as.data.frame.rmedsem <- function(x, ...){
  res <- x
  # union of the estimates stored for the methods (NA where not available)
  cols <- unique(unlist(lapply(res$est.methods, \(m) names(res[[m]]))))
  est <- t(vapply(res$est.methods, \(m) unname(res[[m]][cols]), numeric(length(cols))))
  colnames(est) <- cols
  out <- data.frame(package=res$package, effect="indirect", method=res$est.methods, est,
                    row.names=NULL, check.names=FALSE)
  mods <- moderation_list(res)
  if (length(mods) > 0) {
    mod.method <- if (is.null(res$effect.method)) zlc_method(res) else res$effect.method
    rows <- lapply(names(mods), \(n) {
      r <- out[1, ]
      r[, cols] <- NA
      r$effect <- n
      r$method <- if (n == "direct.moderation") NA_character_ else mod.method
      for (k in intersect(c("coef", "se", "zval", "pval", "lower", "upper", "pvpos", "pvneg"),
                          intersect(cols, names(mods[[n]]))))
        r[[k]] <- mods[[n]][[k]]
      r
    })
    out <- rbind(out, do.call(rbind, rows))
    rownames(out) <- NULL
  }
  out
}
